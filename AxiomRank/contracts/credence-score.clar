;; ========== CONSTANTS ==========

(define-constant CONTRACT-OWNER      tx-sender)
(define-constant ERR-NOT-OWNER       (err u100))
(define-constant ERR-NOT-REGISTERED  (err u101))
(define-constant ERR-ALREADY-REG     (err u102))
(define-constant ERR-SELF-ENDORSE    (err u103))
(define-constant ERR-NOT-ARBITER     (err u104))
(define-constant ERR-ON-COOLDOWN     (err u105))
(define-constant ERR-ALREADY-ARBITER (err u106))
(define-constant ERR-ZERO-SCORE      (err u107))
(define-constant ENDORSE-WEIGHT      u10)   ;; points per endorsement
(define-constant SLASH-WEIGHT        u25)   ;; points removed per slash
(define-constant COOLDOWN-BLOCKS     u144)  ;; ~1 day in blocks

;; ========== DATA VARS ==========

(define-data-var total-registered uint u0)

;; ========== DATA MAPS ==========

(define-map profiles
  principal
  {
    score:      uint,
    endorsements-received: uint,
    slashes-received:      uint,
    registered-at:         uint
  }
)

(define-map arbiters principal bool)

;; Tracks last block a given sender endorsed a given target
(define-map last-endorsement
  { sender: principal, target: principal }
  uint
)

;; ========== READ-ONLY ==========

(define-read-only (get-profile (who principal))
  (map-get? profiles who)
)

(define-read-only (get-score (who principal))
  (match (map-get? profiles who)
    entry (get score entry)
    u0
  )
)

(define-read-only (is-arbiter (who principal))
  (default-to false (map-get? arbiters who))
)

(define-read-only (get-tier (who principal))
  (let ((s (get-score who)))
    (if (>= s u500) "legend"
    (if (>= s u250) "expert"
    (if (>= s u100) "trusted"
    (if (>= s u50)  "known"
                    "newcomer"))))
  )
)

(define-read-only (get-total-registered) (var-get total-registered))

(define-read-only (cooldown-remaining (sender principal) (target principal))
  (let (
    (last (default-to u0 (map-get? last-endorsement { sender: sender, target: target })))
    (next (+ last COOLDOWN-BLOCKS))
  )
    (if (>= stacks-block-height next) u0 (- next stacks-block-height))
  )
)

;; ========== PRIVATE HELPERS ==========

(define-private (apply-score-delta (who principal) (delta int))
  (match (map-get? profiles who)
    entry
      (let (
        (current (get score entry))
        (updated (if (< delta 0)
                   (let ((loss (to-uint (* delta -1))))
                     (if (>= current loss) (- current loss) u0)
                   )
                   (+ current (to-uint delta))
                 ))
      )
        (map-set profiles who (merge entry { score: updated }))
      )
    false
  )
)

;; ========== PUBLIC FUNCTIONS ==========

(define-public (register)
  (begin
    (asserts! (is-none (map-get? profiles tx-sender)) ERR-ALREADY-REG)
    (map-set profiles tx-sender
      { score: u0, endorsements-received: u0, slashes-received: u0, registered-at: stacks-block-height }
    )
    (var-set total-registered (+ (var-get total-registered) u1))
    (ok true)
  )
)

(define-public (endorse (target principal))
  (begin
    (asserts! (not (is-eq tx-sender target)) ERR-SELF-ENDORSE)
    (asserts! (is-some (map-get? profiles tx-sender)) ERR-NOT-REGISTERED)
    (asserts! (is-some (map-get? profiles target))    ERR-NOT-REGISTERED)
    (asserts! (is-eq (cooldown-remaining tx-sender target) u0) ERR-ON-COOLDOWN)
    (map-set last-endorsement { sender: tx-sender, target: target } stacks-block-height)
    (apply-score-delta target (to-int ENDORSE-WEIGHT))
    (match (map-get? profiles target)
      entry (map-set profiles target
               (merge entry { endorsements-received: (+ (get endorsements-received entry) u1) })
             )
      false
    )
    (ok true)
  )
)

(define-public (slash (target principal))
  (begin
    (asserts! (is-arbiter tx-sender) ERR-NOT-ARBITER)
    (asserts! (is-some (map-get? profiles target)) ERR-NOT-REGISTERED)
    (apply-score-delta target (* (to-int SLASH-WEIGHT) -1))
    (match (map-get? profiles target)
      entry (map-set profiles target
               (merge entry { slashes-received: (+ (get slashes-received entry) u1) })
             )
      false
    )
    (ok true)
  )
)

;; ========== OWNER FUNCTIONS ==========

(define-public (add-arbiter (who principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (asserts! (not (is-arbiter who)) ERR-ALREADY-ARBITER)
    (map-set arbiters who true)
    (ok true)
  )
)

(define-public (remove-arbiter (who principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (map-set arbiters who false)
    (ok true)
  )
)