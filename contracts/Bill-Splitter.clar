(define-constant ERR_UNAUTHORIZED (err u300))
(define-constant ERR_SPLIT_NOT_FOUND (err u301))
(define-constant ERR_INVALID_PARTICIPANTS (err u302))
(define-constant ERR_ALREADY_PAID (err u303))
(define-constant ERR_INSUFFICIENT_BALANCE (err u304))

(define-data-var next-split-id uint u1)

(define-map bill-splits
  { split-id: uint }
  {
    customer-id: uint,
    total-amount: uint,
    participants: uint,
    amount-per-participant: uint,
    organizer: principal,
    split-block: uint,
    is-active: bool
  }
)

(define-map split-participants
  { split-id: uint, participant: principal }
  {
    amount-owed: uint,
    has-paid: bool,
    payment-block: (optional uint)
  }
)

(define-read-only (get-split-details (split-id uint))
  (map-get? bill-splits { split-id: split-id })
)

(define-read-only (get-participant-status (split-id uint) (participant principal))
  (default-to
    { amount-owed: u0, has-paid: false, payment-block: none }
    (map-get? split-participants { split-id: split-id, participant: participant })
  )
)

(define-public (create-bill-split (customer-id uint) (total-amount uint) (expected-participants uint))
  (let ((split-id (var-get next-split-id))
        (amount-per-person (/ total-amount expected-participants)))
    (asserts! (> expected-participants u1) ERR_INVALID_PARTICIPANTS)
    (asserts! (> total-amount u0) ERR_INVALID_PARTICIPANTS)
    (map-set bill-splits
      { split-id: split-id }
      {
        customer-id: customer-id,
        total-amount: total-amount,
        participants: expected-participants,
        amount-per-participant: amount-per-person,
        organizer: tx-sender,
        split-block: stacks-block-height,
        is-active: true
      }
    )
    (var-set next-split-id (+ split-id u1))
    (ok split-id)
  )
)

(define-public (join-split (split-id uint))
  (match (get-split-details split-id)
    split-data
      (let ((amount-per-person (get amount-per-participant split-data)))
        (asserts! (get is-active split-data) ERR_SPLIT_NOT_FOUND)
        (map-set split-participants
          { split-id: split-id, participant: tx-sender }
          { amount-owed: amount-per-person, has-paid: false, payment-block: none }
        )
        (ok amount-per-person)
      )
    ERR_SPLIT_NOT_FOUND
  )
)

(define-public (pay-split-share (split-id uint))
  (match (get-split-details split-id)
    split-data
      (let ((participant-data (get-participant-status split-id tx-sender))
            (amount-owed (get amount-owed participant-data)))
        (asserts! (get is-active split-data) ERR_SPLIT_NOT_FOUND)
        (asserts! (not (get has-paid participant-data)) ERR_ALREADY_PAID)
        (asserts! (> amount-owed u0) ERR_SPLIT_NOT_FOUND)
        (try! (stx-transfer? amount-owed tx-sender (get organizer split-data)))
        (map-set split-participants
          { split-id: split-id, participant: tx-sender }
          (merge participant-data {
            has-paid: true,
            payment-block: (some stacks-block-height)
          })
        )
        (ok amount-owed)
      )
    ERR_SPLIT_NOT_FOUND
  )
)
