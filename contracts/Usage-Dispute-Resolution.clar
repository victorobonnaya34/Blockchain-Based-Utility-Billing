(define-constant ERR_UNAUTHORIZED (err u500))
(define-constant ERR_DISPUTE_NOT_FOUND (err u501))
(define-constant ERR_INVALID_AMOUNT (err u502))
(define-constant ERR_DISPUTE_ALREADY_EXISTS (err u503))
(define-constant ERR_DISPUTE_EXPIRED (err u504))
(define-constant ERR_DISPUTE_ALREADY_RESOLVED (err u505))

(define-constant CONTRACT_OWNER tx-sender)
(define-constant DISPUTE_WINDOW_BLOCKS u1008)

(define-data-var next-dispute-id uint u1)

(define-map usage-disputes
  { dispute-id: uint }
  {
    customer-id: uint,
    customer-principal: principal,
    disputed-usage-type: (string-ascii 12),
    disputed-amount: uint,
    claimed-amount: uint,
    dispute-reason: (string-ascii 256),
    created-block: uint,
    status: (string-ascii 20),
    resolver: (optional principal),
    resolution-block: (optional uint),
    adjusted-amount: (optional uint)
  }
)

(define-map customer-disputes
  { customer-id: uint, billing-period: uint }
  { dispute-id: uint }
)

(define-read-only (get-dispute (dispute-id uint))
  (map-get? usage-disputes { dispute-id: dispute-id })
)

(define-read-only (get-customer-dispute (customer-id uint) (billing-period uint))
  (match (map-get? customer-disputes { customer-id: customer-id, billing-period: billing-period })
    dispute-ref (get-dispute (get dispute-id dispute-ref))
    none
  )
)

(define-read-only (is-dispute-valid (dispute-id uint))
  (match (get-dispute dispute-id)
    dispute-data
      (let ((blocks-elapsed (- stacks-block-height (get created-block dispute-data))))
        (and (<= blocks-elapsed DISPUTE_WINDOW_BLOCKS)
             (is-eq (get status dispute-data) "pending")))
    false
  )
)

(define-public (file-usage-dispute (customer-id uint) (billing-period uint) (usage-type (string-ascii 12)) (disputed-amount uint) (claimed-amount uint) (reason (string-ascii 256)))
  (let ((dispute-id (var-get next-dispute-id)))
    (asserts! (is-none (map-get? customer-disputes { customer-id: customer-id, billing-period: billing-period })) ERR_DISPUTE_ALREADY_EXISTS)
    (asserts! (> disputed-amount u0) ERR_INVALID_AMOUNT)
    (map-set usage-disputes
      { dispute-id: dispute-id }
      {
        customer-id: customer-id,
        customer-principal: tx-sender,
        disputed-usage-type: usage-type,
        disputed-amount: disputed-amount,
        claimed-amount: claimed-amount,
        dispute-reason: reason,
        created-block: stacks-block-height,
        status: "pending",
        resolver: none,
        resolution-block: none,
        adjusted-amount: none
      }
    )
    (map-set customer-disputes
      { customer-id: customer-id, billing-period: billing-period }
      { dispute-id: dispute-id }
    )
    (var-set next-dispute-id (+ dispute-id u1))
    (ok dispute-id)
  )
)

(define-public (resolve-dispute (dispute-id uint) (approved bool) (adjusted-amount uint))
  (match (get-dispute dispute-id)
    dispute-data
      (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get status dispute-data) "pending") ERR_DISPUTE_ALREADY_RESOLVED)
        (asserts! (is-dispute-valid dispute-id) ERR_DISPUTE_EXPIRED)
        (map-set usage-disputes
          { dispute-id: dispute-id }
          (merge dispute-data {
            status: (if approved "approved" "rejected"),
            resolver: (some tx-sender),
            resolution-block: (some stacks-block-height),
            adjusted-amount: (some adjusted-amount)
          })
        )
        (ok { approved: approved, adjusted-amount: adjusted-amount })
      )
    ERR_DISPUTE_NOT_FOUND
  )
)
