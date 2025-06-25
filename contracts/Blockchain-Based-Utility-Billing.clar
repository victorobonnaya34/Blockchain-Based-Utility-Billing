(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_AMOUNT (err u101))
(define-constant ERR_CUSTOMER_NOT_FOUND (err u102))
(define-constant ERR_INSUFFICIENT_BALANCE (err u103))
(define-constant ERR_PAYMENT_NOT_DUE (err u104))
(define-constant ERR_INVALID_USAGE (err u105))
(define-constant ERR_ALREADY_PAID (err u106))

(define-data-var next-customer-id uint u1)
(define-data-var electricity-rate uint u50)
(define-data-var water-rate uint u30)
(define-data-var billing-cycle-blocks uint u144)

(define-map customers
  { customer-id: uint }
  {
    owner: principal,
    electricity-usage: uint,
    water-usage: uint,
    last-billing-block: uint,
    total-due: uint,
    prepaid-balance: uint,
    is-active: bool
  }
)

(define-map customer-by-principal
  { owner: principal }
  { customer-id: uint }
)

(define-map billing-history
  { customer-id: uint, billing-period: uint }
  {
    electricity-usage: uint,
    water-usage: uint,
    amount-charged: uint,
    payment-block: (optional uint),
    is-paid: bool
  }
)

(define-read-only (get-customer (customer-id uint))
  (map-get? customers { customer-id: customer-id })
)

(define-read-only (get-customer-by-principal (owner principal))
  (match (map-get? customer-by-principal { owner: owner })
    customer-data (get-customer (get customer-id customer-data))
    none
  )
)

(define-read-only (get-billing-history (customer-id uint) (billing-period uint))
  (map-get? billing-history { customer-id: customer-id, billing-period: billing-period })
)

(define-read-only (calculate-bill (electricity-usage uint) (water-usage uint))
  (+ (* electricity-usage (var-get electricity-rate))
     (* water-usage (var-get water-rate)))
)

(define-read-only (get-current-billing-period (customer-id uint))
  (match (get-customer customer-id)
    customer-data 
      (let ((last-billing (get last-billing-block customer-data))
            (current-block stacks-block-height))
        (/ (- current-block last-billing) (var-get billing-cycle-blocks)))
    u0
  )
)

(define-read-only (is-payment-due (customer-id uint))
  (match (get-customer customer-id)
    customer-data
      (let ((last-billing (get last-billing-block customer-data))
            (current-block stacks-block-height)
            (cycle-blocks (var-get billing-cycle-blocks)))
        (>= (- current-block last-billing) cycle-blocks))
    false
  )
)

(define-read-only (get-rates)
  {
    electricity-rate: (var-get electricity-rate),
    water-rate: (var-get water-rate),
    billing-cycle-blocks: (var-get billing-cycle-blocks)
  }
)

(define-public (register-customer)
  (let ((customer-id (var-get next-customer-id))
        (current-block stacks-block-height))
    (asserts! (is-none (map-get? customer-by-principal { owner: tx-sender })) ERR_UNAUTHORIZED)
    (map-set customers
      { customer-id: customer-id }
      {
        owner: tx-sender,
        electricity-usage: u0,
        water-usage: u0,
        last-billing-block: current-block,
        total-due: u0,
        prepaid-balance: u0,
        is-active: true
      }
    )
    (map-set customer-by-principal
      { owner: tx-sender }
      { customer-id: customer-id }
    )
    (var-set next-customer-id (+ customer-id u1))
    (ok customer-id)
  )
)

(define-public (record-electricity-usage (customer-id uint) (usage uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (match (get-customer customer-id)
      customer-data
        (begin
          (asserts! (get is-active customer-data) ERR_CUSTOMER_NOT_FOUND)
          (asserts! (> usage u0) ERR_INVALID_USAGE)
          (map-set customers
            { customer-id: customer-id }
            (merge customer-data {
              electricity-usage: (+ (get electricity-usage customer-data) usage)
            })
          )
          (ok true)
        )
      ERR_CUSTOMER_NOT_FOUND
    )
  )
)

(define-public (record-water-usage (customer-id uint) (usage uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (match (get-customer customer-id)
      customer-data
        (begin
          (asserts! (get is-active customer-data) ERR_CUSTOMER_NOT_FOUND)
          (asserts! (> usage u0) ERR_INVALID_USAGE)
          (map-set customers
            { customer-id: customer-id }
            (merge customer-data {
              water-usage: (+ (get water-usage customer-data) usage)
            })
          )
          (ok true)
        )
      ERR_CUSTOMER_NOT_FOUND
    )
  )
)

(define-public (generate-bill (customer-id uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (match (get-customer customer-id)
      customer-data
        (let ((electricity-usage (get electricity-usage customer-data))
              (water-usage (get water-usage customer-data))
              (bill-amount (calculate-bill electricity-usage water-usage))
              (current-block stacks-block-height)
              (billing-period (get-current-billing-period customer-id)))
          (asserts! (get is-active customer-data) ERR_CUSTOMER_NOT_FOUND)
          (asserts! (is-payment-due customer-id) ERR_PAYMENT_NOT_DUE)
          (map-set billing-history
            { customer-id: customer-id, billing-period: billing-period }
            {
              electricity-usage: electricity-usage,
              water-usage: water-usage,
              amount-charged: bill-amount,
              payment-block: none,
              is-paid: false
            }
          )
          (map-set customers
            { customer-id: customer-id }
            (merge customer-data {
              total-due: (+ (get total-due customer-data) bill-amount),
              last-billing-block: current-block,
              electricity-usage: u0,
              water-usage: u0
            })
          )
          (ok bill-amount)
        )
      ERR_CUSTOMER_NOT_FOUND
    )
  )
)

(define-public (add-prepaid-balance (amount uint))
  (match (map-get? customer-by-principal { owner: tx-sender })
    customer-ref
      (let ((customer-id (get customer-id customer-ref)))
        (match (get-customer customer-id)
          customer-data
            (begin
              (asserts! (> amount u0) ERR_INVALID_AMOUNT)
              (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
              (map-set customers
                { customer-id: customer-id }
                (merge customer-data {
                  prepaid-balance: (+ (get prepaid-balance customer-data) amount)
                })
              )
              (ok (+ (get prepaid-balance customer-data) amount))
            )
          ERR_CUSTOMER_NOT_FOUND
        )
      )
    ERR_CUSTOMER_NOT_FOUND
  )
)

(define-public (pay-bill)
  (match (map-get? customer-by-principal { owner: tx-sender })
    customer-ref
      (let ((customer-id (get customer-id customer-ref)))
        (match (get-customer customer-id)
          customer-data
            (let ((total-due (get total-due customer-data))
                  (prepaid-balance (get prepaid-balance customer-data))
                  (current-block stacks-block-height)
                  (billing-period (get-current-billing-period customer-id)))
              (asserts! (> total-due u0) ERR_PAYMENT_NOT_DUE)
              (asserts! (>= prepaid-balance total-due) ERR_INSUFFICIENT_BALANCE)
              (map-set customers
                { customer-id: customer-id }
                (merge customer-data {
                  total-due: u0,
                  prepaid-balance: (- prepaid-balance total-due)
                })
              )
              (match (get-billing-history customer-id billing-period)
                billing-data
                  (map-set billing-history
                    { customer-id: customer-id, billing-period: billing-period }
                    (merge billing-data {
                      payment-block: (some current-block),
                      is-paid: true
                    })
                  )
                true
              )
              (ok total-due)
            )
          ERR_CUSTOMER_NOT_FOUND
        )
      )
    ERR_CUSTOMER_NOT_FOUND
  )
)

(define-public (auto-pay-bill (customer-id uint))
  (match (get-customer customer-id)
    customer-data
      (let ((total-due (get total-due customer-data))
            (prepaid-balance (get prepaid-balance customer-data))
            (current-block stacks-block-height)
            (billing-period (get-current-billing-period customer-id)))
        (asserts! (> total-due u0) ERR_PAYMENT_NOT_DUE)
        (asserts! (>= prepaid-balance total-due) ERR_INSUFFICIENT_BALANCE)
        (map-set customers
          { customer-id: customer-id }
          (merge customer-data {
            total-due: u0,
            prepaid-balance: (- prepaid-balance total-due)
          })
        )
        (match (get-billing-history customer-id billing-period)
          billing-data
            (map-set billing-history
              { customer-id: customer-id, billing-period: billing-period }
              (merge billing-data {
                payment-block: (some current-block),
                is-paid: true
              })
            )
          true
        )
        (ok total-due)
      )
    ERR_CUSTOMER_NOT_FOUND
  )
)

(define-public (update-electricity-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (> new-rate u0) ERR_INVALID_AMOUNT)
    (var-set electricity-rate new-rate)
    (ok true)
  )
)

(define-public (update-water-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (> new-rate u0) ERR_INVALID_AMOUNT)
    (var-set water-rate new-rate)
    (ok true)
  )
)

(define-public (update-billing-cycle (new-cycle-blocks uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (> new-cycle-blocks u0) ERR_INVALID_AMOUNT)
    (var-set billing-cycle-blocks new-cycle-blocks)
    (ok true)
  )
)

(define-public (deactivate-customer (customer-id uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (match (get-customer customer-id)
      customer-data
        (begin
          (map-set customers
            { customer-id: customer-id }
            (merge customer-data { is-active: false })
          )
          (ok true)
        )
      ERR_CUSTOMER_NOT_FOUND
    )
  )
)

(define-public (withdraw-contract-balance (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (as-contract (stx-transfer? amount tx-sender CONTRACT_OWNER))
  )
)
