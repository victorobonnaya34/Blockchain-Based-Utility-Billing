(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_CUSTOMER_NOT_FOUND (err u201))
(define-constant ERR_INSUFFICIENT_POINTS (err u202))
(define-constant ERR_INVALID_AMOUNT (err u203))
(define-constant ERR_INVALID_REDEMPTION (err u204))

(define-data-var points-per-stx uint u10)
(define-data-var redemption-rate uint u100)
(define-data-var total-points-awarded uint u0)
(define-data-var total-points-redeemed uint u0)

(define-map loyalty-points
  { customer-id: uint }
  { 
    total-points: uint,
    lifetime-points: uint,
    consecutive-payments: uint,
    last-reward-block: uint
  }
)

(define-map redemption-history
  { customer-id: uint, redemption-id: uint }
  {
    points-redeemed: uint,
    credit-amount: uint,
    redemption-block: uint
  }
)

(define-data-var next-redemption-id uint u1)

(define-read-only (get-loyalty-points (customer-id uint))
  (default-to 
    { total-points: u0, lifetime-points: u0, consecutive-payments: u0, last-reward-block: u0 }
    (map-get? loyalty-points { customer-id: customer-id })
  )
)

(define-read-only (get-redemption-history (customer-id uint) (redemption-id uint))
  (map-get? redemption-history { customer-id: customer-id, redemption-id: redemption-id })
)

(define-read-only (calculate-reward-points (amount-paid uint) (consecutive-payments uint))
  (let ((base-points (* amount-paid (var-get points-per-stx)))
        (bonus-multiplier (if (>= consecutive-payments u5) u2 u1)))
    (* base-points bonus-multiplier)
  )
)

(define-read-only (calculate-credit-amount (points uint))
  (/ points (var-get redemption-rate))
)

(define-read-only (get-loyalty-stats)
  {
    points-per-stx: (var-get points-per-stx),
    redemption-rate: (var-get redemption-rate),
    total-points-awarded: (var-get total-points-awarded),
    total-points-redeemed: (var-get total-points-redeemed)
  }
)

(define-public (award-loyalty-points (customer-id uint) (amount-paid uint))
  (let ((loyalty-data (get-loyalty-points customer-id))
        (consecutive-payments (+ (get consecutive-payments loyalty-data) u1))
        (reward-points (calculate-reward-points amount-paid consecutive-payments))
        (current-block stacks-block-height))
    (map-set loyalty-points
      { customer-id: customer-id }
      {
        total-points: (+ (get total-points loyalty-data) reward-points),
        lifetime-points: (+ (get lifetime-points loyalty-data) reward-points),
        consecutive-payments: consecutive-payments,
        last-reward-block: current-block
      }
    )
    (var-set total-points-awarded (+ (var-get total-points-awarded) reward-points))
    (ok reward-points)
  )
)

(define-public (redeem-points (customer-id uint) (points-to-redeem uint))
  (let ((loyalty-data (get-loyalty-points customer-id))
        (current-points (get total-points loyalty-data))
        (credit-amount (calculate-credit-amount points-to-redeem))
        (redemption-id (var-get next-redemption-id)))
    (asserts! (>= current-points points-to-redeem) ERR_INSUFFICIENT_POINTS)
    (asserts! (> points-to-redeem u0) ERR_INVALID_AMOUNT)
    (asserts! (> credit-amount u0) ERR_INVALID_REDEMPTION)
    (map-set loyalty-points
      { customer-id: customer-id }
      (merge loyalty-data { total-points: (- current-points points-to-redeem) })
    )
    (map-set redemption-history
      { customer-id: customer-id, redemption-id: redemption-id }
      {
        points-redeemed: points-to-redeem,
        credit-amount: credit-amount,
        redemption-block: stacks-block-height
      }
    )
    (var-set next-redemption-id (+ redemption-id u1))
    (var-set total-points-redeemed (+ (var-get total-points-redeemed) points-to-redeem))
    (ok credit-amount)
  )
)
