(define-constant ERR_UNAUTHORIZED (err u600))
(define-constant ERR_CUSTOMER_NOT_FOUND (err u601))
(define-constant ERR_INVALID_TIER (err u602))
(define-constant ERR_INVALID_AMOUNT (err u603))

(define-constant TIER_EFFICIENT u1)
(define-constant TIER_MODERATE u2)
(define-constant TIER_HIGH u3)
(define-constant TIER_EXCESSIVE u4)

(define-data-var efficient-threshold uint u100)
(define-data-var moderate-threshold uint u250)
(define-data-var high-threshold uint u500)

(define-data-var efficient-multiplier uint u80)
(define-data-var moderate-multiplier uint u100)
(define-data-var high-multiplier uint u130)
(define-data-var excessive-multiplier uint u170)

(define-map customer-tier-status
  { customer-id: uint }
  {
    current-tier: uint,
    last-usage: uint,
    tier-changes: uint,
    consecutive-efficient-periods: uint,
    total-savings: uint,
    last-evaluation-block: uint
  }
)

(define-map tier-history
  { customer-id: uint, period: uint }
  {
    tier: uint,
    usage-amount: uint,
    original-cost: uint,
    adjusted-cost: uint,
    savings: uint,
    evaluation-block: uint
  }
)

(define-read-only (get-customer-tier (customer-id uint))
  (default-to
    { current-tier: TIER_MODERATE, last-usage: u0, tier-changes: u0, consecutive-efficient-periods: u0, total-savings: u0, last-evaluation-block: u0 }
    (map-get? customer-tier-status { customer-id: customer-id })
  )
)

(define-read-only (get-tier-history (customer-id uint) (period uint))
  (map-get? tier-history { customer-id: customer-id, period: period })
)

(define-read-only (calculate-tier (total-usage uint))
  (if (<= total-usage (var-get efficient-threshold))
    TIER_EFFICIENT
    (if (<= total-usage (var-get moderate-threshold))
      TIER_MODERATE
      (if (<= total-usage (var-get high-threshold))
        TIER_HIGH
        TIER_EXCESSIVE)))
)

(define-read-only (get-tier-multiplier (tier uint))
  (if (is-eq tier TIER_EFFICIENT)
    (var-get efficient-multiplier)
    (if (is-eq tier TIER_MODERATE)
      (var-get moderate-multiplier)
      (if (is-eq tier TIER_HIGH)
        (var-get high-multiplier)
        (var-get excessive-multiplier))))
)

(define-read-only (calculate-adjusted-cost (original-cost uint) (tier uint))
  (/ (* original-cost (get-tier-multiplier tier)) u100)
)

(define-public (evaluate-usage-tier (customer-id uint) (total-usage uint) (original-cost uint) (period uint))
  (let ((tier-data (get-customer-tier customer-id))
        (new-tier (calculate-tier total-usage))
        (adjusted-cost (calculate-adjusted-cost original-cost new-tier))
        (savings (if (> original-cost adjusted-cost) (- original-cost adjusted-cost) u0))
        (consecutive-efficient (if (is-eq new-tier TIER_EFFICIENT) (+ (get consecutive-efficient-periods tier-data) u1) u0))
        (tier-changed (not (is-eq new-tier (get current-tier tier-data)))))
    (map-set customer-tier-status
      { customer-id: customer-id }
      {
        current-tier: new-tier,
        last-usage: total-usage,
        tier-changes: (if tier-changed (+ (get tier-changes tier-data) u1) (get tier-changes tier-data)),
        consecutive-efficient-periods: consecutive-efficient,
        total-savings: (+ (get total-savings tier-data) savings),
        last-evaluation-block: stacks-block-height
      }
    )
    (map-set tier-history
      { customer-id: customer-id, period: period }
      {
        tier: new-tier,
        usage-amount: total-usage,
        original-cost: original-cost,
        adjusted-cost: adjusted-cost,
        savings: savings,
        evaluation-block: stacks-block-height
      }
    )
    (ok { tier: new-tier, adjusted-cost: adjusted-cost, savings: savings })
  )
)
