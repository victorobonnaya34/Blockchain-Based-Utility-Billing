(define-constant ERR_UNAUTHORIZED (err u400))
(define-constant ERR_INVALID_THRESHOLD (err u401))
(define-constant ERR_INVALID_AMOUNT (err u402))
(define-constant ERR_SCHEDULE_NOT_FOUND (err u403))
(define-constant ERR_INSUFFICIENT_FUNDS (err u404))
(define-constant ERR_SCHEDULE_DISABLED (err u405))

(define-data-var next-schedule-id uint u1)

(define-map emergency-schedules
  { schedule-id: uint }
  {
    customer-id: uint,
    owner: principal,
    threshold-balance: uint,
    top-up-amount: uint,
    max-executions: uint,
    executions-count: uint,
    is-active: bool,
    created-block: uint,
    last-execution-block: (optional uint)
  }
)

(define-map customer-schedules
  { customer-id: uint }
  { schedule-id: uint }
)

(define-map execution-history
  { schedule-id: uint, execution-id: uint }
  {
    triggered-balance: uint,
    amount-topped-up: uint,
    execution-block: uint,
    success: bool
  }
)

(define-read-only (get-emergency-schedule (schedule-id uint))
  (map-get? emergency-schedules { schedule-id: schedule-id })
)

(define-read-only (get-customer-schedule (customer-id uint))
  (match (map-get? customer-schedules { customer-id: customer-id })
    schedule-data (get-emergency-schedule (get schedule-id schedule-data))
    none
  )
)

(define-read-only (get-execution-history (schedule-id uint) (execution-id uint))
  (map-get? execution-history { schedule-id: schedule-id, execution-id: execution-id })
)

(define-public (schedule-emergency-payment (customer-id uint) (threshold-balance uint) (top-up-amount uint) (max-executions uint))
  (let ((schedule-id (var-get next-schedule-id)))
    (asserts! (> threshold-balance u0) ERR_INVALID_THRESHOLD)
    (asserts! (> top-up-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (> max-executions u0) ERR_INVALID_AMOUNT)
    (map-set emergency-schedules
      { schedule-id: schedule-id }
      {
        customer-id: customer-id,
        owner: tx-sender,
        threshold-balance: threshold-balance,
        top-up-amount: top-up-amount,
        max-executions: max-executions,
        executions-count: u0,
        is-active: true,
        created-block: stacks-block-height,
        last-execution-block: none
      }
    )
    (map-set customer-schedules
      { customer-id: customer-id }
      { schedule-id: schedule-id }
    )
    (var-set next-schedule-id (+ schedule-id u1))
    (ok schedule-id)
  )
)

(define-public (check-and-execute-payment (customer-id uint) (current-balance uint))
  (match (get-customer-schedule customer-id)
    schedule-data
      (let ((threshold (get threshold-balance schedule-data))
            (top-up (get top-up-amount schedule-data))
            (max-exec (get max-executions schedule-data))
            (current-exec (get executions-count schedule-data))
            (schedule-id (unwrap-panic (get schedule-id (map-get? customer-schedules { customer-id: customer-id })))))
        (asserts! (get is-active schedule-data) ERR_SCHEDULE_DISABLED)
        (asserts! (< current-exec max-exec) ERR_SCHEDULE_DISABLED)
        (asserts! (<= current-balance threshold) (ok false))
        (try! (stx-transfer? top-up tx-sender (get owner schedule-data)))
        (map-set emergency-schedules
          { schedule-id: schedule-id }
          (merge schedule-data {
            executions-count: (+ current-exec u1),
            last-execution-block: (some stacks-block-height)
          })
        )
        (map-set execution-history
          { schedule-id: schedule-id, execution-id: (+ current-exec u1) }
          {
            triggered-balance: current-balance,
            amount-topped-up: top-up,
            execution-block: stacks-block-height,
            success: true
          }
        )
        (ok true)
      )
    (ok false)
  )
)

(define-public (toggle-schedule (schedule-id uint) (active bool))
  (match (get-emergency-schedule schedule-id)
    schedule-data
      (begin
        (asserts! (is-eq tx-sender (get owner schedule-data)) ERR_UNAUTHORIZED)
        (map-set emergency-schedules
          { schedule-id: schedule-id }
          (merge schedule-data { is-active: active })
        )
        (ok active)
      )
    ERR_SCHEDULE_NOT_FOUND
  )
)
