;; Actuarial Modeling Platform
;; Loss projection and reserve estimation for consulting firms

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-amount (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-unauthorized (err u104))

(define-map loss-projections
  { projection-id: uint }
  {
    policy-class: (string-ascii 50),
    projected-losses: uint,
    confidence-level: uint,
    projection-period: uint,
    actuary: principal,
    timestamp: uint,
    approved: bool
  }
)

(define-map reserve-estimates
  { reserve-id: uint }
  {
    case-reserves: uint,
    ibnr-reserves: uint,
    total-reserves: uint,
    estimation-date: uint,
    actuary: principal,
    approved: bool
  }
)

(define-map rate-filings
  { filing-id: uint }
  {
    proposed-rate: uint,
    current-rate: uint,
    justification: (string-ascii 200),
    filing-date: uint,
    status: (string-ascii 20),
    actuary: principal
  }
)

(define-map authorized-actuaries { actuary: principal } { active: bool })

(define-data-var projection-nonce uint u0)
(define-data-var reserve-nonce uint u0)
(define-data-var filing-nonce uint u0)

(define-public (authorize-actuary (actuary principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set authorized-actuaries { actuary: actuary } { active: true }))
  )
)

(define-public (create-loss-projection (policy-class (string-ascii 50)) (projected-losses uint) (confidence-level uint) (projection-period uint))
  (let ((projection-id (var-get projection-nonce)))
    (asserts! (is-authorized tx-sender) err-unauthorized)
    (asserts! (> projected-losses u0) err-invalid-amount)
    (asserts! (<= confidence-level u100) err-invalid-amount)
    (var-set projection-nonce (+ projection-id u1))
    (ok (map-set loss-projections
      { projection-id: projection-id }
      {
        policy-class: policy-class,
        projected-losses: projected-losses,
        confidence-level: confidence-level,
        projection-period: projection-period,
        actuary: tx-sender,
        timestamp: stacks-block-height,
        approved: false
      }
    ))
  )
)

(define-public (approve-projection (projection-id uint))
  (let ((projection (unwrap! (map-get? loss-projections { projection-id: projection-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set loss-projections
      { projection-id: projection-id }
      (merge projection { approved: true })
    ))
  )
)

(define-public (create-reserve-estimate (case-reserves uint) (ibnr-reserves uint))
  (let 
    (
      (reserve-id (var-get reserve-nonce))
      (total (+ case-reserves ibnr-reserves))
    )
    (asserts! (is-authorized tx-sender) err-unauthorized)
    (asserts! (> total u0) err-invalid-amount)
    (var-set reserve-nonce (+ reserve-id u1))
    (ok (map-set reserve-estimates
      { reserve-id: reserve-id }
      {
        case-reserves: case-reserves,
        ibnr-reserves: ibnr-reserves,
        total-reserves: total,
        estimation-date: stacks-block-height,
        actuary: tx-sender,
        approved: false
      }
    ))
  )
)

(define-public (approve-reserve (reserve-id uint))
  (let ((reserve (unwrap! (map-get? reserve-estimates { reserve-id: reserve-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set reserve-estimates
      { reserve-id: reserve-id }
      (merge reserve { approved: true })
    ))
  )
)

(define-public (submit-rate-filing (proposed-rate uint) (current-rate uint) (justification (string-ascii 200)))
  (let ((filing-id (var-get filing-nonce)))
    (asserts! (is-authorized tx-sender) err-unauthorized)
    (asserts! (> proposed-rate u0) err-invalid-amount)
    (var-set filing-nonce (+ filing-id u1))
    (ok (map-set rate-filings
      { filing-id: filing-id }
      {
        proposed-rate: proposed-rate,
        current-rate: current-rate,
        justification: justification,
        filing-date: stacks-block-height,
        status: "pending",
        actuary: tx-sender
      }
    ))
  )
)

(define-public (update-filing-status (filing-id uint) (new-status (string-ascii 20)))
  (let ((filing (unwrap! (map-get? rate-filings { filing-id: filing-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set rate-filings
      { filing-id: filing-id }
      (merge filing { status: new-status })
    ))
  )
)

(define-read-only (get-loss-projection (projection-id uint))
  (map-get? loss-projections { projection-id: projection-id })
)

(define-read-only (get-reserve-estimate (reserve-id uint))
  (map-get? reserve-estimates { reserve-id: reserve-id })
)

(define-read-only (get-rate-filing (filing-id uint))
  (map-get? rate-filings { filing-id: filing-id })
)

(define-read-only (is-authorized (actuary principal))
  (default-to false (get active (map-get? authorized-actuaries { actuary: actuary })))
)

(define-read-only (get-projection-count)
  (ok (var-get projection-nonce))
)

(define-read-only (get-reserve-count)
  (ok (var-get reserve-nonce))
)

(define-read-only (get-filing-count)
  (ok (var-get filing-nonce))
)
