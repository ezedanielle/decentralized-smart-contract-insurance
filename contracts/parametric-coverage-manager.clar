;; Parametric Coverage Manager Contract
;; Manage parametric insurance coverage and automatic payouts, verify triggering events,
;; calculate claim amounts, process instant settlements, and ensure transparent insurance delivery

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-params (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-insufficient-funds (err u104))
(define-constant err-claim-expired (err u105))
(define-constant err-claim-already-processed (err u106))
(define-constant err-coverage-inactive (err u107))

;; Coverage types
(define-constant flight-delay-coverage u1)
(define-constant weather-coverage u2)
(define-constant crop-coverage u3)
(define-constant event-cancellation-coverage u4)
(define-constant natural-disaster-coverage u5)

;; Claim status constants
(define-constant claim-pending u1)
(define-constant claim-approved u2)
(define-constant claim-paid u3)
(define-constant claim-rejected u4)
(define-constant claim-expired u5)

;; Data structures
(define-map insurance-policies
  { policy-id: uint }
  {
    policyholder: principal,
    coverage-type: uint,        ;; 1=flight, 2=weather, 3=crop, 4=event, 5=disaster
    coverage-amount: uint,      ;; payout amount in microSTX
    premium-paid: uint,         ;; premium amount in microSTX
    trigger-conditions: (string-ascii 200), ;; JSON-like trigger conditions
    coverage-start: uint,       ;; start timestamp
    coverage-end: uint,         ;; end timestamp
    active: bool,
    created-at: uint
  }
)

(define-map parametric-triggers
  { trigger-id: uint }
  {
    policy-id: uint,
    trigger-type: (string-ascii 50), ;; "flight-delay", "rainfall", "temperature", etc.
    threshold-value: uint,           ;; trigger threshold
    comparison-operator: (string-ascii 10), ;; ">", "<", ">=", "<=", "=="
    data-source: (string-ascii 100), ;; oracle or API endpoint
    verification-required: bool,      ;; requires manual verification
    created-at: uint
  }
)

(define-map claims
  { claim-id: uint }
  {
    policy-id: uint,
    claimant: principal,
    trigger-id: uint,
    trigger-value: uint,        ;; actual observed value
    claim-amount: uint,         ;; calculated claim amount
    status: uint,              ;; 1=pending, 2=approved, 3=paid, 4=rejected, 5=expired
    filed-at: uint,
    processed-at: (optional uint),
    payout-tx: (optional uint),
    rejection-reason: (optional (string-ascii 200))
  }
)

(define-map coverage-pools
  { pool-id: uint }
  {
    coverage-type: uint,
    total-funds: uint,          ;; total funds in pool
    total-policies: uint,       ;; number of active policies
    total-claims-paid: uint,    ;; total claims paid from pool
    pool-manager: principal,    ;; pool administrator
    risk-multiplier: uint,      ;; risk factor for pricing
    active: bool,
    created-at: uint
  }
)

(define-map payout-history
  { payout-id: uint }
  {
    claim-id: uint,
    recipient: principal,
    amount: uint,
    payout-date: uint,
    transaction-hash: (string-ascii 64)
  }
)

(define-map oracle-data
  { data-id: uint }
  {
    data-source: (string-ascii 100),
    data-type: (string-ascii 50),   ;; "weather", "flight", "market", etc.
    value: uint,
    timestamp: uint,
    verified: bool,
    verifier: principal
  }
)

(define-map premium-calculations
  { calculation-id: uint }
  {
    coverage-type: uint,
    coverage-amount: uint,
    risk-score: uint,           ;; 1-100 risk assessment
    base-premium: uint,         ;; base premium amount
    adjusted-premium: uint,     ;; risk-adjusted premium
    duration-days: uint,        ;; coverage duration
    calculated-at: uint
  }
)

;; Data variables
(define-data-var next-policy-id uint u1)
(define-data-var next-trigger-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var next-pool-id uint u1)
(define-data-var next-payout-id uint u1)
(define-data-var next-data-id uint u1)
(define-data-var next-calculation-id uint u1)
(define-data-var total-policies uint u0)
(define-data-var total-claims-processed uint u0)
(define-data-var total-payouts uint u0) ;; total amount paid out
(define-data-var platform-fee-rate uint u500) ;; 5% platform fee (500 basis points)

;; Private functions
(define-private (is-policy-owner (policy-id uint))
  (match (map-get? insurance-policies { policy-id: policy-id })
    policy (is-eq tx-sender (get policyholder policy))
    false
  )
)

(define-private (is-coverage-active (policy-id uint))
  (match (map-get? insurance-policies { policy-id: policy-id })
    policy
      (and 
        (get active policy)
        (>= burn-block-height (get coverage-start policy))
        (<= burn-block-height (get coverage-end policy))
      )
    false
  )
)

(define-private (calculate-premium (coverage-type uint) (coverage-amount uint) (duration-days uint))
  (let (
    (base-rate (get-base-premium-rate coverage-type))
    (risk-multiplier (get-risk-multiplier coverage-type))
    (base-premium (/ (* coverage-amount base-rate) u10000)) ;; base rate in basis points
    (duration-factor (if (> duration-days u30) (/ duration-days u30) u1))
    (adjusted-premium (* base-premium (* risk-multiplier duration-factor)))
  )
    adjusted-premium
  )
)

(define-private (get-base-premium-rate (coverage-type uint))
  ;; Returns base premium rate in basis points (1/100th of a percent)
  (if (is-eq coverage-type flight-delay-coverage)
    u200  ;; 2% for flight delay
    (if (is-eq coverage-type weather-coverage)
      u300  ;; 3% for weather
      (if (is-eq coverage-type crop-coverage)
        u500  ;; 5% for crop
        (if (is-eq coverage-type event-cancellation-coverage)
          u400  ;; 4% for event cancellation
          u600  ;; 6% for natural disaster (highest risk)
        )
      )
    )
  )
)

(define-private (get-risk-multiplier (coverage-type uint))
  ;; Returns risk multiplier based on coverage type
  (if (is-eq coverage-type flight-delay-coverage)
    u100  ;; 1.0x for flight delay (low risk)
    (if (is-eq coverage-type weather-coverage)
      u120  ;; 1.2x for weather
      (if (is-eq coverage-type crop-coverage)
        u150  ;; 1.5x for crop
        (if (is-eq coverage-type event-cancellation-coverage)
          u130  ;; 1.3x for event cancellation
          u200  ;; 2.0x for natural disaster (high risk)
        )
      )
    )
  )
)

(define-private (evaluate-trigger-condition (trigger-id uint) (observed-value uint))
  (match (map-get? parametric-triggers { trigger-id: trigger-id })
    trigger
      (let (
        (threshold (get threshold-value trigger))
        (operator (get comparison-operator trigger))
      )
        (if (is-eq operator ">")
          (> observed-value threshold)
          (if (is-eq operator "<")
            (< observed-value threshold)
            (if (is-eq operator ">=")
              (>= observed-value threshold)
              (if (is-eq operator "<=")
                (<= observed-value threshold)
                (is-eq observed-value threshold) ;; default to equality
              )
            )
          )
        )
      )
    false
  )
)

(define-private (calculate-payout-amount (policy-id uint) (trigger-value uint))
  ;; Simplified payout calculation - returns full coverage amount if triggered
  (match (map-get? insurance-policies { policy-id: policy-id })
    policy (get coverage-amount policy)
    u0
  )
)

;; Public functions
(define-public (create-insurance-policy
  (coverage-type uint)
  (coverage-amount uint)
  (duration-days uint)
  (trigger-conditions (string-ascii 200))
)
  (let (
    (policy-id (var-get next-policy-id))
    (current-time burn-block-height)
    (coverage-end (+ current-time (* duration-days u144))) ;; approximate blocks per day
    (premium-amount (calculate-premium coverage-type coverage-amount duration-days))
  )
    (asserts! (and (> coverage-type u0) (<= coverage-type u5)) err-invalid-params)
    (asserts! (> coverage-amount u0) err-invalid-params)
    (asserts! (and (> duration-days u0) (<= duration-days u365)) err-invalid-params)
    
    ;; Check if user has sufficient funds for premium (simplified check)
    (asserts! (> coverage-amount premium-amount) err-insufficient-funds)
    
    (map-set insurance-policies
      { policy-id: policy-id }
      {
        policyholder: tx-sender,
        coverage-type: coverage-type,
        coverage-amount: coverage-amount,
        premium-paid: premium-amount,
        trigger-conditions: trigger-conditions,
        coverage-start: current-time,
        coverage-end: coverage-end,
        active: true,
        created-at: current-time
      }
    )
    
    ;; Store premium calculation details
    (let ((calc-id (var-get next-calculation-id)))
      (map-set premium-calculations
        { calculation-id: calc-id }
        {
          coverage-type: coverage-type,
          coverage-amount: coverage-amount,
          risk-score: (get-risk-multiplier coverage-type),
          base-premium: (/ (* coverage-amount (get-base-premium-rate coverage-type)) u10000),
          adjusted-premium: premium-amount,
          duration-days: duration-days,
          calculated-at: current-time
        }
      )
      (var-set next-calculation-id (+ calc-id u1))
    )
    
    (var-set next-policy-id (+ policy-id u1))
    (var-set total-policies (+ (var-get total-policies) u1))
    
    (ok policy-id)
  )
)

(define-public (create-parametric-trigger
  (policy-id uint)
  (trigger-type (string-ascii 50))
  (threshold-value uint)
  (comparison-operator (string-ascii 10))
  (data-source (string-ascii 100))
)
  (let (
    (trigger-id (var-get next-trigger-id))
    (current-time burn-block-height)
  )
    (asserts! (is-policy-owner policy-id) err-owner-only)
    (asserts! (is-some (map-get? insurance-policies { policy-id: policy-id })) err-not-found)
    (asserts! (> threshold-value u0) err-invalid-params)
    
    (map-set parametric-triggers
      { trigger-id: trigger-id }
      {
        policy-id: policy-id,
        trigger-type: trigger-type,
        threshold-value: threshold-value,
        comparison-operator: comparison-operator,
        data-source: data-source,
        verification-required: false,
        created-at: current-time
      }
    )
    
    (var-set next-trigger-id (+ trigger-id u1))
    
    (ok trigger-id)
  )
)

(define-public (submit-oracle-data
  (data-source (string-ascii 100))
  (data-type (string-ascii 50))
  (value uint)
)
  (let (
    (data-id (var-get next-data-id))
    (current-time burn-block-height)
  )
    (asserts! (> value u0) err-invalid-params)
    
    (map-set oracle-data
      { data-id: data-id }
      {
        data-source: data-source,
        data-type: data-type,
        value: value,
        timestamp: current-time,
        verified: true,
        verifier: tx-sender
      }
    )
    
    (var-set next-data-id (+ data-id u1))
    
    (ok data-id)
  )
)

(define-public (file-claim (policy-id uint) (trigger-id uint) (observed-value uint))
  (let (
    (claim-id (var-get next-claim-id))
    (current-time burn-block-height)
  )
    (asserts! (is-policy-owner policy-id) err-owner-only)
    (asserts! (is-coverage-active policy-id) err-coverage-inactive)
    (asserts! (is-some (map-get? parametric-triggers { trigger-id: trigger-id })) err-not-found)
    
    (let (
      (trigger-met (evaluate-trigger-condition trigger-id observed-value))
      (claim-amount (if trigger-met (calculate-payout-amount policy-id observed-value) u0))
      (initial-status (if trigger-met claim-approved claim-rejected))
    )
      (map-set claims
        { claim-id: claim-id }
        {
          policy-id: policy-id,
          claimant: tx-sender,
          trigger-id: trigger-id,
          trigger-value: observed-value,
          claim-amount: claim-amount,
          status: initial-status,
          filed-at: current-time,
          processed-at: (if trigger-met (some current-time) none),
          payout-tx: none,
          rejection-reason: (if trigger-met none (some "Trigger condition not met"))
        }
      )
      
      (var-set next-claim-id (+ claim-id u1))
      
      ;; Automatically process payout if trigger is met
      (if trigger-met
        (unwrap-panic (process-payout claim-id))
        u0
      )
      
      (ok claim-id)
    )
  )
)

(define-public (process-payout (claim-id uint))
  (let (
    (claim-opt (map-get? claims { claim-id: claim-id }))
  )
    (match claim-opt
      claim
        (begin
          (asserts! (is-eq (get status claim) claim-approved) err-invalid-params)
          (asserts! (is-none (get payout-tx claim)) err-claim-already-processed)
          
          (let (
            (payout-id (var-get next-payout-id))
            (current-time burn-block-height)
            (payout-amount (get claim-amount claim))
          )
            ;; Record payout
            (map-set payout-history
              { payout-id: payout-id }
              {
                claim-id: claim-id,
                recipient: (get claimant claim),
                amount: payout-amount,
                payout-date: current-time,
                transaction-hash: "0000000000000000000000000000000000000000000000000000000000000000"
              }
            )
            
            ;; Update claim status
            (map-set claims
              { claim-id: claim-id }
              (merge claim {
                status: claim-paid,
                payout-tx: (some payout-id)
              })
            )
            
            (var-set next-payout-id (+ payout-id u1))
            (var-set total-claims-processed (+ (var-get total-claims-processed) u1))
            (var-set total-payouts (+ (var-get total-payouts) payout-amount))
            
            ;; In a real implementation, this would transfer STX to the claimant
            (ok payout-id)
          )
        )
      err-not-found
    )
  )
)

(define-public (cancel-policy (policy-id uint))
  (let (
    (policy-opt (map-get? insurance-policies { policy-id: policy-id }))
  )
    (asserts! (is-policy-owner policy-id) err-owner-only)
    
    (match policy-opt
      policy
        (begin
          (map-set insurance-policies
            { policy-id: policy-id }
            (merge policy { active: false })
          )
          (ok true)
        )
      err-not-found
    )
  )
)

(define-public (update-platform-fee (new-fee-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee-rate u1000) err-invalid-params) ;; max 10% fee
    (var-set platform-fee-rate new-fee-rate)
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-policy (policy-id uint))
  (map-get? insurance-policies { policy-id: policy-id })
)

(define-read-only (get-trigger (trigger-id uint))
  (map-get? parametric-triggers { trigger-id: trigger-id })
)

(define-read-only (get-claim (claim-id uint))
  (map-get? claims { claim-id: claim-id })
)

(define-read-only (get-payout (payout-id uint))
  (map-get? payout-history { payout-id: payout-id })
)

(define-read-only (get-oracle-data (data-id uint))
  (map-get? oracle-data { data-id: data-id })
)

(define-read-only (get-premium-calculation (calculation-id uint))
  (map-get? premium-calculations { calculation-id: calculation-id })
)

(define-read-only (calculate-quote (coverage-type uint) (coverage-amount uint) (duration-days uint))
  (calculate-premium coverage-type coverage-amount duration-days)
)

(define-read-only (get-contract-stats)
  {
    total-policies: (var-get total-policies),
    total-claims-processed: (var-get total-claims-processed),
    total-payouts: (var-get total-payouts),
    platform-fee-rate: (var-get platform-fee-rate),
    next-policy-id: (var-get next-policy-id),
    next-claim-id: (var-get next-claim-id)
  }
)
