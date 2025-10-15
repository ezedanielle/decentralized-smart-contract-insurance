;; Community Underwriting System Contract
;; Enable community-driven insurance underwriting, assess risks collectively,
;; manage insurance pools, calculate fair premiums, and distribute underwriting profits transparently

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-params (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-insufficient-funds (err u104))
(define-constant err-insufficient-stake (err u105))
(define-constant err-voting-closed (err u106))
(define-constant err-already-voted (err u107))
(define-constant err-pool-inactive (err u108))

;; Voting and consensus thresholds
(define-constant minimum-underwriter-stake u1000000) ;; 1 STX minimum stake
(define-constant consensus-threshold u6000) ;; 60% consensus required
(define-constant voting-period u1440) ;; ~24 hours in blocks
(define-constant maximum-risk-score u1000) ;; maximum risk score

;; Pool status constants
(define-constant pool-active u1)
(define-constant pool-suspended u2)
(define-constant pool-closed u3)

;; Data structures
(define-map underwriting-pools
  { pool-id: uint }
  {
    pool-name: (string-ascii 100),
    coverage-type: uint,        ;; type of risks covered
    total-capital: uint,        ;; total capital in pool
    available-capital: uint,    ;; available for new policies
    locked-capital: uint,       ;; capital locked in active policies
    total-underwriters: uint,   ;; number of active underwriters
    minimum-stake: uint,        ;; minimum stake to participate
    risk-appetite: uint,        ;; 1-100 risk tolerance
    profit-share-rate: uint,    ;; profit sharing percentage
    pool-manager: principal,    ;; pool administrator
    status: uint,              ;; 1=active, 2=suspended, 3=closed
    created-at: uint
  }
)

(define-map underwriter-stakes
  { pool-id: uint, underwriter: principal }
  {
    stake-amount: uint,         ;; amount staked
    voting-power: uint,         ;; calculated voting power
    profit-share: uint,         ;; share of profits earned
    reputation-score: uint,     ;; underwriter reputation (0-1000)
    active: bool,
    joined-at: uint,
    last-vote: uint
  }
)

(define-map risk-assessments
  { assessment-id: uint }
  {
    pool-id: uint,
    assessed-risk: (string-ascii 200), ;; description of risk being assessed
    risk-score: uint,           ;; calculated risk score (0-1000)
    recommended-premium: uint,   ;; recommended premium rate
    assessment-data: (string-ascii 500), ;; JSON-like risk data
    assessor: principal,
    assessment-date: uint,
    votes-for: uint,           ;; votes supporting assessment
    votes-against: uint,       ;; votes against assessment
    total-voters: uint,        ;; number of voters
    consensus-reached: bool,    ;; whether consensus was achieved
    voting-deadline: uint
  }
)

(define-map underwriter-votes
  { assessment-id: uint, voter: principal }
  {
    vote: bool,                ;; true=support, false=oppose
    voting-power-used: uint,   ;; voting power at time of vote
    vote-timestamp: uint,
    rationale: (optional (string-ascii 200)) ;; optional reasoning
  }
)

(define-map pool-governance
  { governance-id: uint }
  {
    pool-id: uint,
    proposal-type: (string-ascii 50), ;; "risk-criteria", "fee-change", "pool-parameters"
    proposal-description: (string-ascii 300),
    proposed-changes: (string-ascii 500), ;; JSON-like change description
    proposer: principal,
    votes-for: uint,
    votes-against: uint,
    voting-deadline: uint,
    executed: bool,
    created-at: uint
  }
)

(define-map profit-distributions
  { distribution-id: uint }
  {
    pool-id: uint,
    total-profits: uint,        ;; total profits to distribute
    distribution-date: uint,
    profits-per-share: uint,    ;; profits per unit of stake
    total-shares: uint,         ;; total shares in pool
    distributed: bool
  }
)

(define-map underwriter-earnings
  { pool-id: uint, underwriter: principal }
  {
    total-earnings: uint,       ;; lifetime earnings
    pending-earnings: uint,     ;; earnings pending distribution
    last-claimed: uint,         ;; last claim timestamp
    successful-assessments: uint, ;; number of accurate assessments
    total-assessments: uint,    ;; total assessments made
    accuracy-rate: uint         ;; assessment accuracy percentage
  }
)

(define-map pool-analytics
  { pool-id: uint, period: uint }
  {
    policies-underwritten: uint,
    total-premiums-collected: uint,
    claims-paid: uint,
    profit-generated: uint,
    loss-ratio: uint,          ;; claims paid / premiums collected
    expense-ratio: uint,       ;; expenses / premiums
    combined-ratio: uint,      ;; loss ratio + expense ratio
    roi: uint                 ;; return on investment
  }
)

;; Data variables
(define-data-var next-pool-id uint u1)
(define-data-var next-assessment-id uint u1)
(define-data-var next-governance-id uint u1)
(define-data-var next-distribution-id uint u1)
(define-data-var total-pools uint u0)
(define-data-var total-underwriters uint u0)
(define-data-var total-capital-pooled uint u0)
(define-data-var platform-fee-rate uint u300) ;; 3% platform fee

;; Private functions
(define-private (is-pool-manager (pool-id uint))
  (match (map-get? underwriting-pools { pool-id: pool-id })
    pool (is-eq tx-sender (get pool-manager pool))
    false
  )
)

(define-private (is-pool-underwriter (pool-id uint))
  (match (map-get? underwriter-stakes { pool-id: pool-id, underwriter: tx-sender })
    stake (get active stake)
    false
  )
)

(define-private (calculate-voting-power (stake-amount uint) (reputation-score uint))
  ;; Voting power = stake amount + reputation bonus
  (let (
    (base-power stake-amount)
    (reputation-bonus (/ (* stake-amount reputation-score) u1000)) ;; reputation bonus
  )
    (+ base-power reputation-bonus)
  )
)

(define-private (calculate-consensus (votes-for uint) (votes-against uint))
  (let (
    (total-votes (+ votes-for votes-against))
    (approval-rate (if (> total-votes u0) (/ (* votes-for u10000) total-votes) u0))
  )
    (>= approval-rate consensus-threshold)
  )
)

(define-private (calculate-risk-adjusted-premium (base-premium uint) (risk-score uint))
  ;; Adjust premium based on risk score
  (let (
    (risk-multiplier (+ u100 (/ risk-score u10))) ;; risk multiplier based on score
    (adjusted-premium (/ (* base-premium risk-multiplier) u100))
  )
    adjusted-premium
  )
)

(define-private (update-underwriter-reputation (underwriter principal) (assessment-accurate bool))
  ;; Update reputation based on assessment accuracy
  ;; This is a simplified implementation
  (match (map-get? underwriter-earnings { pool-id: u1, underwriter: underwriter })
    earnings
      (let (
        (new-total (+ (get total-assessments earnings) u1))
        (new-successful (if assessment-accurate (+ (get successful-assessments earnings) u1) (get successful-assessments earnings)))
        (new-accuracy (if (> new-total u0) (/ (* new-successful u100) new-total) u0))
      )
        (map-set underwriter-earnings
          { pool-id: u1, underwriter: underwriter }
          (merge earnings {
            total-assessments: new-total,
            successful-assessments: new-successful,
            accuracy-rate: new-accuracy
          })
        )
        new-accuracy
      )
    u50 ;; default accuracy for new underwriters
  )
)

;; Public functions
(define-public (create-underwriting-pool
  (pool-name (string-ascii 100))
  (coverage-type uint)
  (minimum-stake uint)
  (risk-appetite uint)
  (initial-capital uint)
)
  (let (
    (pool-id (var-get next-pool-id))
    (current-time burn-block-height)
  )
    (asserts! (> (len pool-name) u0) err-invalid-params)
    (asserts! (> minimum-stake u0) err-invalid-params)
    (asserts! (and (> risk-appetite u0) (<= risk-appetite u100)) err-invalid-params)
    (asserts! (>= initial-capital minimum-underwriter-stake) err-insufficient-funds)
    
    (map-set underwriting-pools
      { pool-id: pool-id }
      {
        pool-name: pool-name,
        coverage-type: coverage-type,
        total-capital: initial-capital,
        available-capital: initial-capital,
        locked-capital: u0,
        total-underwriters: u1,
        minimum-stake: minimum-stake,
        risk-appetite: risk-appetite,
        profit-share-rate: u8000, ;; 80% profit sharing
        pool-manager: tx-sender,
        status: pool-active,
        created-at: current-time
      }
    )
    
    ;; Add creator as first underwriter
    (map-set underwriter-stakes
      { pool-id: pool-id, underwriter: tx-sender }
      {
        stake-amount: initial-capital,
        voting-power: (calculate-voting-power initial-capital u500), ;; default reputation
        profit-share: u0,
        reputation-score: u500,
        active: true,
        joined-at: current-time,
        last-vote: u0
      }
    )
    
    ;; Initialize earnings tracking
    (map-set underwriter-earnings
      { pool-id: pool-id, underwriter: tx-sender }
      {
        total-earnings: u0,
        pending-earnings: u0,
        last-claimed: current-time,
        successful-assessments: u0,
        total-assessments: u0,
        accuracy-rate: u500 ;; 50% default accuracy
      }
    )
    
    (var-set next-pool-id (+ pool-id u1))
    (var-set total-pools (+ (var-get total-pools) u1))
    (var-set total-underwriters (+ (var-get total-underwriters) u1))
    (var-set total-capital-pooled (+ (var-get total-capital-pooled) initial-capital))
    
    (ok pool-id)
  )
)

(define-public (join-underwriting-pool (pool-id uint) (stake-amount uint))
  (let (
    (pool-opt (map-get? underwriting-pools { pool-id: pool-id }))
    (current-time burn-block-height)
  )
    (asserts! (is-some pool-opt) err-not-found)
    (asserts! (>= stake-amount minimum-underwriter-stake) err-insufficient-stake)
    
    (match pool-opt
      pool
        (begin
          (asserts! (is-eq (get status pool) pool-active) err-pool-inactive)
          (asserts! (>= stake-amount (get minimum-stake pool)) err-insufficient-stake)
          (asserts! (is-none (map-get? underwriter-stakes { pool-id: pool-id, underwriter: tx-sender })) err-already-exists)
          
          (map-set underwriter-stakes
            { pool-id: pool-id, underwriter: tx-sender }
            {
              stake-amount: stake-amount,
              voting-power: (calculate-voting-power stake-amount u500), ;; default reputation
              profit-share: u0,
              reputation-score: u500,
              active: true,
              joined-at: current-time,
              last-vote: u0
            }
          )
          
          ;; Initialize earnings tracking
          (map-set underwriter-earnings
            { pool-id: pool-id, underwriter: tx-sender }
            {
              total-earnings: u0,
              pending-earnings: u0,
              last-claimed: current-time,
              successful-assessments: u0,
              total-assessments: u0,
              accuracy-rate: u500
            }
          )
          
          ;; Update pool totals
          (map-set underwriting-pools
            { pool-id: pool-id }
            (merge pool {
              total-capital: (+ (get total-capital pool) stake-amount),
              available-capital: (+ (get available-capital pool) stake-amount),
              total-underwriters: (+ (get total-underwriters pool) u1)
            })
          )
          
          (var-set total-underwriters (+ (var-get total-underwriters) u1))
          (var-set total-capital-pooled (+ (var-get total-capital-pooled) stake-amount))
          
          (ok true)
        )
      err-not-found
    )
  )
)

(define-public (submit-risk-assessment
  (pool-id uint)
  (assessed-risk (string-ascii 200))
  (risk-score uint)
  (recommended-premium uint)
  (assessment-data (string-ascii 500))
)
  (let (
    (assessment-id (var-get next-assessment-id))
    (current-time burn-block-height)
    (voting-deadline (+ current-time voting-period))
  )
    (asserts! (is-pool-underwriter pool-id) err-insufficient-stake)
    (asserts! (<= risk-score maximum-risk-score) err-invalid-params)
    (asserts! (> recommended-premium u0) err-invalid-params)
    (asserts! (> (len assessed-risk) u0) err-invalid-params)
    
    (map-set risk-assessments
      { assessment-id: assessment-id }
      {
        pool-id: pool-id,
        assessed-risk: assessed-risk,
        risk-score: risk-score,
        recommended-premium: recommended-premium,
        assessment-data: assessment-data,
        assessor: tx-sender,
        assessment-date: current-time,
        votes-for: u0,
        votes-against: u0,
        total-voters: u0,
        consensus-reached: false,
        voting-deadline: voting-deadline
      }
    )
    
    (var-set next-assessment-id (+ assessment-id u1))
    
    (ok assessment-id)
  )
)

(define-public (vote-on-assessment (assessment-id uint) (support bool) (rationale (optional (string-ascii 200))))
  (let (
    (assessment-opt (map-get? risk-assessments { assessment-id: assessment-id }))
    (current-time burn-block-height)
  )
    (asserts! (is-some assessment-opt) err-not-found)
    
    (match assessment-opt
      assessment
        (begin
          (asserts! (<= current-time (get voting-deadline assessment)) err-voting-closed)
          (asserts! (is-pool-underwriter (get pool-id assessment)) err-insufficient-stake)
          (asserts! (is-none (map-get? underwriter-votes { assessment-id: assessment-id, voter: tx-sender })) err-already-voted)
          
          (let (
            (stake-info (unwrap-panic (map-get? underwriter-stakes { pool-id: (get pool-id assessment), underwriter: tx-sender })))
            (voting-power (get voting-power stake-info))
            (new-votes-for (if support (+ (get votes-for assessment) voting-power) (get votes-for assessment)))
            (new-votes-against (if support (get votes-against assessment) (+ (get votes-against assessment) voting-power)))
            (new-total-voters (+ (get total-voters assessment) u1))
            (consensus-reached (calculate-consensus new-votes-for new-votes-against))
          )
            ;; Record vote
            (map-set underwriter-votes
              { assessment-id: assessment-id, voter: tx-sender }
              {
                vote: support,
                voting-power-used: voting-power,
                vote-timestamp: current-time,
                rationale: rationale
              }
            )
            
            ;; Update assessment
            (map-set risk-assessments
              { assessment-id: assessment-id }
              (merge assessment {
                votes-for: new-votes-for,
                votes-against: new-votes-against,
                total-voters: new-total-voters,
                consensus-reached: consensus-reached
              })
            )
            
            ;; Update underwriter's last vote time
            (map-set underwriter-stakes
              { pool-id: (get pool-id assessment), underwriter: tx-sender }
              (merge stake-info { last-vote: current-time })
            )
            
            (ok consensus-reached)
          )
        )
      err-not-found
    )
  )
)

(define-public (distribute-profits (pool-id uint) (total-profits uint))
  (let (
    (pool-opt (map-get? underwriting-pools { pool-id: pool-id }))
    (distribution-id (var-get next-distribution-id))
    (current-time burn-block-height)
  )
    (asserts! (is-pool-manager pool-id) err-owner-only)
    (asserts! (> total-profits u0) err-invalid-params)
    
    (match pool-opt
      pool
        (let (
          (total-capital (get total-capital pool))
          (profits-per-share (if (> total-capital u0) (/ total-profits total-capital) u0))
        )
          (map-set profit-distributions
            { distribution-id: distribution-id }
            {
              pool-id: pool-id,
              total-profits: total-profits,
              distribution-date: current-time,
              profits-per-share: profits-per-share,
              total-shares: total-capital,
              distributed: false
            }
          )
          
          (var-set next-distribution-id (+ distribution-id u1))
          
          (ok distribution-id)
        )
      err-not-found
    )
  )
)

(define-public (claim-earnings (pool-id uint))
  (let (
    (earnings-opt (map-get? underwriter-earnings { pool-id: pool-id, underwriter: tx-sender }))
    (current-time burn-block-height)
  )
    (asserts! (is-pool-underwriter pool-id) err-insufficient-stake)
    
    (match earnings-opt
      earnings
        (begin
          (asserts! (> (get pending-earnings earnings) u0) err-insufficient-funds)
          
          (let (
            (claimable-amount (get pending-earnings earnings))
          )
            (map-set underwriter-earnings
              { pool-id: pool-id, underwriter: tx-sender }
              (merge earnings {
                total-earnings: (+ (get total-earnings earnings) claimable-amount),
                pending-earnings: u0,
                last-claimed: current-time
              })
            )
            
            ;; In a real implementation, this would transfer STX to the underwriter
            (ok claimable-amount)
          )
        )
      err-not-found
    )
  )
)

(define-public (update-pool-parameters (pool-id uint) (new-risk-appetite uint) (new-minimum-stake uint))
  (let (
    (pool-opt (map-get? underwriting-pools { pool-id: pool-id }))
  )
    (asserts! (is-pool-manager pool-id) err-owner-only)
    (asserts! (and (> new-risk-appetite u0) (<= new-risk-appetite u100)) err-invalid-params)
    (asserts! (> new-minimum-stake u0) err-invalid-params)
    
    (match pool-opt
      pool
        (begin
          (map-set underwriting-pools
            { pool-id: pool-id }
            (merge pool {
              risk-appetite: new-risk-appetite,
              minimum-stake: new-minimum-stake
            })
          )
          (ok true)
        )
      err-not-found
    )
  )
)

;; Read-only functions
(define-read-only (get-pool (pool-id uint))
  (map-get? underwriting-pools { pool-id: pool-id })
)

(define-read-only (get-underwriter-stake (pool-id uint) (underwriter principal))
  (map-get? underwriter-stakes { pool-id: pool-id, underwriter: underwriter })
)

(define-read-only (get-risk-assessment (assessment-id uint))
  (map-get? risk-assessments { assessment-id: assessment-id })
)

(define-read-only (get-vote (assessment-id uint) (voter principal))
  (map-get? underwriter-votes { assessment-id: assessment-id, voter: voter })
)

(define-read-only (get-earnings (pool-id uint) (underwriter principal))
  (map-get? underwriter-earnings { pool-id: pool-id, underwriter: underwriter })
)

(define-read-only (get-pool-analytics (pool-id uint) (period uint))
  (map-get? pool-analytics { pool-id: pool-id, period: period })
)

(define-read-only (calculate-premium-quote (base-premium uint) (risk-score uint))
  (calculate-risk-adjusted-premium base-premium risk-score)
)

(define-read-only (get-contract-stats)
  {
    total-pools: (var-get total-pools),
    total-underwriters: (var-get total-underwriters),
    total-capital-pooled: (var-get total-capital-pooled),
    platform-fee-rate: (var-get platform-fee-rate),
    next-pool-id: (var-get next-pool-id),
    next-assessment-id: (var-get next-assessment-id)
  }
)
