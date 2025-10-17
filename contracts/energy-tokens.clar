;; title: GreenFund - Energy Tokens Contract
;; version: 1.0.0
;; summary: Tokenized renewable energy project ownership and dividend distribution
;; description: Manages energy token issuance, transfers, dividend distribution, and yield tracking

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-TOKEN-NOT-FOUND (err u201))
(define-constant ERR-INSUFFICIENT-BALANCE (err u202))
(define-constant ERR-PROJECT-NOT-FOUND (err u203))
(define-constant ERR-INVALID-AMOUNT (err u204))
(define-constant ERR-DIVIDEND-NOT-AVAILABLE (err u205))
(define-constant ERR-ALREADY-CLAIMED (err u206))
(define-constant ERR-PROJECT-NOT-OPERATIONAL (err u207))
(define-constant ERR-INVALID-YIELD-RATE (err u208))
(define-constant ERR-TRANSFER-FAILED (err u209))
(define-constant ERR-PORTFOLIO-NOT-FOUND (err u210))

;; Token constants
(define-constant TOKEN-NAME "GreenFund Energy Token")
(define-constant TOKEN-SYMBOL "GREEN")
(define-constant TOKEN-DECIMALS u8)
(define-constant MAX-SUPPLY u1000000000000) ;; 100 billion tokens max

;; Dividend constants
(define-constant MIN-DIVIDEND-AMOUNT u1000) ;; 0.001 STX minimum
(define-constant DIVIDEND-DISTRIBUTION-PERIOD u144) ;; ~24 hours in blocks
(define-constant YIELD-CALCULATION-PERIOD u4320) ;; ~30 days in blocks
(define-constant MAX-YIELD-RATE u5000) ;; 50% max annual yield

;; Performance constants
(define-constant PERFORMANCE-BONUS-THRESHOLD u11000) ;; 110% of estimate
(define-constant PERFORMANCE-PENALTY_THRESHOLD u9000) ;; 90% of estimate
(define-constant BONUS-MULTIPLIER u110) ;; 1.1x bonus
(define-constant PENALTY-MULTIPLIER u90) ;; 0.9x penalty

;; Data variables
(define-data-var next-token-id uint u1)
(define-data-var next-dividend-id uint u1)
(define-data-var contract-owner principal tx-sender)
(define-data-var total-tokens-issued uint u0)
(define-data-var total-dividends-distributed uint u0)
(define-data-var total-energy-produced uint u0) ;; Total MWh * 1000
(define-data-var average-yield-rate uint u0) ;; Annual yield % * 100
(define-data-var last-yield-update uint u0)

;; Energy token data structure
(define-map energy-tokens uint {
  project-id: uint,
  holder: principal,
  token-amount: uint,
  purchase-price: uint, ;; STX paid for tokens
  purchase-date: uint,
  dividend-claimed: uint, ;; Total dividends claimed
  energy-share: uint, ;; Share of project in basis points (1/10000)
  last-dividend-claim: uint,
  yield-rate: uint, ;; Annual yield % * 100
  status: (string-ascii 20) ;; "active", "locked", "sold"
})

;; Project token registry
(define-map project-tokens uint {
  total-tokens: uint,
  tokens-distributed: uint,
  token-holders: uint,
  dividend-pool: uint,
  energy-produced: uint, ;; Actual MWh * 1000
  energy-estimate: uint, ;; Projected MWh * 1000
  performance-ratio: uint, ;; Actual/Estimate * 100
  operational-date: (optional uint),
  last-dividend-distribution: uint
})

;; User token balances by project
(define-map user-project-tokens { user: principal, project-id: uint } {
  token-amount: uint,
  energy-share: uint,
  unclaimed-dividends: uint,
  total-dividends-earned: uint
})

;; Dividend distribution records
(define-map dividend-distributions uint {
  project-id: uint,
  distribution-date: uint,
  total-amount: uint, ;; STX distributed
  energy-produced: uint, ;; MWh * 1000 for period
  distribution-rate: uint, ;; STX per token
  recipients: uint, ;; Number of token holders
  performance-bonus: bool
})

;; User dividend claims
(define-map user-dividend-claims { user: principal, dividend-id: uint } {
  token-amount: uint,
  dividend-amount: uint,
  claim-date: uint,
  claimed: bool
})

;; Token transfer history
(define-map token-transfers uint {
  token-id: uint,
  from: principal,
  to: principal,
  amount: uint,
  transfer-date: uint,
  transfer-price: (optional uint)
})

;; User portfolio summary
(define-map user-portfolios principal {
  total-tokens: uint,
  projects-invested: uint,
  total-investment: uint,
  total-dividends: uint,
  portfolio-yield: uint, ;; Weighted average yield
  last-activity: uint
})

;; Public function: Issue energy tokens for project investment
(define-public (issue-tokens (project-id uint) (holder principal) (token-amount uint) (purchase-price uint) (energy-share uint))
  (let (
    (token-id (var-get next-token-id))
    (current-time stacks-block-height)
  )
    ;; Only contract owner can issue tokens
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (> token-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (> purchase-price u0) ERR-INVALID-AMOUNT)
    (asserts! (<= energy-share u10000) ERR-INVALID-AMOUNT) ;; Max 100% share
    
    ;; Create token record
    (map-set energy-tokens token-id {
      project-id: project-id,
      holder: holder,
      token-amount: token-amount,
      purchase-price: purchase-price,
      purchase-date: current-time,
      dividend-claimed: u0,
      energy-share: energy-share,
      last-dividend-claim: current-time,
      yield-rate: u0, ;; Will be calculated when project becomes operational
      status: "active"
    })
    
    ;; Update project token registry
    (let (
      (project-token-info (default-to {
        total-tokens: u0,
        tokens-distributed: u0,
        token-holders: u0,
        dividend-pool: u0,
        energy-produced: u0,
        energy-estimate: u0,
        performance-ratio: u0,
        operational-date: none,
        last-dividend-distribution: u0
      } (map-get? project-tokens project-id)))
    )
      (map-set project-tokens project-id (merge project-token-info {
        total-tokens: (+ (get total-tokens project-token-info) token-amount),
        tokens-distributed: (+ (get tokens-distributed project-token-info) token-amount),
        token-holders: (+ (get token-holders project-token-info) u1)
      }))
    )
    
    ;; Update user project tokens
    (let (
      (user-key { user: holder, project-id: project-id })
      (existing-tokens (default-to {
        token-amount: u0,
        energy-share: u0,
        unclaimed-dividends: u0,
        total-dividends-earned: u0
      } (map-get? user-project-tokens user-key)))
    )
      (map-set user-project-tokens user-key {
        token-amount: (+ (get token-amount existing-tokens) token-amount),
        energy-share: (+ (get energy-share existing-tokens) energy-share),
        unclaimed-dividends: (get unclaimed-dividends existing-tokens),
        total-dividends-earned: (get total-dividends-earned existing-tokens)
      })
    )
    
    ;; Update user portfolio
    (unwrap-panic (update-user-portfolio holder token-amount purchase-price))
    
    ;; Update global counters
    (var-set next-token-id (+ token-id u1))
    (var-set total-tokens-issued (+ (var-get total-tokens-issued) token-amount))
    
    (ok token-id)
  )
)

;; Public function: Transfer energy tokens
(define-public (transfer-tokens (token-id uint) (to principal) (amount uint) (transfer-price (optional uint)))
  (let (
    (token (unwrap! (map-get? energy-tokens token-id) ERR-TOKEN-NOT-FOUND))
    (current-time stacks-block-height)
  )
    ;; Only token holder can transfer
    (asserts! (is-eq tx-sender (get holder token)) ERR-NOT-AUTHORIZED)
    (asserts! (>= (get token-amount token) amount) ERR-INSUFFICIENT-BALANCE)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    
    ;; Create new token for recipient if partial transfer
    (if (< amount (get token-amount token))
      ;; Partial transfer - split token
      (let (
        (new-token-id (var-get next-token-id))
        (remaining-amount (- (get token-amount token) amount))
        (transfer-share (/ (* (get energy-share token) amount) (get token-amount token)))
        (remaining-share (- (get energy-share token) transfer-share))
      )
        ;; Create new token for recipient
        (map-set energy-tokens new-token-id (merge token {
          holder: to,
          token-amount: amount,
          energy-share: transfer-share,
          purchase-date: current-time,
          dividend-claimed: u0,
          last-dividend-claim: current-time
        }))
        
        ;; Update original token
        (map-set energy-tokens token-id (merge token {
          token-amount: remaining-amount,
          energy-share: remaining-share
        }))
        
        (var-set next-token-id (+ new-token-id u1))
      )
      ;; Full transfer - change owner
      (map-set energy-tokens token-id (merge token {
        holder: to,
        purchase-date: current-time,
        last-dividend-claim: current-time
      }))
    )
    
    ;; Record transfer
    (map-set token-transfers (var-get next-token-id) {
      token-id: token-id,
      from: tx-sender,
      to: to,
      amount: amount,
      transfer-date: current-time,
      transfer-price: transfer-price
    })
    
    ;; Update user project tokens for both parties
    (unwrap-panic (update-user-project-token-balance (get project-id token) tx-sender (- u0 amount)))
    (unwrap-panic (update-user-project-token-balance (get project-id token) to amount))
    
    (ok true)
  )
)

;; Public function: Distribute dividends for energy production
(define-public (distribute-dividends (project-id uint) (energy-produced uint) (dividend-amount uint))
  (let (
    (dividend-id (var-get next-dividend-id))
    (current-time stacks-block-height)
    (project-info (unwrap! (map-get? project-tokens project-id) ERR-PROJECT-NOT-FOUND))
    (total-tokens (get total-tokens project-info))
    (distribution-rate (if (> total-tokens u0) (/ dividend-amount total-tokens) u0))
  )
    ;; Only contract owner can distribute dividends
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (> dividend-amount MIN-DIVIDEND-AMOUNT) ERR-INVALID-AMOUNT)
    (asserts! (> energy-produced u0) ERR-INVALID-AMOUNT)
    (asserts! (> total-tokens u0) ERR-PROJECT-NOT-FOUND)
    
    ;; Calculate performance bonus/penalty
    (let (
      (energy-estimate (get energy-estimate project-info))
      (performance-ratio (if (> energy-estimate u0) (/ (* energy-produced u10000) energy-estimate) u10000))
      (has-bonus (>= performance-ratio PERFORMANCE-BONUS-THRESHOLD))
      (has-penalty (< performance-ratio PERFORMANCE-PENALTY_THRESHOLD))
      (adjusted-amount (if has-bonus 
                         (/ (* dividend-amount BONUS-MULTIPLIER) u100)
                         (if has-penalty
                           (/ (* dividend-amount PENALTY-MULTIPLIER) u100)
                           dividend-amount)))
    )
      ;; Create dividend distribution record
      (map-set dividend-distributions dividend-id {
        project-id: project-id,
        distribution-date: current-time,
        total-amount: adjusted-amount,
        energy-produced: energy-produced,
        distribution-rate: (if (> total-tokens u0) (/ adjusted-amount total-tokens) u0),
        recipients: (get token-holders project-info),
        performance-bonus: has-bonus
      })
      
      ;; Update project token info
      (map-set project-tokens project-id (merge project-info {
        dividend-pool: (+ (get dividend-pool project-info) adjusted-amount),
        energy-produced: (+ (get energy-produced project-info) energy-produced),
        performance-ratio: performance-ratio,
        last-dividend-distribution: current-time
      }))
    )
    
    ;; Update global statistics
    (var-set total-dividends-distributed (+ (var-get total-dividends-distributed) dividend-amount))
    (var-set total-energy-produced (+ (var-get total-energy-produced) energy-produced))
    (var-set next-dividend-id (+ dividend-id u1))
    
    (ok dividend-id)
  )
)

;; Public function: Claim dividends for user tokens
(define-public (claim-dividends (project-id uint) (dividend-id uint))
  (let (
    (user-tokens (unwrap! (map-get? user-project-tokens { user: tx-sender, project-id: project-id }) ERR-TOKEN-NOT-FOUND))
    (dividend-info (unwrap! (map-get? dividend-distributions dividend-id) ERR-DIVIDEND-NOT-AVAILABLE))
    (claim-key { user: tx-sender, dividend-id: dividend-id })
    (existing-claim (map-get? user-dividend-claims claim-key))
  )
    ;; Verify dividend is for correct project and not already claimed
    (asserts! (is-eq (get project-id dividend-info) project-id) ERR-DIVIDEND-NOT-AVAILABLE)
    (asserts! (is-none existing-claim) ERR-ALREADY-CLAIMED)
    (asserts! (> (get token-amount user-tokens) u0) ERR-INSUFFICIENT-BALANCE)
    
    ;; Calculate dividend amount
    (let (
      (user-dividend (/ (* (get distribution-rate dividend-info) (get token-amount user-tokens)) u1))
    )
      (asserts! (> user-dividend u0) ERR-DIVIDEND-NOT-AVAILABLE)
      
      ;; Transfer dividend to user
      (try! (as-contract (stx-transfer? user-dividend tx-sender tx-sender)))
      
      ;; Record claim
      (map-set user-dividend-claims claim-key {
        token-amount: (get token-amount user-tokens),
        dividend-amount: user-dividend,
        claim-date: stacks-block-height,
        claimed: true
      })
      
      ;; Update user project tokens
      (map-set user-project-tokens { user: tx-sender, project-id: project-id } (merge user-tokens {
        total-dividends-earned: (+ (get total-dividends-earned user-tokens) user-dividend)
      }))
      
      ;; Update user portfolio
      (unwrap-panic (update-user-portfolio-dividends tx-sender user-dividend))
      
      (ok user-dividend)
    )
  )
)

;; Public function: Update project energy estimates
(define-public (update-project-estimates (project-id uint) (energy-estimate uint))
  (let (
    (project-info (unwrap! (map-get? project-tokens project-id) ERR-PROJECT-NOT-FOUND))
  )
    ;; Only contract owner can update estimates
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (> energy-estimate u0) ERR-INVALID-AMOUNT)
    
    ;; Update project estimates
    (map-set project-tokens project-id (merge project-info {
      energy-estimate: energy-estimate,
      operational-date: (some stacks-block-height)
    }))
    
    (ok true)
  )
)

;; Read-only function: Get token details
(define-read-only (get-token (token-id uint))
  (map-get? energy-tokens token-id)
)

;; Read-only function: Get project token info
(define-read-only (get-project-tokens (project-id uint))
  (map-get? project-tokens project-id)
)

;; Read-only function: Get user project tokens
(define-read-only (get-user-project-tokens (user principal) (project-id uint))
  (map-get? user-project-tokens { user: user, project-id: project-id })
)

;; Read-only function: Get dividend distribution
(define-read-only (get-dividend-distribution (dividend-id uint))
  (map-get? dividend-distributions dividend-id)
)

;; Read-only function: Get user dividend claim
(define-read-only (get-user-dividend-claim (user principal) (dividend-id uint))
  (map-get? user-dividend-claims { user: user, dividend-id: dividend-id })
)

;; Read-only function: Get user portfolio
(define-read-only (get-user-portfolio (user principal))
  (map-get? user-portfolios user)
)

;; Read-only function: Calculate portfolio yield
(define-read-only (calculate-portfolio-yield (user principal))
  (match (map-get? user-portfolios user)
    portfolio (let (
      (total-investment (get total-investment portfolio))
      (total-dividends (get total-dividends portfolio))
      (time-held (- stacks-block-height (get last-activity portfolio)))
      (annual-blocks u52560) ;; Approximate blocks per year
      (annual-yield (if (> total-investment u0)
                      (/ (* (/ (* total-dividends u10000) total-investment) annual-blocks) time-held)
                      u0))
    )
      (ok {
        total-investment: total-investment,
        total-dividends: total-dividends,
        annual-yield-percent: annual-yield,
        time-held-blocks: time-held
      })
    )
    ERR-PORTFOLIO-NOT-FOUND
  )
)

;; Read-only function: Get platform token statistics
(define-read-only (get-token-stats)
  {
    total-tokens-issued: (var-get total-tokens-issued),
    total-dividends-distributed: (var-get total-dividends-distributed),
    total-energy-produced: (var-get total-energy-produced),
    average-yield-rate: (var-get average-yield-rate),
    next-token-id: (var-get next-token-id),
    next-dividend-id: (var-get next-dividend-id)
  }
)

;; Private function: Update user portfolio
(define-private (update-user-portfolio (user principal) (token-amount uint) (investment-amount uint))
  (let (
    (current-portfolio (default-to {
      total-tokens: u0,
      projects-invested: u0,
      total-investment: u0,
      total-dividends: u0,
      portfolio-yield: u0,
      last-activity: stacks-block-height
    } (map-get? user-portfolios user)))
  )
    (map-set user-portfolios user {
      total-tokens: (+ (get total-tokens current-portfolio) token-amount),
      projects-invested: (+ (get projects-invested current-portfolio) u1),
      total-investment: (+ (get total-investment current-portfolio) investment-amount),
      total-dividends: (get total-dividends current-portfolio),
      portfolio-yield: (get portfolio-yield current-portfolio),
      last-activity: stacks-block-height
    })
    
    (ok true)
  )
)

;; Private function: Update user portfolio dividends
(define-private (update-user-portfolio-dividends (user principal) (dividend-amount uint))
  (let (
    (current-portfolio (unwrap! (map-get? user-portfolios user) ERR-PORTFOLIO-NOT-FOUND))
  )
    (map-set user-portfolios user (merge current-portfolio {
      total-dividends: (+ (get total-dividends current-portfolio) dividend-amount),
      last-activity: stacks-block-height
    }))
    
    (ok true)
  )
)

;; Private function: Update user project token balance
(define-private (update-user-project-token-balance (project-id uint) (user principal) (amount-change uint))
  (let (
    (user-key { user: user, project-id: project-id })
    (current-tokens (default-to {
      token-amount: u0,
      energy-share: u0,
      unclaimed-dividends: u0,
      total-dividends-earned: u0
    } (map-get? user-project-tokens user-key)))
  )
    (map-set user-project-tokens user-key (merge current-tokens {
      token-amount: (+ (get token-amount current-tokens) amount-change)
    }))
    
    (ok true)
  )
)
