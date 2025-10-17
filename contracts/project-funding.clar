;; title: GreenFund - Project Funding Contract
;; version: 1.0.0
;; summary: Crowdfunding platform for renewable energy projects
;; description: Manages project creation, investment campaigns, milestone tracking, and fund releases

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PROJECT-NOT-FOUND (err u101))
(define-constant ERR-INVALID-PROJECT-TYPE (err u102))
(define-constant ERR-INSUFFICIENT-FUNDING (err u103))
(define-constant ERR-CAMPAIGN-ENDED (err u104))
(define-constant ERR-CAMPAIGN-NOT-ENDED (err u105))
(define-constant ERR-FUNDING-GOAL-NOT-MET (err u106))
(define-constant ERR-ALREADY-REFUNDED (err u107))
(define-constant ERR-MILESTONE-NOT-FOUND (err u108))
(define-constant ERR-MILESTONE-COMPLETED (err u109))
(define-constant ERR-INVALID-AMOUNT (err u110))
(define-constant ERR-PROJECT-CANCELLED (err u111))
(define-constant ERR-INVESTMENT-NOT-FOUND (err u112))

;; Status constants
(define-constant STATUS-DRAFT "draft")
(define-constant STATUS-ACTIVE "active")
(define-constant STATUS-FUNDED "funded")
(define-constant STATUS-DEVELOPMENT "development")
(define-constant STATUS-OPERATIONAL "operational")
(define-constant STATUS-CANCELLED "cancelled")
(define-constant STATUS-FAILED "failed")

;; Project type constants
(define-constant TYPE-SOLAR "solar")
(define-constant TYPE-WIND "wind")
(define-constant TYPE-HYDRO "hydro")
(define-constant TYPE-BIOMASS "biomass")
(define-constant TYPE-GEOTHERMAL "geothermal")

;; Configuration constants
(define-constant MIN-INVESTMENT u1000000) ;; 1 STX minimum
(define-constant MAX-INVESTMENT u1000000000) ;; 10,000 STX maximum
(define-constant PLATFORM-FEE-PERCENT u2) ;; 2% platform fee
(define-constant MIN-FUNDING-TARGET u10000000) ;; 100 STX minimum target
(define-constant MAX-CAMPAIGN-DURATION u8760) ;; Maximum 1 year in hours
(define-constant TOKENS-PER-STX u100) ;; 1 STX = 100 energy tokens

;; Data variables
(define-data-var next-project-id uint u1)
(define-data-var next-investment-id uint u1)
(define-data-var next-milestone-id uint u1)
(define-data-var contract-owner principal tx-sender)
(define-data-var total-projects uint u0)
(define-data-var total-funded-amount uint u0)
(define-data-var total-investors uint u0)
(define-data-var platform-fee-collected uint u0)

;; Project data structure
(define-map projects uint {
  developer: principal,
  project-type: (string-ascii 50),
  title: (string-ascii 100),
  description: (string-ascii 500),
  location: (string-ascii 100),
  capacity-mw: uint, ;; Capacity in MW * 1000 for precision
  funding-target: uint,
  funding-deadline: uint, ;; Block height deadline
  current-funding: uint,
  investor-count: uint,
  status: (string-ascii 20),
  creation-time: uint,
  funded-time: (optional uint),
  milestones-completed: uint,
  total-milestones: uint,
  energy-production-estimate: uint, ;; Annual MWh * 1000
  carbon-offset-estimate: uint ;; Annual tons CO2 * 1000
})

;; Investment tracking
(define-map investments uint {
  project-id: uint,
  investor: principal,
  amount: uint,
  tokens-issued: uint,
  investment-time: uint,
  refunded: bool
})

;; Project investments by investor
(define-map project-investors { project-id: uint, investor: principal } uint) ;; investment amount

;; Milestone data structure  
(define-map project-milestones uint {
  project-id: uint,
  milestone-number: uint,
  title: (string-ascii 100),
  description: (string-ascii 200),
  funding-amount: uint,
  deadline: uint,
  completed: bool,
  completion-time: (optional uint),
  evidence: (optional (string-ascii 200))
})

;; User statistics
(define-map user-stats principal {
  total-invested: uint,
  projects-invested: uint,
  tokens-owned: uint,
  dividends-earned: uint,
  projects-developed: uint
})

;; Project fund escrow
(define-map project-escrow uint uint)

;; Public function: Create renewable energy project
(define-public (create-project (project-type (string-ascii 50)) (title (string-ascii 100)) (description (string-ascii 500)) 
                              (location (string-ascii 100)) (capacity-mw uint) (funding-target uint) 
                              (campaign-duration uint) (energy-estimate uint) (carbon-offset uint))
  (let (
    (project-id (var-get next-project-id))
    (current-time stacks-block-height)
    (deadline (+ current-time campaign-duration))
  )
    ;; Validate inputs
    (asserts! (>= funding-target MIN-FUNDING-TARGET) ERR-INSUFFICIENT-FUNDING)
    (asserts! (<= campaign-duration MAX-CAMPAIGN-DURATION) ERR-CAMPAIGN-ENDED)
    (asserts! (> capacity-mw u0) ERR-INVALID-AMOUNT)
    (asserts! (or (is-eq project-type TYPE-SOLAR) 
                  (is-eq project-type TYPE-WIND)
                  (is-eq project-type TYPE-HYDRO)
                  (is-eq project-type TYPE-BIOMASS)
                  (is-eq project-type TYPE-GEOTHERMAL)) ERR-INVALID-PROJECT-TYPE)
    
    ;; Create project record
    (map-set projects project-id {
      developer: tx-sender,
      project-type: project-type,
      title: title,
      description: description,
      location: location,
      capacity-mw: capacity-mw,
      funding-target: funding-target,
      funding-deadline: deadline,
      current-funding: u0,
      investor-count: u0,
      status: STATUS-ACTIVE,
      creation-time: current-time,
      funded-time: none,
      milestones-completed: u0,
      total-milestones: u0,
      energy-production-estimate: energy-estimate,
      carbon-offset-estimate: carbon-offset
    })
    
    ;; Initialize escrow
    (map-set project-escrow project-id u0)
    
    ;; Update user stats
    (update-user-developer-stats tx-sender)
    
    ;; Update global counters
    (var-set next-project-id (+ project-id u1))
    (var-set total-projects (+ (var-get total-projects) u1))
    
    (ok project-id)
  )
)

;; Public function: Invest in renewable energy project
(define-public (invest-in-project (project-id uint) (amount uint))
  (let (
    (project (unwrap! (map-get? projects project-id) ERR-PROJECT-NOT-FOUND))
    (investment-id (var-get next-investment-id))
    (current-time stacks-block-height)
    (tokens-issued (* amount TOKENS-PER-STX))
    (investment-key { project-id: project-id, investor: tx-sender })
    (existing-investment (default-to u0 (map-get? project-investors investment-key)))
    (total-user-investment (+ existing-investment amount))
  )
    ;; Validate investment
    (asserts! (>= amount MIN-INVESTMENT) ERR-INVALID-AMOUNT)
    (asserts! (<= total-user-investment MAX-INVESTMENT) ERR-INVALID-AMOUNT)
    (asserts! (is-eq (get status project) STATUS-ACTIVE) ERR-CAMPAIGN-ENDED)
    (asserts! (< current-time (get funding-deadline project)) ERR-CAMPAIGN-ENDED)
    (asserts! (< (get current-funding project) (get funding-target project)) ERR-FUNDING-GOAL-NOT-MET)
    
    ;; Transfer STX to contract escrow
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Record investment
    (map-set investments investment-id {
      project-id: project-id,
      investor: tx-sender,
      amount: amount,
      tokens-issued: tokens-issued,
      investment-time: current-time,
      refunded: false
    })
    
    ;; Update project funding
    (let (
      (new-funding (+ (get current-funding project) amount))
      (new-investor-count (if (is-eq existing-investment u0) 
                             (+ (get investor-count project) u1)
                             (get investor-count project)))
    )
      (map-set projects project-id (merge project {
        current-funding: new-funding,
        investor-count: new-investor-count
      }))
      
      ;; Update escrow
      (map-set project-escrow project-id (+ (default-to u0 (map-get? project-escrow project-id)) amount))
    )
    
    ;; Update investor tracking
    (map-set project-investors investment-key total-user-investment)
    
    ;; Update user stats
    (update-user-investor-stats tx-sender amount tokens-issued)
    
    ;; Check if funding goal reached
    (let (
      (updated-project (unwrap-panic (map-get? projects project-id)))
    )
      (if (>= (get current-funding updated-project) (get funding-target updated-project))
        (begin
          (map-set projects project-id (merge updated-project {
            status: STATUS-FUNDED,
            funded-time: (some current-time)
          }))
          (var-set total-funded-amount (+ (var-get total-funded-amount) (get funding-target updated-project)))
        )
        true
      )
    )
    
    ;; Update global counters
    (var-set next-investment-id (+ investment-id u1))
    (if (is-eq existing-investment u0)
      (var-set total-investors (+ (var-get total-investors) u1))
      true
    )
    
    (ok investment-id)
  )
)

;; Public function: Add project milestone
(define-public (add-milestone (project-id uint) (title (string-ascii 100)) (description (string-ascii 200)) 
                             (funding-amount uint) (deadline-blocks uint))
  (let (
    (project (unwrap! (map-get? projects project-id) ERR-PROJECT-NOT-FOUND))
    (milestone-id (var-get next-milestone-id))
    (deadline (+ stacks-block-height deadline-blocks))
  )
    ;; Only project developer can add milestones
    (asserts! (is-eq tx-sender (get developer project)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status project) STATUS-FUNDED) ERR-FUNDING-GOAL-NOT-MET)
    
    ;; Create milestone
    (map-set project-milestones milestone-id {
      project-id: project-id,
      milestone-number: (+ (get total-milestones project) u1),
      title: title,
      description: description,
      funding-amount: funding-amount,
      deadline: deadline,
      completed: false,
      completion-time: none,
      evidence: none
    })
    
    ;; Update project milestone count
    (map-set projects project-id (merge project {
      total-milestones: (+ (get total-milestones project) u1)
    }))
    
    (var-set next-milestone-id (+ milestone-id u1))
    
    (ok milestone-id)
  )
)

;; Public function: Complete project milestone
(define-public (complete-milestone (milestone-id uint) (evidence (string-ascii 200)))
  (let (
    (milestone (unwrap! (map-get? project-milestones milestone-id) ERR-MILESTONE-NOT-FOUND))
    (project (unwrap! (map-get? projects (get project-id milestone)) ERR-PROJECT-NOT-FOUND))
  )
    ;; Only project developer can complete milestones
    (asserts! (is-eq tx-sender (get developer project)) ERR-NOT-AUTHORIZED)
    (asserts! (not (get completed milestone)) ERR-MILESTONE-COMPLETED)
    
    ;; Mark milestone as completed
    (map-set project-milestones milestone-id (merge milestone {
      completed: true,
      completion-time: (some stacks-block-height),
      evidence: (some evidence)
    }))
    
    ;; Update project milestones completed count
    (let (
      (new-completed (+ (get milestones-completed project) u1))
    )
      (map-set projects (get project-id milestone) (merge project {
        milestones-completed: new-completed,
        status: (if (is-eq new-completed (get total-milestones project)) 
                   STATUS-OPERATIONAL 
                   (get status project))
      }))
    )
    
    ;; Release milestone funding
    (try! (release-milestone-funds milestone-id))
    
    (ok true)
  )
)

;; Public function: Request refund for failed campaign
(define-public (request-refund (project-id uint))
  (let (
    (project (unwrap! (map-get? projects project-id) ERR-PROJECT-NOT-FOUND))
    (investment-amount (unwrap! (map-get? project-investors { project-id: project-id, investor: tx-sender }) ERR-INVESTMENT-NOT-FOUND))
  )
    ;; Check if campaign failed or was cancelled
    (asserts! (or (and (> stacks-block-height (get funding-deadline project))
                       (< (get current-funding project) (get funding-target project)))
                  (is-eq (get status project) STATUS-CANCELLED)) ERR-CAMPAIGN-NOT-ENDED)
    (asserts! (> investment-amount u0) ERR-INVESTMENT-NOT-FOUND)
    
    ;; Process refund
    (try! (as-contract (stx-transfer? investment-amount tx-sender tx-sender)))
    
    ;; Update project status if not already set
    (if (not (is-eq (get status project) STATUS-CANCELLED))
      (map-set projects project-id (merge project { status: STATUS-FAILED }))
      true
    )
    
    ;; Clear user investment
    (map-delete project-investors { project-id: project-id, investor: tx-sender })
    
    (ok investment-amount)
  )
)

;; Read-only function: Get project details
(define-read-only (get-project (project-id uint))
  (map-get? projects project-id)
)

;; Read-only function: Get investment details
(define-read-only (get-investment (investment-id uint))
  (map-get? investments investment-id)
)

;; Read-only function: Get milestone details
(define-read-only (get-milestone (milestone-id uint))
  (map-get? project-milestones milestone-id)
)

;; Read-only function: Get user investment in project
(define-read-only (get-user-project-investment (project-id uint) (user principal))
  (map-get? project-investors { project-id: project-id, investor: user })
)

;; Read-only function: Get user statistics
(define-read-only (get-user-stats (user principal))
  (default-to {
    total-invested: u0,
    projects-invested: u0,
    tokens-owned: u0,
    dividends-earned: u0,
    projects-developed: u0
  } (map-get? user-stats user))
)

;; Read-only function: Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-projects: (var-get total-projects),
    total-funded-amount: (var-get total-funded-amount),
    total-investors: (var-get total-investors),
    platform-fee-collected: (var-get platform-fee-collected),
    next-project-id: (var-get next-project-id)
  }
)

;; Read-only function: Calculate project funding progress
(define-read-only (get-funding-progress (project-id uint))
  (match (map-get? projects project-id)
    project (let (
      (progress-percent (/ (* (get current-funding project) u10000) (get funding-target project)))
    )
      (ok {
        current-funding: (get current-funding project),
        target-funding: (get funding-target project),
        progress-percent: progress-percent,
        investor-count: (get investor-count project),
        blocks-remaining: (if (> (get funding-deadline project) stacks-block-height)
                             (- (get funding-deadline project) stacks-block-height)
                             u0)
      })
    )
    ERR-PROJECT-NOT-FOUND
  )
)

;; Private function: Release milestone funds to developer
(define-private (release-milestone-funds (milestone-id uint))
  (let (
    (milestone (unwrap! (map-get? project-milestones milestone-id) ERR-MILESTONE-NOT-FOUND))
    (project (unwrap! (map-get? projects (get project-id milestone)) ERR-PROJECT-NOT-FOUND))
    (funding-amount (get funding-amount milestone))
    (platform-fee (/ (* funding-amount PLATFORM-FEE-PERCENT) u100))
    (developer-amount (- funding-amount platform-fee))
  )
    ;; Transfer funds to developer
    (try! (as-contract (stx-transfer? developer-amount tx-sender (get developer project))))
    
    ;; Transfer platform fee to contract owner
    (try! (as-contract (stx-transfer? platform-fee tx-sender (var-get contract-owner))))
    
    ;; Update platform fee collected
    (var-set platform-fee-collected (+ (var-get platform-fee-collected) platform-fee))
    
    (ok true)
  )
)

;; Private function: Update user investor statistics
(define-private (update-user-investor-stats (user principal) (amount uint) (tokens uint))
  (let (
    (current-stats (get-user-stats user))
  )
    (map-set user-stats user {
      total-invested: (+ (get total-invested current-stats) amount),
      projects-invested: (+ (get projects-invested current-stats) u1),
      tokens-owned: (+ (get tokens-owned current-stats) tokens),
      dividends-earned: (get dividends-earned current-stats),
      projects-developed: (get projects-developed current-stats)
    })
  )
)

;; Private function: Update user developer statistics
(define-private (update-user-developer-stats (user principal))
  (let (
    (current-stats (get-user-stats user))
  )
    (map-set user-stats user {
      total-invested: (get total-invested current-stats),
      projects-invested: (get projects-invested current-stats),
      tokens-owned: (get tokens-owned current-stats),
      dividends-earned: (get dividends-earned current-stats),
      projects-developed: (+ (get projects-developed current-stats) u1)
    })
  )
)
