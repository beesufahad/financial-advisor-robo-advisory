;; Automated Investment Advice and Portfolio Management Smart Contract
;; Secure digital credential issuance and storage

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u900))
(define-constant ERR_PORTFOLIO_NOT_FOUND (err u901))
(define-constant ERR_INVALID_ALLOCATION (err u902))
(define-constant ERR_INSUFFICIENT_BALANCE (err u903))

;; Data Variables
(define-data-var contract-admin principal CONTRACT_OWNER)
(define-data-var total-portfolios uint u0)
(define-data-var rebalancing-threshold uint u500) ;; 5%

;; Data Maps
(define-map user-portfolios
  principal
  {
    portfolio-id: uint,
    risk-profile: (string-ascii 20),
    target-allocation: {stocks: uint, bonds: uint, cash: uint},
    current-allocation: {stocks: uint, bonds: uint, cash: uint},
    total-value: uint,
    last-rebalanced: uint,
    auto-rebalance: bool,
    created-at: uint
  }
)

(define-map investment-advice
  {user: principal, advice-id: uint}
  {
    recommendation-type: (string-ascii 30),
    asset-class: (string-ascii 20),
    recommended-allocation: uint,
    reasoning: (string-ascii 200),
    confidence-score: uint,
    created-at: uint,
    implemented: bool
  }
)

(define-map rebalancing-history
  {user: principal, rebalance-id: uint}
  {
    old-allocation: {stocks: uint, bonds: uint, cash: uint},
    new-allocation: {stocks: uint, bonds: uint, cash: uint},
    rebalance-date: uint,
    trigger-reason: (string-ascii 50),
    performance-impact: int
  }
)

;; Public Functions

;; Create investment portfolio
(define-public (create-portfolio
  (risk-profile (string-ascii 20))
  (initial-deposit uint))
  (let (
    (user tx-sender)
    (portfolio-id (+ (var-get total-portfolios) u1))
    (target-allocation (get-target-allocation-by-risk risk-profile))
  )
    (asserts! (> initial-deposit u0) ERR_INSUFFICIENT_BALANCE)
    
    (map-set user-portfolios user {
      portfolio-id: portfolio-id,
      risk-profile: risk-profile,
      target-allocation: target-allocation,
      current-allocation: target-allocation,
      total-value: initial-deposit,
      last-rebalanced: block-height,
      auto-rebalance: true,
      created-at: block-height
    })
    
    (var-set total-portfolios portfolio-id)
    (ok portfolio-id)
  )
)

;; Generate investment advice
(define-public (generate-investment-advice
  (user principal)
  (recommendation-type (string-ascii 30))
  (asset-class (string-ascii 20))
  (recommended-allocation uint))
  (let (
    (advisor tx-sender)
    (portfolio (unwrap! (map-get? user-portfolios user) ERR_PORTFOLIO_NOT_FOUND))
    (advice-id u1)
  )
    (asserts! (is-eq advisor (var-get contract-admin)) ERR_UNAUTHORIZED)
    (asserts! (<= recommended-allocation u100) ERR_INVALID_ALLOCATION)
    
    (map-set investment-advice {user: user, advice-id: advice-id} {
      recommendation-type: recommendation-type,
      asset-class: asset-class,
      recommended-allocation: recommended-allocation,
      reasoning: "Automated analysis based on risk profile",
      confidence-score: u85,
      created-at: block-height,
      implemented: false
    })
    
    (ok advice-id)
  )
)

;; Rebalance portfolio
(define-public (rebalance-portfolio (user principal))
  (let (
    (rebalancer tx-sender)
    (portfolio (unwrap! (map-get? user-portfolios user) ERR_PORTFOLIO_NOT_FOUND))
    (current-alloc (get current-allocation portfolio))
    (target-alloc (get target-allocation portfolio))
  )
    (asserts! (or 
      (is-eq rebalancer user)
      (is-eq rebalancer (var-get contract-admin))
    ) ERR_UNAUTHORIZED)
    
    ;; Check if rebalancing is needed
    (asserts! (needs-rebalancing current-alloc target-alloc) ERR_INVALID_ALLOCATION)
    
    ;; Record rebalancing history
    (map-set rebalancing-history {user: user, rebalance-id: u1} {
      old-allocation: current-alloc,
      new-allocation: target-alloc,
      rebalance-date: block-height,
      trigger-reason: "THRESHOLD_BREACH",
      performance-impact: 0
    })
    
    ;; Update portfolio
    (map-set user-portfolios user (merge portfolio {
      current-allocation: target-alloc,
      last-rebalanced: block-height
    }))
    
    (ok true)
  )
)

;; Update portfolio value
(define-public (update-portfolio-value 
  (user principal)
  (new-value uint)
  (new-allocation {stocks: uint, bonds: uint, cash: uint}))
  (let (
    (updater tx-sender)
    (portfolio (unwrap! (map-get? user-portfolios user) ERR_PORTFOLIO_NOT_FOUND))
  )
    (asserts! (is-eq updater (var-get contract-admin)) ERR_UNAUTHORIZED)
    (asserts! (is-valid-allocation new-allocation) ERR_INVALID_ALLOCATION)
    
    (map-set user-portfolios user (merge portfolio {
      total-value: new-value,
      current-allocation: new-allocation
    }))
    
    ;; Check if auto-rebalancing is needed
    (if (and 
      (get auto-rebalance portfolio)
      (needs-rebalancing new-allocation (get target-allocation portfolio))
    )
      (rebalance-portfolio user)
      (ok true)
    )
  )
)

;; Implement investment advice
(define-public (implement-advice
  (user principal)
  (advice-id uint))
  (let (
    (implementer tx-sender)
    (advice-key {user: user, advice-id: advice-id})
    (advice (unwrap! (map-get? investment-advice advice-key) ERR_PORTFOLIO_NOT_FOUND))
  )
    (asserts! (is-eq implementer user) ERR_UNAUTHORIZED)
    
    (map-set investment-advice advice-key (merge advice {
      implemented: true
    }))
    
    (ok true)
  )
)

;; Private Functions

;; Get target allocation based on risk profile
(define-private (get-target-allocation-by-risk (risk-profile (string-ascii 20)))
  (if (is-eq risk-profile "CONSERVATIVE")
    {stocks: u30, bonds: u60, cash: u10}
    (if (is-eq risk-profile "MODERATE")
      {stocks: u50, bonds: u40, cash: u10}
      {stocks: u70, bonds: u25, cash: u5} ;; AGGRESSIVE
    )
  )
)

;; Check if allocation is valid (sums to 100)
(define-private (is-valid-allocation (allocation {stocks: uint, bonds: uint, cash: uint}))
  (is-eq 
    (+ (get stocks allocation) (+ (get bonds allocation) (get cash allocation)))
    u100
  )
)

;; Check if rebalancing is needed
(define-private (needs-rebalancing 
  (current {stocks: uint, bonds: uint, cash: uint})
  (target {stocks: uint, bonds: uint, cash: uint}))
  (let (
    (threshold (var-get rebalancing-threshold))
  )
    (or
      (> (abs-diff (get stocks current) (get stocks target)) threshold)
      (> (abs-diff (get bonds current) (get bonds target)) threshold)
      (> (abs-diff (get cash current) (get cash target)) threshold)
    )
  )
)

;; Calculate absolute difference
(define-private (abs-diff (a uint) (b uint))
  (if (> a b) (- a b) (- b a))
)

;; Read Only Functions

;; Get user portfolio
(define-read-only (get-user-portfolio (user principal))
  (map-get? user-portfolios user)
)

;; Get investment advice
(define-read-only (get-investment-advice (user principal) (advice-id uint))
  (map-get? investment-advice {user: user, advice-id: advice-id})
)

;; Get rebalancing history
(define-read-only (get-rebalancing-history (user principal) (rebalance-id uint))
  (map-get? rebalancing-history {user: user, rebalance-id: rebalance-id})
)

;; Get total portfolios
(define-read-only (get-total-portfolios)
  (var-get total-portfolios)
)

;; Get contract version
(define-read-only (get-contract-version)
  "1.0.0"
)
