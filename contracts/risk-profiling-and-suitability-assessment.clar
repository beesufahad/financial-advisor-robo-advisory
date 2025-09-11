;; Risk Profiling and Suitability Assessment Smart Contract
;; Risk profiling and suitability assessment Smart Contract

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u1000))
(define-constant ERR_USER_NOT_FOUND (err u1001))
(define-constant ERR_INVALID_SCORE (err u1002))

;; Data Variables
(define-data-var contract-admin principal CONTRACT_OWNER)
(define-data-var total-assessments uint u0)

;; Data Maps
(define-map user-risk-profiles
  principal
  {
    age: uint,
    income-level: uint,
    investment-experience: (string-ascii 20),
    risk-tolerance: (string-ascii 20),
    investment-horizon: uint,
    financial-goals: (string-ascii 100),
    risk-score: uint,
    profile-updated: uint
  }
)

(define-map suitability-assessments
  {user: principal, assessment-id: uint}
  {
    product-type: (string-ascii 50),
    risk-rating: (string-ascii 20),
    suitability-score: uint,
    recommendation: (string-ascii 20),
    assessment-date: uint,
    valid-until: uint,
    assessor: principal
  }
)

;; Public Functions

;; Create risk profile
(define-public (create-risk-profile
  (age uint)
  (income-level uint)
  (investment-experience (string-ascii 20))
  (risk-tolerance (string-ascii 20))
  (investment-horizon uint)
  (financial-goals (string-ascii 100)))
  (let (
    (user tx-sender)
    (risk-score (calculate-risk-score age income-level investment-experience risk-tolerance investment-horizon))
  )
    (map-set user-risk-profiles user {
      age: age,
      income-level: income-level,
      investment-experience: investment-experience,
      risk-tolerance: risk-tolerance,
      investment-horizon: investment-horizon,
      financial-goals: financial-goals,
      risk-score: risk-score,
      profile-updated: block-height
    })
    
    (ok risk-score)
  )
)

;; Perform suitability assessment
(define-public (perform-suitability-assessment
  (user principal)
  (product-type (string-ascii 50))
  (product-risk-rating (string-ascii 20)))
  (let (
    (assessor tx-sender)
    (user-profile (unwrap! (map-get? user-risk-profiles user) ERR_USER_NOT_FOUND))
    (assessment-id (+ (var-get total-assessments) u1))
    (suitability-score (calculate-suitability-score user-profile product-risk-rating))
    (recommendation (determine-recommendation suitability-score))
  )
    (map-set suitability-assessments {user: user, assessment-id: assessment-id} {
      product-type: product-type,
      risk-rating: product-risk-rating,
      suitability-score: suitability-score,
      recommendation: recommendation,
      assessment-date: block-height,
      valid-until: (+ block-height u4320), ;; 30 days
      assessor: assessor
    })
    
    (var-set total-assessments assessment-id)
    (ok assessment-id)
  )
)

;; Update risk tolerance
(define-public (update-risk-tolerance (new-tolerance (string-ascii 20)))
  (let (
    (user tx-sender)
    (current-profile (unwrap! (map-get? user-risk-profiles user) ERR_USER_NOT_FOUND))
  )
    (let (
      (new-risk-score (calculate-risk-score 
        (get age current-profile)
        (get income-level current-profile)
        (get investment-experience current-profile)
        new-tolerance
        (get investment-horizon current-profile)
      ))
    )
      (map-set user-risk-profiles user (merge current-profile {
        risk-tolerance: new-tolerance,
        risk-score: new-risk-score,
        profile-updated: block-height
      }))
    )
    
    (ok true)
  )
)

;; Private Functions

;; Calculate overall risk score
(define-private (calculate-risk-score
  (age uint)
  (income-level uint)  
  (investment-experience (string-ascii 20))
  (risk-tolerance (string-ascii 20))
  (investment-horizon uint))
  (let (
    (age-score (get-age-score age))
    (income-score (get-income-score income-level))
    (experience-score (get-experience-score investment-experience))
    (tolerance-score (get-tolerance-score risk-tolerance))
    (horizon-score (get-horizon-score investment-horizon))
  )
    (/ (+ age-score (+ income-score (+ experience-score (+ tolerance-score horizon-score)))) u5)
  )
)

;; Calculate suitability score
(define-private (calculate-suitability-score 
  (user-profile {age: uint, income-level: uint, investment-experience: (string-ascii 20), risk-tolerance: (string-ascii 20), investment-horizon: uint, financial-goals: (string-ascii 100), risk-score: uint, profile-updated: uint})
  (product-risk (string-ascii 20)))
  (let (
    (user-risk-score (get risk-score user-profile))
    (product-risk-score (get-product-risk-score product-risk))
    (alignment-score (calculate-alignment user-risk-score product-risk-score))
  )
    alignment-score
  )
)

;; Calculate alignment between user risk and product risk
(define-private (calculate-alignment (user-risk uint) (product-risk uint))
  (let (
    (diff (abs-diff user-risk product-risk))
  )
    (if (<= diff u10)
      u100
      (if (<= diff u20)
        u80
        (if (<= diff u30)
          u60
          u40
        )
      )
    )
  )
)

;; Get age-based risk score
(define-private (get-age-score (age uint))
  (if (< age u30) u80
    (if (< age u50) u60
      (if (< age u65) u40
        u20
      )
    )
  )
)

;; Get income-based score
(define-private (get-income-score (income uint))
  (if (> income u100000) u80
    (if (> income u50000) u60
      (if (> income u25000) u40
        u20
      )
    )
  )
)

;; Get experience-based score
(define-private (get-experience-score (experience (string-ascii 20)))
  (if (is-eq experience "EXPERT") u90
    (if (is-eq experience "INTERMEDIATE") u60
      (if (is-eq experience "BEGINNER") u30
        u10
      )
    )
  )
)

;; Get risk tolerance score
(define-private (get-tolerance-score (tolerance (string-ascii 20)))
  (if (is-eq tolerance "HIGH") u90
    (if (is-eq tolerance "MEDIUM") u60
      (if (is-eq tolerance "LOW") u30
        u10
      )
    )
  )
)

;; Get investment horizon score
(define-private (get-horizon-score (horizon uint))
  (if (> horizon u120) u80 ;; > 10 years
    (if (> horizon u60) u60  ;; > 5 years
      (if (> horizon u24) u40 ;; > 2 years
        u20
      )
    )
  )
)

;; Get product risk score
(define-private (get-product-risk-score (risk-rating (string-ascii 20)))
  (if (is-eq risk-rating "HIGH") u90
    (if (is-eq risk-rating "MEDIUM") u60
      (if (is-eq risk-rating "LOW") u30
        u10
      )
    )
  )
)

;; Determine recommendation based on suitability score
(define-private (determine-recommendation (score uint))
  (if (>= score u80) "SUITABLE"
    (if (>= score u60) "MARGINAL"
      "UNSUITABLE"
    )
  )
)

;; Calculate absolute difference
(define-private (abs-diff (a uint) (b uint))
  (if (> a b) (- a b) (- b a))
)

;; Read Only Functions

;; Get user risk profile
(define-read-only (get-user-risk-profile (user principal))
  (map-get? user-risk-profiles user)
)

;; Get suitability assessment
(define-read-only (get-suitability-assessment (user principal) (assessment-id uint))
  (map-get? suitability-assessments {user: user, assessment-id: assessment-id})
)

;; Get total assessments
(define-read-only (get-total-assessments)
  (var-get total-assessments)
)

;; Get contract version
(define-read-only (get-contract-version)
  "1.0.0"
)
