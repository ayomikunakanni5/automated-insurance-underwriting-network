;; title: Underwriting AI
;; version: 1.0.0
;; summary: Assess insurance risks using AI and alternative data sources
;; description: This contract provides real-time policy pricing and underwriting decisions,
;;             automates policy issuance and renewals, manages risk exposure, and reduces costs

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-policy-not-found (err u101))
(define-constant err-invalid-risk-score (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-policy-expired (err u105))
(define-constant err-claim-not-found (err u106))
(define-constant err-insufficient-funds (err u107))
(define-constant err-policy-active (err u108))
(define-constant min-risk-score u0)
(define-constant max-risk-score u1000)
(define-constant base-premium-rate u1000000) ;; 1 STX base rate
(define-constant policy-duration-blocks u52560) ;; 1 year in blocks

;; data vars
(define-data-var total-policies uint u0)
(define-data-var total-claims uint u0)
(define-data-var total-premiums-collected uint u0)
(define-data-var total-claims-paid uint u0)
(define-data-var platform-reserve uint u0)
(define-data-var ai-model-version uint u1)

;; data maps
(define-map insurance-policies
  { policy-id: uint }
  {
    policyholder: principal,
    policy-type: (string-ascii 50), ;; "auto", "home", "health", "commercial"
    coverage-amount: uint,
    premium-amount: uint,
    risk-score: uint, ;; 0-1000 scale
    start-date: uint,
    end-date: uint,
    status: (string-ascii 20), ;; "active", "expired", "cancelled", "claimed"
    ai-confidence: uint, ;; 0-100 percentage
    created-at: uint
  }
)

(define-map risk-profiles
  { profile-id: principal }
  {
    age: uint,
    credit-score: uint,
    claim-history: uint, ;; number of previous claims
    risk-factors: (list 10 (string-ascii 50)),
    telematics-score: uint, ;; driving behavior for auto
    property-value: uint, ;; for home insurance
    health-metrics: uint, ;; for health insurance
    business-revenue: uint, ;; for commercial insurance
    last-updated: uint
  }
)

(define-map ai-assessments
  { policy-id: uint }
  {
    risk-category: (string-ascii 20), ;; "low", "medium", "high", "very-high"
    predicted-claim-probability: uint, ;; 0-100 percentage
    premium-adjustment: uint, ;; multiplier in basis points
    confidence-level: uint, ;; 0-100 percentage
    assessment-factors: (list 15 (string-ascii 50)),
    model-version: uint,
    assessment-date: uint
  }
)

(define-map policy-claims
  { claim-id: uint }
  {
    policy-id: uint,
    claimant: principal,
    claim-amount: uint,
    claim-type: (string-ascii 50),
    claim-date: uint,
    status: (string-ascii 20), ;; "pending", "approved", "denied", "paid"
    investigation-score: uint, ;; fraud detection score
    settlement-amount: uint,
    processed-date: (optional uint)
  }
)

(define-map underwriting-rules
  { rule-id: uint }
  {
    policy-type: (string-ascii 50),
    risk-factor: (string-ascii 50),
    weight: uint, ;; importance weight
    threshold: uint, ;; acceptance threshold
    adjustment: uint, ;; premium adjustment in basis points
    active: bool
  }
)

(define-map market-data
  { data-type: (string-ascii 50) }
  {
    value: uint,
    last-updated: uint,
    data-source: (string-ascii 50)
  }
)

(define-map policy-analytics
  { policy-type: (string-ascii 50) }
  {
    total-policies: uint,
    active-policies: uint,
    total-claims: uint,
    claims-ratio: uint, ;; claims/policies percentage
    average-premium: uint,
    loss-ratio: uint, ;; claims-paid/premiums-collected percentage
    profit-margin: uint
  }
)

;; public functions

;; Create risk profile for a user
(define-public (create-risk-profile
  (age uint)
  (credit-score uint)
  (claim-history uint)
  (risk-factors (list 10 (string-ascii 50)))
  (telematics-score uint)
  (property-value uint)
  (health-metrics uint)
  (business-revenue uint)
)
  (begin
    (map-set risk-profiles
      { profile-id: tx-sender }
      {
        age: age,
        credit-score: credit-score,
        claim-history: claim-history,
        risk-factors: risk-factors,
        telematics-score: telematics-score,
        property-value: property-value,
        health-metrics: health-metrics,
        business-revenue: business-revenue,
        last-updated: block-height
      }
    )
    (ok true)
  )
)

;; AI-powered risk assessment and policy creation
(define-public (assess-and-create-policy
  (policy-type (string-ascii 50))
  (coverage-amount uint)
  (assessment-factors (list 15 (string-ascii 50)))
)
  (let
    (
      (policy-id (+ (var-get total-policies) u1))
      (risk-profile (unwrap! (map-get? risk-profiles { profile-id: tx-sender }) (err u404)))
      (risk-score (calculate-risk-score policy-type risk-profile))
      (premium (calculate-premium coverage-amount risk-score))
      (ai-confidence (calculate-ai-confidence risk-score assessment-factors))
    )
    (asserts! (>= risk-score min-risk-score) err-invalid-risk-score)
    (asserts! (<= risk-score max-risk-score) err-invalid-risk-score)
    (asserts! (> coverage-amount u0) err-invalid-amount)
    
    ;; Create policy
    (map-set insurance-policies
      { policy-id: policy-id }
      {
        policyholder: tx-sender,
        policy-type: policy-type,
        coverage-amount: coverage-amount,
        premium-amount: premium,
        risk-score: risk-score,
        start-date: block-height,
        end-date: (+ block-height policy-duration-blocks),
        status: "active",
        ai-confidence: ai-confidence,
        created-at: block-height
      }
    )
    
    ;; Store AI assessment
    (map-set ai-assessments
      { policy-id: policy-id }
      {
        risk-category: (get-risk-category risk-score),
        predicted-claim-probability: (/ (* risk-score u100) max-risk-score),
        premium-adjustment: (calculate-premium-adjustment risk-score),
        confidence-level: ai-confidence,
        assessment-factors: assessment-factors,
        model-version: (var-get ai-model-version),
        assessment-date: block-height
      }
    )
    
    ;; Collect premium payment
    (try! (stx-transfer? premium tx-sender (as-contract tx-sender)))
    
    ;; Update counters
    (var-set total-policies policy-id)
    (var-set total-premiums-collected (+ (var-get total-premiums-collected) premium))
    (var-set platform-reserve (+ (var-get platform-reserve) premium))
    
    ;; Complete policy creation
    (ok policy-id)
  )
)

;; Submit insurance claim
(define-public (submit-claim
  (policy-id uint)
  (claim-amount uint)
  (claim-type (string-ascii 50))
)
  (let
    (
      (policy (unwrap! (map-get? insurance-policies { policy-id: policy-id }) err-policy-not-found))
      (claim-id (+ (var-get total-claims) u1))
      (investigation-score (assess-fraud-risk policy-id claim-amount))
    )
    (asserts! (is-eq (get policyholder policy) tx-sender) err-unauthorized)
    (asserts! (is-eq (get status policy) "active") err-policy-expired)
    (asserts! (<= claim-amount (get coverage-amount policy)) err-invalid-amount)
    (asserts! (< block-height (get end-date policy)) err-policy-expired)
    
    (map-set policy-claims
      { claim-id: claim-id }
      {
        policy-id: policy-id,
        claimant: tx-sender,
        claim-amount: claim-amount,
        claim-type: claim-type,
        claim-date: block-height,
        status: "pending",
        investigation-score: investigation-score,
        settlement-amount: u0,
        processed-date: none
      }
    )
    
    (var-set total-claims claim-id)
    (ok claim-id)
  )
)

;; Process claim (automated or manual)
(define-public (process-claim
  (claim-id uint)
  (decision (string-ascii 20))
  (settlement-amount uint)
)
  (let
    (
      (claim (unwrap! (map-get? policy-claims { claim-id: claim-id }) err-claim-not-found))
      (policy (unwrap! (map-get? insurance-policies { policy-id: (get policy-id claim) }) err-policy-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status claim) "pending") err-claim-not-found)
    (asserts! (<= settlement-amount (get claim-amount claim)) err-invalid-amount)
    
    (if (is-eq decision "approved")
      (begin
        ;; Pay claim
        (try! (as-contract (stx-transfer? settlement-amount tx-sender (get claimant claim))))
        
        ;; Update claim status
        (map-set policy-claims
          { claim-id: claim-id }
          (merge claim {
            status: "paid",
            settlement-amount: settlement-amount,
            processed-date: (some block-height)
          })
        )
        
        ;; Update platform metrics
        (var-set total-claims-paid (+ (var-get total-claims-paid) settlement-amount))
        (var-set platform-reserve (- (var-get platform-reserve) settlement-amount))
        
        ;; Update policy status
        (map-set insurance-policies
          { policy-id: (get policy-id claim) }
          (merge policy { status: "claimed" })
        )
      )
      ;; Deny claim
      (map-set policy-claims
        { claim-id: claim-id }
        (merge claim {
          status: "denied",
          processed-date: (some block-height)
        })
      )
    )
    
    (ok true)
  )
)

;; Renew policy automatically
(define-public (renew-policy (policy-id uint))
  (let
    (
      (policy (unwrap! (map-get? insurance-policies { policy-id: policy-id }) err-policy-not-found))
      (risk-profile (unwrap! (map-get? risk-profiles { profile-id: (get policyholder policy) }) (err u404)))
      (new-risk-score (calculate-risk-score (get policy-type policy) risk-profile))
      (new-premium (calculate-premium (get coverage-amount policy) new-risk-score))
    )
    (asserts! (is-eq tx-sender (get policyholder policy)) err-unauthorized)
    (asserts! (>= block-height (get end-date policy)) err-policy-active)
    
    ;; Collect renewal premium
    (try! (stx-transfer? new-premium tx-sender (as-contract tx-sender)))
    
    ;; Update policy
    (map-set insurance-policies
      { policy-id: policy-id }
      (merge policy {
        premium-amount: new-premium,
        risk-score: new-risk-score,
        start-date: block-height,
        end-date: (+ block-height policy-duration-blocks),
        status: "active"
      })
    )
    
    ;; Update metrics
    (var-set total-premiums-collected (+ (var-get total-premiums-collected) new-premium))
    (var-set platform-reserve (+ (var-get platform-reserve) new-premium))
    
    (ok true)
  )
)

;; Cancel policy
(define-public (cancel-policy (policy-id uint))
  (let
    (
      (policy (unwrap! (map-get? insurance-policies { policy-id: policy-id }) err-policy-not-found))
    )
    (asserts! (is-eq tx-sender (get policyholder policy)) err-unauthorized)
    (asserts! (is-eq (get status policy) "active") err-policy-expired)
    
    (map-set insurance-policies
      { policy-id: policy-id }
      (merge policy { status: "cancelled" })
    )
    
    (ok true)
  )
)

;; Update AI model version
(define-public (update-ai-model (new-version uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set ai-model-version new-version)
    (ok true)
  )
)

;; read only functions

(define-read-only (get-policy-details (policy-id uint))
  (map-get? insurance-policies { policy-id: policy-id })
)

(define-read-only (get-risk-profile (user principal))
  (map-get? risk-profiles { profile-id: user })
)

(define-read-only (get-ai-assessment (policy-id uint))
  (map-get? ai-assessments { policy-id: policy-id })
)

(define-read-only (get-claim-details (claim-id uint))
  (map-get? policy-claims { claim-id: claim-id })
)

(define-read-only (get-platform-stats)
  {
    total-policies: (var-get total-policies),
    total-claims: (var-get total-claims),
    total-premiums-collected: (var-get total-premiums-collected),
    total-claims-paid: (var-get total-claims-paid),
    platform-reserve: (var-get platform-reserve),
    ai-model-version: (var-get ai-model-version)
  }
)

(define-read-only (get-policy-analytics (policy-type (string-ascii 50)))
  (map-get? policy-analytics { policy-type: policy-type })
)

;; Calculate premium quote
(define-read-only (calculate-quote
  (user principal)
  (policy-type (string-ascii 50))
  (coverage-amount uint)
)
  (let
    (
      (risk-profile (unwrap! (map-get? risk-profiles { profile-id: user }) (err u404)))
      (risk-score (calculate-risk-score policy-type risk-profile))
    )
    (ok (calculate-premium coverage-amount risk-score))
  )
)

;; private functions

(define-private (calculate-risk-score (policy-type (string-ascii 50)) (profile (tuple (age uint) (credit-score uint) (claim-history uint) (risk-factors (list 10 (string-ascii 50))) (telematics-score uint) (property-value uint) (health-metrics uint) (business-revenue uint) (last-updated uint))))
  (let
    (
      (age-factor (if (<= (get age profile) u25) u200 (if (<= (get age profile) u65) u100 u150)))
      (credit-factor (if (>= (get credit-score profile) u750) u50 (if (>= (get credit-score profile) u650) u100 u200)))
      (claim-factor (* (get claim-history profile) u50))
      (telematics-factor (if (>= (get telematics-score profile) u800) u50 u150))
    )
    (min max-risk-score (+ age-factor credit-factor claim-factor telematics-factor))
  )
)

(define-private (calculate-premium (coverage-amount uint) (risk-score uint))
  (let
    (
      (risk-multiplier (/ (* risk-score u10000) max-risk-score))
      (base-premium (/ (* coverage-amount base-premium-rate) u1000000))
    )
    (/ (* base-premium risk-multiplier) u10000)
  )
)

(define-private (calculate-ai-confidence (risk-score uint) (factors (list 15 (string-ascii 50))))
  (let
    (
      (factor-count (len factors))
      (data-quality (if (>= factor-count u10) u95 (if (>= factor-count u5) u80 u60)))
    )
    data-quality
  )
)

(define-private (get-risk-category (risk-score uint))
  (if (<= risk-score u250)
    "low"
    (if (<= risk-score u500)
      "medium"
      (if (<= risk-score u750)
        "high"
        "very-high"
      )
    )
  )
)

(define-private (calculate-premium-adjustment (risk-score uint))
  (if (<= risk-score u250)
    u8000  ;; 20% discount
    (if (<= risk-score u500)
      u10000 ;; no adjustment
      (if (<= risk-score u750)
        u12000 ;; 20% increase
        u15000 ;; 50% increase
      )
    )
  )
)

(define-private (assess-fraud-risk (policy-id uint) (claim-amount uint))
  ;; Simple fraud detection - in production would use ML
  (let
    (
      (policy (unwrap! (map-get? insurance-policies { policy-id: policy-id }) u0))
      (claim-ratio (/ (* claim-amount u100) (get coverage-amount policy)))
    )
    (if (> claim-ratio u80) u90 u10) ;; High score if claiming >80% of coverage
  )
)

(define-private (update-policy-analytics (policy-type (string-ascii 50)) (premium uint))
  (let
    (
      (current-analytics (default-to
        { total-policies: u0, active-policies: u0, total-claims: u0,
          claims-ratio: u0, average-premium: u0, loss-ratio: u0, profit-margin: u0 }
        (map-get? policy-analytics { policy-type: policy-type })
      ))
    )
    (map-set policy-analytics
      { policy-type: policy-type }
      (merge current-analytics {
        total-policies: (+ (get total-policies current-analytics) u1),
        active-policies: (+ (get active-policies current-analytics) u1),
        average-premium: (/ (+ (* (get average-premium current-analytics) (get total-policies current-analytics)) premium)
                           (+ (get total-policies current-analytics) u1))
      })
    )
    (ok true)
  )
)

(define-private (min (a uint) (b uint))
  (if (<= a b) a b)
)

(define-private (max (a uint) (b uint))
  (if (>= a b) a b)
)
