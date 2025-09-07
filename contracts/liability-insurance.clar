
;; title: liability-insurance
;; version: 1.0.0
;; summary: Small Business General Liability Insurance Platform
;; description: Commercial insurance platform with risk assessment, policy customization, claim reporting, and safety program coordination

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-amount (err u102))
(define-constant err-policy-expired (err u103))
(define-constant err-claim-exists (err u104))
(define-constant err-insufficient-coverage (err u105))
(define-constant err-invalid-risk-score (err u106))

;; Risk assessment levels
(define-constant risk-low u1)
(define-constant risk-medium u2)
(define-constant risk-high u3)

;; Policy status
(define-constant status-active u1)
(define-constant status-expired u2)
(define-constant status-cancelled u3)

;; Claim status
(define-constant claim-pending u1)
(define-constant claim-approved u2)
(define-constant claim-denied u3)
(define-constant claim-paid u4)

;; data vars
(define-data-var next-policy-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var total-premiums-collected uint u0)
(define-data-var total-claims-paid uint u0)

;; Policy data structure
(define-map policies
  { policy-id: uint }
  {
    business-owner: principal,
    business-name: (string-ascii 100),
    business-type: (string-ascii 50),
    coverage-amount: uint,
    premium-amount: uint,
    risk-score: uint,
    policy-start: uint,
    policy-end: uint,
    status: uint,
    safety-program-enrolled: bool
  }
)

;; Claims data structure
(define-map claims
  { claim-id: uint }
  {
    policy-id: uint,
    claimant: principal,
    claim-amount: uint,
    incident-description: (string-ascii 500),
    incident-date: uint,
    claim-date: uint,
    status: uint,
    approved-amount: uint
  }
)

;; Risk assessment data
(define-map risk-assessments
  { business-owner: principal }
  {
    industry-risk: uint,
    safety-record: uint,
    years-in-business: uint,
    employee-count: uint,
    calculated-risk-score: uint
  }
)

;; Safety programs
(define-map safety-programs
  { policy-id: uint }
  {
    program-type: (string-ascii 100),
    completion-date: uint,
    certification-valid: bool,
    premium-discount: uint
  }
)

;; public functions

;; Risk Assessment Function
(define-public (assess-business-risk
  (industry-risk uint)
  (safety-record uint)
  (years-in-business uint)
  (employee-count uint))
  (begin
    (asserts! (and (>= industry-risk u1) (<= industry-risk u3)) err-invalid-risk-score)
    (asserts! (and (>= safety-record u1) (<= safety-record u3)) err-invalid-risk-score)
    (let (
      (risk-score (calculate-risk-score industry-risk safety-record years-in-business employee-count))
    )
      (map-set risk-assessments
        { business-owner: tx-sender }
        {
          industry-risk: industry-risk,
          safety-record: safety-record,
          years-in-business: years-in-business,
          employee-count: employee-count,
          calculated-risk-score: risk-score
        }
      )
      (ok risk-score)
    )
  )
)

;; Create Policy Function
(define-public (create-policy
  (business-name (string-ascii 100))
  (business-type (string-ascii 50))
  (coverage-amount uint)
  (policy-duration uint)
  (safety-program-enrollment bool))
  (let (
    (policy-id (var-get next-policy-id))
    (risk-data (unwrap! (map-get? risk-assessments { business-owner: tx-sender }) err-not-found))
    (premium (calculate-premium coverage-amount (get calculated-risk-score risk-data) safety-program-enrollment))
    (current-block stacks-block-height)
    (policy-end (+ current-block policy-duration))
  )
    (asserts! (> coverage-amount u0) err-invalid-amount)
    (map-set policies
      { policy-id: policy-id }
      {
        business-owner: tx-sender,
        business-name: business-name,
        business-type: business-type,
        coverage-amount: coverage-amount,
        premium-amount: premium,
        risk-score: (get calculated-risk-score risk-data),
        policy-start: current-block,
        policy-end: policy-end,
        status: status-active,
        safety-program-enrolled: safety-program-enrollment
      }
    )
    (var-set next-policy-id (+ policy-id u1))
    (var-set total-premiums-collected (+ (var-get total-premiums-collected) premium))
    (ok policy-id)
  )
)

;; File Claim Function
(define-public (file-claim
  (policy-id uint)
  (claim-amount uint)
  (incident-description (string-ascii 500))
  (incident-date uint))
  (let (
    (policy (unwrap! (map-get? policies { policy-id: policy-id }) err-not-found))
    (claim-id (var-get next-claim-id))
    (current-block stacks-block-height)
  )
    (asserts! (is-eq (get business-owner policy) tx-sender) err-owner-only)
    (asserts! (is-eq (get status policy) status-active) err-policy-expired)
    (asserts! (< current-block (get policy-end policy)) err-policy-expired)
    (asserts! (<= claim-amount (get coverage-amount policy)) err-insufficient-coverage)
    (asserts! (> claim-amount u0) err-invalid-amount)
    (asserts! (is-none (map-get? claims { claim-id: claim-id })) err-claim-exists)
    
    (map-set claims
      { claim-id: claim-id }
      {
        policy-id: policy-id,
        claimant: tx-sender,
        claim-amount: claim-amount,
        incident-description: incident-description,
        incident-date: incident-date,
        claim-date: current-block,
        status: claim-pending,
        approved-amount: u0
      }
    )
    (var-set next-claim-id (+ claim-id u1))
    (ok claim-id)
  )
)

;; Process Claim (Admin Only)
(define-public (process-claim
  (claim-id uint)
  (approved bool)
  (approved-amount uint))
  (let (
    (claim (unwrap! (map-get? claims { claim-id: claim-id }) err-not-found))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status claim) claim-pending) err-not-found)
    
    (if approved
      (begin
        (map-set claims
          { claim-id: claim-id }
          (merge claim { status: claim-approved, approved-amount: approved-amount })
        )
        (var-set total-claims-paid (+ (var-get total-claims-paid) approved-amount))
        (ok claim-approved)
      )
      (begin
        (map-set claims
          { claim-id: claim-id }
          (merge claim { status: claim-denied })
        )
        (ok claim-denied)
      )
    )
  )
)

;; Enroll in Safety Program
(define-public (enroll-safety-program
  (policy-id uint)
  (program-type (string-ascii 100)))
  (let (
    (policy (unwrap! (map-get? policies { policy-id: policy-id }) err-not-found))
    (current-block stacks-block-height)
  )
    (asserts! (is-eq (get business-owner policy) tx-sender) err-owner-only)
    (asserts! (is-eq (get status policy) status-active) err-policy-expired)
    
    (map-set safety-programs
      { policy-id: policy-id }
      {
        program-type: program-type,
        completion-date: current-block,
        certification-valid: true,
        premium-discount: u10  ;; 10% discount
      }
    )
    (ok true)
  )
)

;; read only functions

;; Get Policy Details
(define-read-only (get-policy (policy-id uint))
  (map-get? policies { policy-id: policy-id })
)

;; Get Claim Details
(define-read-only (get-claim (claim-id uint))
  (map-get? claims { claim-id: claim-id })
)

;; Get Risk Assessment
(define-read-only (get-risk-assessment (business-owner principal))
  (map-get? risk-assessments { business-owner: business-owner })
)

;; Get Safety Program Details
(define-read-only (get-safety-program (policy-id uint))
  (map-get? safety-programs { policy-id: policy-id })
)

;; Get Platform Statistics
(define-read-only (get-platform-stats)
  {
    total-premiums-collected: (var-get total-premiums-collected),
    total-claims-paid: (var-get total-claims-paid),
    active-policies: (var-get next-policy-id),
    total-claims: (var-get next-claim-id)
  }
)

;; Check Policy Status
(define-read-only (is-policy-active (policy-id uint))
  (match (map-get? policies { policy-id: policy-id })
    policy (and 
             (is-eq (get status policy) status-active)
             (< stacks-block-height (get policy-end policy)))
    false
  )
)

;; private functions

;; Calculate Risk Score
(define-private (calculate-risk-score
  (industry-risk uint)
  (safety-record uint)
  (years-in-business uint)
  (employee-count uint))
  (let (
    (base-score (+ industry-risk safety-record))
    (experience-adjustment (if (>= years-in-business u5) u0 u1))
    (size-adjustment (if (>= employee-count u50) u1 u0))
    (total-score (+ base-score experience-adjustment size-adjustment))
  )
    (if (<= total-score u2)
      risk-low
      (if (<= total-score u4)
        risk-medium
        risk-high
      )
    )
  )
)

;; Calculate Premium
(define-private (calculate-premium
  (coverage-amount uint)
  (risk-score uint)
  (safety-program bool))
  (let (
    (base-rate (if (is-eq risk-score risk-low)
                  u50   ;; 0.5% for low risk
                  (if (is-eq risk-score risk-medium)
                    u100  ;; 1% for medium risk
                    u150  ;; 1.5% for high risk
                  )
               ))
    (base-premium (/ (* coverage-amount base-rate) u10000))
    (discount (if safety-program u10 u0))  ;; 10% discount
    (discounted-premium (- base-premium (/ (* base-premium discount) u100)))
  )
    discounted-premium
  )
)
