;; Manufacturing Transparency and Labor Monitoring Smart Contract
;; Sustainable Fashion Transformation System

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u401))
(define-constant ERR_INVALID_INPUT (err u400))
(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_ALREADY_EXISTS (err u409))

;; Manufacturing stages
(define-constant STAGE_RAW_MATERIAL u1)
(define-constant STAGE_FABRIC_PRODUCTION u2)
(define-constant STAGE_CUTTING u3)
(define-constant STAGE_SEWING u4)
(define-constant STAGE_FINISHING u5)
(define-constant STAGE_PACKAGING u6)

;; Labor compliance levels
(define-constant COMPLIANCE_EXCELLENT u1)
(define-constant COMPLIANCE_GOOD u2)
(define-constant COMPLIANCE_FAIR u3)
(define-constant COMPLIANCE_POOR u4)
(define-constant COMPLIANCE_CRITICAL u5)

;; Data Variables
(define-data-var next-facility-id uint u1)
(define-data-var next-audit-id uint u1)
(define-data-var next-worker-id uint u1)
(define-data-var total-facilities uint u0)
(define-data-var certified-facilities uint u0)

;; Data Maps
(define-map manufacturing-facilities
  uint ;; facility-id
  {
    facility-name: (string-ascii 200),
    owner: principal,
    location: (string-ascii 300),
    facility-type: (string-ascii 100),
    worker-count: uint,
    production-capacity: uint,
    certification-status: uint,
    registration-date: uint,
    contact-information: (string-ascii 500),
    manufacturing-stages: (list 10 uint),
    compliance-rating: uint,
    last-audit-date: (optional uint),
    quality-certifications: (list 10 (string-ascii 50)),
    transparency-score: uint,
    annual-production-volume: uint
  }
)

(define-map labor-audits
  uint ;; audit-id
  {
    facility-id: uint,
    auditor: principal,
    audit-date: uint,
    audit-type: (string-ascii 100),
    working-hours-compliance: uint,
    wage-compliance: uint,
    safety-standards-compliance: uint,
    child-labor-compliance: bool,
    freedom-association-compliance: bool,
    discrimination-compliance: bool,
    overall-compliance-score: uint,
    findings: (string-ascii 2000),
    corrective-actions: (string-ascii 2000),
    follow-up-required: bool,
    certification-awarded: bool,
    next-audit-date: uint
  }
)

(define-map worker-records
  uint ;; worker-id
  {
    facility-id: uint,
    worker-name: (string-ascii 100),
    worker-id-number: (string-ascii 50),
    age: uint,
    position: (string-ascii 100),
    hire-date: uint,
    wage-rate: uint,
    hours-worked-weekly: uint,
    training-completed: (list 10 (string-ascii 100)),
    safety-incidents: uint,
    performance-rating: uint,
    contract-type: (string-ascii 50),
    benefits-enrolled: bool,
    grievances-filed: uint,
    active-status: bool
  }
)

(define-map production-batches
  uint ;; batch-id
  {
    facility-id: uint,
    batch-number: (string-ascii 100),
    production-date: uint,
    product-type: (string-ascii 100),
    quantity-produced: uint,
    quality-grade: uint,
    workers-involved: (list 50 uint),
    production-time: uint,
    materials-used: (string-ascii 500),
    quality-checks-passed: bool,
    environmental-impact-score: uint,
    traceability-code: (string-ascii 100),
    certification-compliance: bool,
    waste-generated: uint,
    energy-consumed: uint
  }
)

(define-map certified-auditors
  principal
  {
    auditor-name: (string-ascii 100),
    organization: (string-ascii 200),
    certification-number: (string-ascii 100),
    specialization: (string-ascii 200),
    experience-years: uint,
    audits-completed: uint,
    accuracy-rating: uint,
    active-status: bool,
    certification-expiry: uint
  }
)

(define-map transparency-reports
  uint ;; report-id
  {
    facility-id: uint,
    reporting-period: uint,
    total-workers: uint,
    average-wage: uint,
    average-working-hours: uint,
    training-programs-conducted: uint,
    safety-incidents: uint,
    grievances-resolved: uint,
    environmental-initiatives: (string-ascii 1000),
    community-programs: (string-ascii 1000),
    sustainability-metrics: (string-ascii 1000),
    report-date: uint,
    verified: bool,
    verifier: (optional principal)
  }
)

;; Private Functions
(define-private (calculate-compliance-score
  (hours uint) (wage uint) (safety uint) (child bool) (freedom bool) (discrimination bool)
)
  (let (
    (base-score (+ hours wage safety))
    (bonus-score (+ (if child u15 u0)
                   (if freedom u10 u0)
                   (if discrimination u10 u0)))
  )
    (+ (/ base-score u3) bonus-score)
  )
)

(define-private (is-certified-auditor (user principal))
  (match (map-get? certified-auditors user)
    auditor (get active-status auditor)
    false
  )
)

(define-private (validate-compliance-rating (rating uint))
  (and (>= rating COMPLIANCE_EXCELLENT) (<= rating COMPLIANCE_CRITICAL))
)

;; Public Functions
(define-public (register-manufacturing-facility
  (facility-name (string-ascii 200))
  (location (string-ascii 300))
  (facility-type (string-ascii 100))
  (worker-count uint)
  (production-capacity uint)
  (contact-information (string-ascii 500))
  (manufacturing-stages (list 10 uint))
  (quality-certifications (list 10 (string-ascii 50)))
  (annual-production-volume uint)
)
  (let (
    (facility-id (var-get next-facility-id))
  )
    (asserts! (> (len facility-name) u0) ERR_INVALID_INPUT)
    (asserts! (> worker-count u0) ERR_INVALID_INPUT)
    (asserts! (> production-capacity u0) ERR_INVALID_INPUT)
    
    (map-set manufacturing-facilities
      facility-id
      {
        facility-name: facility-name,
        owner: tx-sender,
        location: location,
        facility-type: facility-type,
        worker-count: worker-count,
        production-capacity: production-capacity,
        certification-status: u0,
        registration-date: block-height,
        contact-information: contact-information,
        manufacturing-stages: manufacturing-stages,
        compliance-rating: u0,
        last-audit-date: none,
        quality-certifications: quality-certifications,
        transparency-score: u0,
        annual-production-volume: annual-production-volume
      }
    )
    
    (var-set next-facility-id (+ facility-id u1))
    (var-set total-facilities (+ (var-get total-facilities) u1))
    
    (ok facility-id)
  )
)

(define-public (conduct-labor-audit
  (facility-id uint)
  (audit-type (string-ascii 100))
  (working-hours-compliance uint)
  (wage-compliance uint)
  (safety-standards-compliance uint)
  (child-labor-compliance bool)
  (freedom-association-compliance bool)
  (discrimination-compliance bool)
  (findings (string-ascii 2000))
  (corrective-actions (string-ascii 2000))
  (next-audit-date uint)
)
  (let (
    (audit-id (var-get next-audit-id))
    (facility (unwrap! (map-get? manufacturing-facilities facility-id) ERR_NOT_FOUND))
    (compliance-score (calculate-compliance-score working-hours-compliance wage-compliance
                                               safety-standards-compliance child-labor-compliance
                                               freedom-association-compliance discrimination-compliance))
  )
    (asserts! (is-certified-auditor tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (> next-audit-date block-height) ERR_INVALID_INPUT)
    (asserts! (and (<= working-hours-compliance u100) (<= wage-compliance u100)
                   (<= safety-standards-compliance u100)) ERR_INVALID_INPUT)
    
    (map-set labor-audits
      audit-id
      {
        facility-id: facility-id,
        auditor: tx-sender,
        audit-date: block-height,
        audit-type: audit-type,
        working-hours-compliance: working-hours-compliance,
        wage-compliance: wage-compliance,
        safety-standards-compliance: safety-standards-compliance,
        child-labor-compliance: child-labor-compliance,
        freedom-association-compliance: freedom-association-compliance,
        discrimination-compliance: discrimination-compliance,
        overall-compliance-score: compliance-score,
        findings: findings,
        corrective-actions: corrective-actions,
        follow-up-required: (< compliance-score u70),
        certification-awarded: (>= compliance-score u85),
        next-audit-date: next-audit-date
      }
    )
    
    ;; Update facility compliance rating
    (map-set manufacturing-facilities
      facility-id
      (merge facility {
        compliance-rating: compliance-score,
        last-audit-date: (some block-height),
        certification-status: (if (>= compliance-score u85) u1 u0)
      })
    )
    
    (if (>= compliance-score u85)
      (var-set certified-facilities (+ (var-get certified-facilities) u1))
      true
    )
    
    (var-set next-audit-id (+ audit-id u1))
    (ok audit-id)
  )
)

(define-public (register-worker
  (facility-id uint)
  (worker-name (string-ascii 100))
  (worker-id-number (string-ascii 50))
  (age uint)
  (position (string-ascii 100))
  (wage-rate uint)
  (contract-type (string-ascii 50))
)
  (let (
    (worker-id (var-get next-worker-id))
    (facility (unwrap! (map-get? manufacturing-facilities facility-id) ERR_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (get owner facility)) ERR_NOT_AUTHORIZED)
    (asserts! (> (len worker-name) u0) ERR_INVALID_INPUT)
    (asserts! (>= age u18) ERR_INVALID_INPUT) ;; Minimum working age
    (asserts! (> wage-rate u0) ERR_INVALID_INPUT)
    
    (map-set worker-records
      worker-id
      {
        facility-id: facility-id,
        worker-name: worker-name,
        worker-id-number: worker-id-number,
        age: age,
        position: position,
        hire-date: block-height,
        wage-rate: wage-rate,
        hours-worked-weekly: u40,
        training-completed: (list),
        safety-incidents: u0,
        performance-rating: u0,
        contract-type: contract-type,
        benefits-enrolled: false,
        grievances-filed: u0,
        active-status: true
      }
    )
    
    (var-set next-worker-id (+ worker-id u1))
    (ok worker-id)
  )
)

;; Read-only functions
(define-read-only (get-facility-details (facility-id uint))
  (map-get? manufacturing-facilities facility-id)
)

(define-read-only (get-audit-report (audit-id uint))
  (map-get? labor-audits audit-id)
)

(define-read-only (get-worker-record (worker-id uint))
  (map-get? worker-records worker-id)
)

(define-read-only (get-system-statistics)
  {
    total-facilities: (var-get total-facilities),
    certified-facilities: (var-get certified-facilities),
    certification-rate: (if (> (var-get total-facilities) u0)
                         (/ (* (var-get certified-facilities) u100) (var-get total-facilities))
                         u0)
  }
)

(define-read-only (is-contract-owner (user principal))
  (is-eq user CONTRACT_OWNER)
)


;; title: manufacturing-transparency-and-labor-monitoring
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

