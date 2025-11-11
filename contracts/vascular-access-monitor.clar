;; Vascular Access Monitor Smart Contract
;; Tracks fistula/graft function, schedules interventions, prevents dialysis access failure

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-invalid-input (err u104))

;; Data Variables
(define-data-var access-nonce uint u0)
(define-data-var assessment-nonce uint u0)
(define-data-var intervention-nonce uint u0)

;; Access Type Constants
(define-constant type-fistula u0)
(define-constant type-graft u1)
(define-constant type-catheter u2)

;; Access Status
(define-constant status-functional u0)
(define-constant status-at-risk u1)
(define-constant status-failing u2)
(define-constant status-failed u3)

;; Intervention Status
(define-constant intervention-scheduled u0)
(define-constant intervention-completed u1)
(define-constant intervention-cancelled u2)

;; Data Maps

;; Vascular Access Registry
(define-map vascular-accesses
  { access-id: uint }
  {
    patient-id: (string-ascii 100),
    access-type: uint,
    creation-date: uint,
    location: (string-ascii 100),
    status: uint,
    last-assessment-date: (optional uint),
    total-assessments: uint,
    interventions-count: uint
  }
)

;; Access Assessments
(define-map assessments
  { assessment-id: uint }
  {
    access-id: uint,
    assessment-date: uint,
    flow-rate: uint,
    venous-pressure: uint,
    physical-exam-findings: (string-ascii 500),
    complications-detected: bool,
    risk-level: uint,
    assessor: principal
  }
)

;; Interventions
(define-map interventions
  { intervention-id: uint }
  {
    access-id: uint,
    intervention-type: (string-ascii 200),
    scheduled-date: uint,
    performed-date: (optional uint),
    status: uint,
    outcome: (optional (string-ascii 500)),
    provider: principal
  }
)

;; Patient Access Index
(define-map patient-accesses
  { patient-id: (string-ascii 100) }
  { access-ids: (list 20 uint) }
)

;; Access Assessments Index
(define-map access-assessments
  { access-id: uint }
  { assessment-ids: (list 200 uint) }
)

;; Access Interventions Index
(define-map access-interventions
  { access-id: uint }
  { intervention-ids: (list 50 uint) }
)

;; Read-only functions

(define-read-only (get-vascular-access (access-id uint))
  (map-get? vascular-accesses { access-id: access-id })
)

(define-read-only (get-assessment (assessment-id uint))
  (map-get? assessments { assessment-id: assessment-id })
)

(define-read-only (get-intervention (intervention-id uint))
  (map-get? interventions { intervention-id: intervention-id })
)

(define-read-only (get-patient-accesses (patient-id (string-ascii 100)))
  (default-to
    { access-ids: (list) }
    (map-get? patient-accesses { patient-id: patient-id })
  )
)

(define-read-only (get-access-assessments (access-id uint))
  (default-to
    { assessment-ids: (list) }
    (map-get? access-assessments { access-id: access-id })
  )
)

(define-read-only (get-access-interventions (access-id uint))
  (default-to
    { intervention-ids: (list) }
    (map-get? access-interventions { access-id: access-id })
  )
)

;; Public functions

;; Create vascular access
(define-public (create-vascular-access
  (patient-id (string-ascii 100))
  (access-type uint)
  (location (string-ascii 100)))
  (let
    (
      (new-access-id (+ (var-get access-nonce) u1))
      (current-accesses (get access-ids (get-patient-accesses patient-id)))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= access-type type-catheter) err-invalid-input)
    
    (map-set vascular-accesses
      { access-id: new-access-id }
      {
        patient-id: patient-id,
        access-type: access-type,
        creation-date: stacks-block-height,
        location: location,
        status: status-functional,
        last-assessment-date: none,
        total-assessments: u0,
        interventions-count: u0
      }
    )
    
    (map-set patient-accesses
      { patient-id: patient-id }
      { access-ids: (unwrap! (as-max-len? (append current-accesses new-access-id) u20) err-invalid-input) }
    )
    
    (var-set access-nonce new-access-id)
    (ok new-access-id)
  )
)

;; Record assessment
(define-public (record-assessment
  (access-id uint)
  (flow-rate uint)
  (venous-pressure uint)
  (physical-exam-findings (string-ascii 500))
  (complications-detected bool)
  (risk-level uint))
  (let
    (
      (access (unwrap! (get-vascular-access access-id) err-not-found))
      (new-assessment-id (+ (var-get assessment-nonce) u1))
      (current-assessments (get assessment-ids (get-access-assessments access-id)))
      (new-status (if complications-detected status-at-risk status-functional))
    )
    (asserts! (> flow-rate u0) err-invalid-input)
    (asserts! (> venous-pressure u0) err-invalid-input)
    
    (map-set assessments
      { assessment-id: new-assessment-id }
      {
        access-id: access-id,
        assessment-date: stacks-block-height,
        flow-rate: flow-rate,
        venous-pressure: venous-pressure,
        physical-exam-findings: physical-exam-findings,
        complications-detected: complications-detected,
        risk-level: risk-level,
        assessor: tx-sender
      }
    )
    
    (map-set vascular-accesses
      { access-id: access-id }
      (merge access {
        status: new-status,
        last-assessment-date: (some stacks-block-height),
        total-assessments: (+ (get total-assessments access) u1)
      })
    )
    
    (map-set access-assessments
      { access-id: access-id }
      { assessment-ids: (unwrap! (as-max-len? (append current-assessments new-assessment-id) u200) err-invalid-input) }
    )
    
    (var-set assessment-nonce new-assessment-id)
    (ok new-assessment-id)
  )
)

;; Schedule intervention
(define-public (schedule-intervention
  (access-id uint)
  (intervention-type (string-ascii 200))
  (scheduled-date uint))
  (let
    (
      (access (unwrap! (get-vascular-access access-id) err-not-found))
      (new-intervention-id (+ (var-get intervention-nonce) u1))
      (current-interventions (get intervention-ids (get-access-interventions access-id)))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set interventions
      { intervention-id: new-intervention-id }
      {
        access-id: access-id,
        intervention-type: intervention-type,
        scheduled-date: scheduled-date,
        performed-date: none,
        status: intervention-scheduled,
        outcome: none,
        provider: tx-sender
      }
    )
    
    (map-set vascular-accesses
      { access-id: access-id }
      (merge access {
        interventions-count: (+ (get interventions-count access) u1)
      })
    )
    
    (map-set access-interventions
      { access-id: access-id }
      { intervention-ids: (unwrap! (as-max-len? (append current-interventions new-intervention-id) u50) err-invalid-input) }
    )
    
    (var-set intervention-nonce new-intervention-id)
    (ok new-intervention-id)
  )
)

;; Complete intervention
(define-public (complete-intervention
  (intervention-id uint)
  (outcome (string-ascii 500)))
  (let
    (
      (intervention (unwrap! (get-intervention intervention-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get provider intervention)) err-unauthorized)
    (asserts! (is-eq (get status intervention) intervention-scheduled) err-invalid-status)
    
    (map-set interventions
      { intervention-id: intervention-id }
      (merge intervention {
        performed-date: (some stacks-block-height),
        status: intervention-completed,
        outcome: (some outcome)
      })
    )
    (ok true)
  )
)

;; Update access status
(define-public (update-access-status
  (access-id uint)
  (new-status uint))
  (let
    (
      (access (unwrap! (get-vascular-access access-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-status status-failed) err-invalid-input)
    
    (map-set vascular-accesses
      { access-id: access-id }
      (merge access { status: new-status })
    )
    (ok true)
  )
)
