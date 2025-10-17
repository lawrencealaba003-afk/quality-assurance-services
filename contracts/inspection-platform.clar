;; Quality Assurance Services Smart Contract
;; Manages inspection platform with audit scheduling, defect tracking, corrective actions, and supplier certification

;; Data structures
(define-map audits
  { audit-id: uint }
  {
    supplier-id: uint,
    auditor: principal,
    audit-type: (string-ascii 50),
    scope: (string-ascii 200),
    scheduled-date: uint,
    completed-date: (optional uint),
    status: (string-ascii 20),
    score: (optional uint),
    created-at: uint
  }
)

(define-map suppliers
  { supplier-id: uint }
  {
    supplier-name: (string-ascii 100),
    contact-info: (string-ascii 200),
    industry: (string-ascii 50),
    certification-level: (string-ascii 20),
    last-audit: (optional uint),
    status: (string-ascii 20),
    registered-at: uint
  }
)

(define-map defects
  { defect-id: uint }
  {
    audit-id: uint,
    defect-type: (string-ascii 50),
    severity: (string-ascii 20),
    description: (string-ascii 300),
    location: (string-ascii 100),
    detected-by: principal,
    detected-at: uint,
    status: (string-ascii 20)
  }
)

(define-map corrective-actions
  { action-id: uint }
  {
    defect-id: uint,
    action-description: (string-ascii 300),
    assigned-to: principal,
    due-date: uint,
    completion-date: (optional uint),
    status: (string-ascii 20),
    priority: (string-ascii 20),
    created-at: uint
  }
)

(define-map certifications
  { certification-id: uint }
  {
    supplier-id: uint,
    certification-type: (string-ascii 50),
    issued-date: uint,
    expiry-date: uint,
    issued-by: principal,
    status: (string-ascii 20),
    requirements-met: bool
  }
)

;; Data variables
(define-data-var next-audit-id uint u1)
(define-data-var next-supplier-id uint u1)
(define-data-var next-defect-id uint u1)
(define-data-var next-action-id uint u1)
(define-data-var next-certification-id uint u1)
(define-data-var contract-owner principal tx-sender)

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-AUDIT-NOT-FOUND (err u101))
(define-constant ERR-SUPPLIER-NOT-FOUND (err u102))
(define-constant ERR-DEFECT-NOT-FOUND (err u103))
(define-constant ERR-ACTION-NOT-FOUND (err u104))
(define-constant ERR-INVALID-PARAMETERS (err u105))
(define-constant ERR-AUDIT-NOT-COMPLETED (err u106))

;; Read-only functions
(define-read-only (get-audit (audit-id uint))
  (map-get? audits { audit-id: audit-id })
)

(define-read-only (get-supplier (supplier-id uint))
  (map-get? suppliers { supplier-id: supplier-id })
)

(define-read-only (get-defect (defect-id uint))
  (map-get? defects { defect-id: defect-id })
)

(define-read-only (get-corrective-action (action-id uint))
  (map-get? corrective-actions { action-id: action-id })
)

(define-read-only (get-certification (certification-id uint))
  (map-get? certifications { certification-id: certification-id })
)

(define-read-only (get-contract-owner)
  (var-get contract-owner)
)

;; Public functions
(define-public (register-supplier (supplier-name (string-ascii 100)) (contact-info (string-ascii 200)) (industry (string-ascii 50)))
  (let
    (
      (supplier-id (var-get next-supplier-id))
    )
    (map-set suppliers
      { supplier-id: supplier-id }
      {
        supplier-name: supplier-name,
        contact-info: contact-info,
        industry: industry,
        certification-level: "none",
        last-audit: none,
        status: "active",
        registered-at: stacks-block-height
      }
    )
    (var-set next-supplier-id (+ supplier-id u1))
    (ok supplier-id)
  )
)

(define-public (schedule-audit (supplier-id uint) (audit-type (string-ascii 50)) (scope (string-ascii 200)) (scheduled-date uint))
  (let
    (
      (supplier-data (unwrap! (map-get? suppliers { supplier-id: supplier-id }) ERR-SUPPLIER-NOT-FOUND))
      (audit-id (var-get next-audit-id))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (map-set audits
      { audit-id: audit-id }
      {
        supplier-id: supplier-id,
        auditor: tx-sender,
        audit-type: audit-type,
        scope: scope,
        scheduled-date: scheduled-date,
        completed-date: none,
        status: "scheduled",
        score: none,
        created-at: stacks-block-height
      }
    )
    (var-set next-audit-id (+ audit-id u1))
    (ok audit-id)
  )
)

(define-public (complete-audit (audit-id uint) (score uint))
  (let
    (
      (audit-data (unwrap! (map-get? audits { audit-id: audit-id }) ERR-AUDIT-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get auditor audit-data)) ERR-NOT-AUTHORIZED)
    (asserts! (<= score u100) ERR-INVALID-PARAMETERS)
    (map-set audits
      { audit-id: audit-id }
      (merge audit-data { 
        completed-date: (some stacks-block-height),
        status: "completed",
        score: (some score)
      })
    )
    (map-set suppliers
      { supplier-id: (get supplier-id audit-data) }
      (merge 
        (unwrap! (map-get? suppliers { supplier-id: (get supplier-id audit-data) }) ERR-SUPPLIER-NOT-FOUND)
        { last-audit: (some stacks-block-height) }
      )
    )
    (ok true)
  )
)

(define-public (log-defect (audit-id uint) (defect-type (string-ascii 50)) (severity (string-ascii 20)) (description (string-ascii 300)) (location (string-ascii 100)))
  (let
    (
      (audit-data (unwrap! (map-get? audits { audit-id: audit-id }) ERR-AUDIT-NOT-FOUND))
      (defect-id (var-get next-defect-id))
    )
    (asserts! (is-eq tx-sender (get auditor audit-data)) ERR-NOT-AUTHORIZED)
    (map-set defects
      { defect-id: defect-id }
      {
        audit-id: audit-id,
        defect-type: defect-type,
        severity: severity,
        description: description,
        location: location,
        detected-by: tx-sender,
        detected-at: stacks-block-height,
        status: "open"
      }
    )
    (var-set next-defect-id (+ defect-id u1))
    (ok defect-id)
  )
)

(define-public (create-corrective-action (defect-id uint) (action-description (string-ascii 300)) (assigned-to principal) (due-date uint) (priority (string-ascii 20)))
  (let
    (
      (defect-data (unwrap! (map-get? defects { defect-id: defect-id }) ERR-DEFECT-NOT-FOUND))
      (action-id (var-get next-action-id))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (map-set corrective-actions
      { action-id: action-id }
      {
        defect-id: defect-id,
        action-description: action-description,
        assigned-to: assigned-to,
        due-date: due-date,
        completion-date: none,
        status: "assigned",
        priority: priority,
        created-at: stacks-block-height
      }
    )
    (var-set next-action-id (+ action-id u1))
    (ok action-id)
  )
)

(define-public (complete-corrective-action (action-id uint))
  (let
    (
      (action-data (unwrap! (map-get? corrective-actions { action-id: action-id }) ERR-ACTION-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get assigned-to action-data)) ERR-NOT-AUTHORIZED)
    (map-set corrective-actions
      { action-id: action-id }
      (merge action-data { 
        completion-date: (some stacks-block-height),
        status: "completed"
      })
    )
    (map-set defects
      { defect-id: (get defect-id action-data) }
      (merge 
        (unwrap! (map-get? defects { defect-id: (get defect-id action-data) }) ERR-DEFECT-NOT-FOUND)
        { status: "resolved" }
      )
    )
    (ok true)
  )
)

(define-public (issue-certification (supplier-id uint) (certification-type (string-ascii 50)) (expiry-date uint) (requirements-met bool))
  (let
    (
      (supplier-data (unwrap! (map-get? suppliers { supplier-id: supplier-id }) ERR-SUPPLIER-NOT-FOUND))
      (certification-id (var-get next-certification-id))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (get last-audit supplier-data)) ERR-AUDIT-NOT-COMPLETED)
    (map-set certifications
      { certification-id: certification-id }
      {
        supplier-id: supplier-id,
        certification-type: certification-type,
        issued-date: stacks-block-height,
        expiry-date: expiry-date,
        issued-by: tx-sender,
        status: (if requirements-met "active" "pending"),
        requirements-met: requirements-met
      }
    )
    (map-set suppliers
      { supplier-id: supplier-id }
      (merge supplier-data { 
        certification-level: (if requirements-met "certified" "provisional")
      })
    )
    (var-set next-certification-id (+ certification-id u1))
    (ok certification-id)
  )
)

(define-public (update-certification-status (certification-id uint) (new-status (string-ascii 20)))
  (let
    (
      (cert-data (unwrap! (map-get? certifications { certification-id: certification-id }) ERR-ACTION-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (map-set certifications
      { certification-id: certification-id }
      (merge cert-data { status: new-status })
    )
    (ok true)
  )
)

(define-public (update-supplier-status (supplier-id uint) (new-status (string-ascii 20)))
  (let
    (
      (supplier-data (unwrap! (map-get? suppliers { supplier-id: supplier-id }) ERR-SUPPLIER-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (map-set suppliers
      { supplier-id: supplier-id }
      (merge supplier-data { status: new-status })
    )
    (ok true)
  )
)


;; title: inspection-platform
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

