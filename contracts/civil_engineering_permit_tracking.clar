;; title: civil_engineering_permit_tracking
;; version: 1.0.0
;; summary: Smart contract for Civil Engineering Permit Tracking

(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-STATUS (err u400))
(define-constant ERR-PERMIT-EXISTS (err u409))
(define-constant ERR-INSPECTION-FAILED (err u422))
(define-constant ERR-INVALID-DATE (err u412))

(define-constant PERMIT-STATUS-PENDING u0)
(define-constant PERMIT-STATUS-APPROVED u1)
(define-constant PERMIT-STATUS-INSPECTING u2)
(define-constant PERMIT-STATUS-COMPLETED u3)
(define-constant PERMIT-STATUS-REJECTED u4)

(define-constant INSPECTION-STATUS-PENDING u0)
(define-constant INSPECTION-STATUS-PASSED u1)
(define-constant INSPECTION-STATUS-FAILED u2)

(define-data-var permit-counter uint u0)
(define-data-var inspection-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map permits
  { permit-id: uint }
  {
    project-name: (string-ascii 128),
    applicant: principal,
    location: (string-ascii 256),
    description: (string-ascii 512),
    status: uint,
    created-block: uint,
    approved-block: (optional uint),
    estimated-completion: uint,
    budget-amount: uint
  }
)

(define-map permit-inspections
  { inspection-id: uint }
  {
    permit-id: uint,
    inspector: principal,
    inspection-date: uint,
    status: uint,
    notes: (string-ascii 256),
    completed-block: (optional uint)
  }
)

(define-map permit-documents
  { permit-id: uint, doc-index: uint }
  {
    doc-name: (string-ascii 128),
    doc-hash: (buff 32),
    uploaded-block: uint,
    verified: bool
  }
)

(define-map approvers
  { approver-address: principal }
  { is-approved: bool }
)

(define-private (is-approved-reviewer (address principal))
  (let ((approver (map-get? approvers { approver-address: address })))
    (if (is-none approver)
      (is-eq address (var-get contract-owner))
      (get is-approved (unwrap-panic approver))
    )
  )
)

(define-public (submit-permit
  (project-name (string-ascii 128))
  (location (string-ascii 256))
  (description (string-ascii 512))
  (estimated-completion uint)
  (budget-amount uint)
)
  (let ((new-permit-id (+ (var-get permit-counter) u1)))
    (if (>= estimated-completion burn-block-height)
      (begin
        (map-set permits
          { permit-id: new-permit-id }
          {
            project-name: project-name,
            applicant: tx-sender,
            location: location,
            description: description,
            status: PERMIT-STATUS-PENDING,
            created-block: burn-block-height,
            approved-block: none,
            estimated-completion: estimated-completion,
            budget-amount: budget-amount
          }
        )
        (var-set permit-counter new-permit-id)
        (ok new-permit-id)
      )
      ERR-INVALID-DATE
    )
  )
)

(define-public (approve-permit (permit-id uint))
  (let ((permit (map-get? permits { permit-id: permit-id })))
    (if (is-none permit)
      ERR-NOT-FOUND
      (if (not (is-approved-reviewer tx-sender))
        ERR-UNAUTHORIZED
        (let ((current-permit (unwrap! permit ERR-NOT-FOUND)))
          (if (or
            (is-eq (get status current-permit) PERMIT-STATUS-APPROVED)
            (is-eq (get status current-permit) PERMIT-STATUS-COMPLETED)
          )
            ERR-INVALID-STATUS
            (begin
              (map-set permits
                { permit-id: permit-id }
                (merge current-permit {
                  status: PERMIT-STATUS-APPROVED,
                  approved-block: (some burn-block-height)
                })
              )
              (ok true)
            )
          )
        )
      )
    )
  )
)

(define-public (schedule-inspection (permit-id uint) (inspector principal) (inspection-date uint))
  (let (
    (permit (map-get? permits { permit-id: permit-id }))
    (new-inspection-id (+ (var-get inspection-counter) u1))
  )
    (if (is-none permit)
      ERR-NOT-FOUND
      (let ((current-permit (unwrap! permit ERR-NOT-FOUND)))
        (if (not (is-eq (get status current-permit) PERMIT-STATUS-APPROVED))
          ERR-INVALID-STATUS
          (begin
            (map-set permit-inspections
              { inspection-id: new-inspection-id }
              {
                permit-id: permit-id,
                inspector: inspector,
                inspection-date: inspection-date,
                status: INSPECTION-STATUS-PENDING,
                notes: "",
                completed-block: none
              }
            )
            (var-set inspection-counter new-inspection-id)
            (ok new-inspection-id)
          )
        )
      )
    )
  )
)

(define-public (submit-inspection-result
  (inspection-id uint)
  (passed bool)
  (notes (string-ascii 256))
)
  (let ((inspection (map-get? permit-inspections { inspection-id: inspection-id })))
    (if (is-none inspection)
      ERR-NOT-FOUND
      (let ((current-inspection (unwrap! inspection ERR-NOT-FOUND)))
        (if (not (is-eq tx-sender (get inspector current-inspection)))
          ERR-UNAUTHORIZED
          (let (
            (permit-id (get permit-id current-inspection))
            (permit (map-get? permits { permit-id: permit-id }))
            (result-status (if passed INSPECTION-STATUS-PASSED INSPECTION-STATUS-FAILED))
          )
            (if (is-none permit)
              ERR-NOT-FOUND
              (begin
                (map-set permit-inspections
                  { inspection-id: inspection-id }
                  (merge current-inspection {
                    status: result-status,
                    notes: notes,
                    completed-block: (some burn-block-height)
                  })
                )
                (if passed
                  (let ((current-permit (unwrap! permit ERR-NOT-FOUND)))
                    (map-set permits
                      { permit-id: permit-id }
                      (merge current-permit { status: PERMIT-STATUS-INSPECTING })
                    )
                    (ok true)
                  )
                  ERR-INSPECTION-FAILED
                )
              )
            )
          )
        )
      )
    )
  )
)

(define-public (complete-permit (permit-id uint))
  (let ((permit (map-get? permits { permit-id: permit-id })))
    (if (is-none permit)
      ERR-NOT-FOUND
      (let ((current-permit (unwrap! permit ERR-NOT-FOUND)))
        (if (not (is-approved-reviewer tx-sender))
          ERR-UNAUTHORIZED
          (begin
            (map-set permits
              { permit-id: permit-id }
              (merge current-permit { status: PERMIT-STATUS-COMPLETED })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (upload-document
  (permit-id uint)
  (doc-index uint)
  (doc-name (string-ascii 128))
  (doc-hash (buff 32))
)
  (let ((permit (map-get? permits { permit-id: permit-id })))
    (if (is-none permit)
      ERR-NOT-FOUND
      (let ((current-permit (unwrap! permit ERR-NOT-FOUND)))
        (if (not (is-eq tx-sender (get applicant current-permit)))
          ERR-UNAUTHORIZED
          (begin
            (map-set permit-documents
              { permit-id: permit-id, doc-index: doc-index }
              {
                doc-name: doc-name,
                doc-hash: doc-hash,
                uploaded-block: burn-block-height,
                verified: false
              }
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (add-approver (approver-address principal))
  (if (is-eq tx-sender (var-get contract-owner))
    (begin
      (map-set approvers
        { approver-address: approver-address }
        { is-approved: true }
      )
      (ok true)
    )
    ERR-UNAUTHORIZED
  )
)

(define-public (remove-approver (approver-address principal))
  (if (is-eq tx-sender (var-get contract-owner))
    (begin
      (map-set approvers
        { approver-address: approver-address }
        { is-approved: false }
      )
      (ok true)
    )
    ERR-UNAUTHORIZED
  )
)

(define-read-only (get-permit (permit-id uint))
  (map-get? permits { permit-id: permit-id })
)

(define-read-only (get-inspection (inspection-id uint))
  (map-get? permit-inspections { inspection-id: inspection-id })
)

(define-read-only (get-document (permit-id uint) (doc-index uint))
  (map-get? permit-documents { permit-id: permit-id, doc-index: doc-index })
)

(define-read-only (get-permit-count)
  (var-get permit-counter)
)

(define-read-only (get-inspection-count)
  (var-get inspection-counter)
)
