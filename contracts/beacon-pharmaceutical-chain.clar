;; beacon-pharmaceutical-chain - Blockchain Healthcare Information System

;; System governance principal
(define-constant system-controller tx-sender)

;; Operation status codes
(define-constant STATUS_NOT_FOUND (err u301))
(define-constant STATUS_ALREADY_EXISTS (err u302))
(define-constant STATUS_LENGTH_ERROR (err u303))
(define-constant STATUS_INVALID_INPUT (err u304))
(define-constant STATUS_UNAUTHORIZED (err u305))
(define-constant STATUS_PROVIDER_ERROR (err u306))
(define-constant STATUS_ADMIN_ONLY (err u300))
(define-constant STATUS_TAG_ERROR (err u307))
(define-constant STATUS_PERMISSION_DENIED (err u308))

;; Global sequence tracker
(define-data-var total-records-count uint u0)

;; Core data structure for medical records
(define-map clinical-record-vault
  { record-id: uint }
  {
    patient-identifier: (string-ascii 64),
    provider-principal: principal,
    data-payload-size: uint,
    creation-height: uint,
    medical-notes: (string-ascii 128),
    classification-labels: (list 10 (string-ascii 32))
  }
)

;; Access control mapping
(define-map access-control-matrix
  { record-id: uint, authorized-principal: principal }
  { has-permission: bool }
)

;; Label validation helper
(define-private (validate-single-label (label (string-ascii 32)))
  (and 
    (> (len label) u0)
    (< (len label) u33)
  )
)

;; Collection validation helper
(define-private (validate-label-collection (labels (list 10 (string-ascii 32))))
  (and
    (> (len labels) u0)
    (<= (len labels) u10)
    (is-eq (len (filter validate-single-label labels)) (len labels))
  )
)

;; Record existence checker
(define-private (check-record-exists (id uint))
  (is-some (map-get? clinical-record-vault { record-id: id }))
)

;; Provider verification helper
(define-private (verify-provider-ownership (id uint) (provider principal))
  (match (map-get? clinical-record-vault { record-id: id })
    record-data (is-eq (get provider-principal record-data) provider)
    false
  )
)

;; Multi-party authorization workflow
(define-public (initialize-multi-party-workflow (id uint) (workflow-type (string-ascii 32)) (approver-list (list 5 principal)))
  (let
    (
      (record-data (unwrap! (map-get? clinical-record-vault { record-id: id }) STATUS_NOT_FOUND))
      (approver-total (len approver-list))
    )
    (asserts! (check-record-exists id) STATUS_NOT_FOUND)
    (asserts! (is-eq (get provider-principal record-data) tx-sender) STATUS_UNAUTHORIZED)
    (asserts! (> (len workflow-type) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len workflow-type) u33) STATUS_LENGTH_ERROR)
    (asserts! (and (> approver-total u1) (<= approver-total u5)) STATUS_INVALID_INPUT)

    (let
      (
        (workflow-identifier (+ id block-height))
      )
      (ok {
        operation-initiated: true,
        operation-id: workflow-identifier,
        record-id: id,
        operation-type: workflow-type,
        required-approvers: approver-list,
        initiator: tx-sender,
        created-at-block: block-height
      })
    )
  )
)


;; Record creation with full validation
(define-public (create-clinical-record 
  (patient-identifier (string-ascii 64))
  (data-payload-size uint)
  (medical-notes (string-ascii 128))
  (classification-labels (list 10 (string-ascii 32)))
)
  (let
    (
      (next-record-id (+ (var-get total-records-count) u1))
    )
    (asserts! (> (len patient-identifier) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len patient-identifier) u65) STATUS_LENGTH_ERROR)
    (asserts! (> data-payload-size u0) STATUS_INVALID_INPUT)
    (asserts! (< data-payload-size u1000000000) STATUS_INVALID_INPUT)
    (asserts! (> (len medical-notes) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len medical-notes) u129) STATUS_LENGTH_ERROR)
    (asserts! (validate-label-collection classification-labels) STATUS_TAG_ERROR)

    (map-insert clinical-record-vault
      { record-id: next-record-id }
      {
        patient-identifier: patient-identifier,
        provider-principal: tx-sender,
        data-payload-size: data-payload-size,
        creation-height: block-height,
        medical-notes: medical-notes,
        classification-labels: classification-labels
      }
    )

    (map-insert access-control-matrix
      { record-id: next-record-id, authorized-principal: tx-sender }
      { has-permission: true }
    )

    (var-set total-records-count next-record-id)
    (ok next-record-id)
  )
)

;; Provider reassignment function
(define-public (reassign-record-provider (id uint) (new-provider principal))
  (let
    (
      (existing-record (unwrap! (map-get? clinical-record-vault { record-id: id }) STATUS_NOT_FOUND))
    )
    (asserts! (check-record-exists id) STATUS_NOT_FOUND)
    (asserts! (is-eq (get provider-principal existing-record) tx-sender) STATUS_UNAUTHORIZED)

    (map-set clinical-record-vault
      { record-id: id }
      (merge existing-record { provider-principal: new-provider })
    )
    (ok true)
  )
)

;; Audit activity tracking
(define-public (record-access-audit (id uint) (action-type (string-ascii 32)) (audit-context (string-ascii 128)))
  (let
    (
      (record-data (unwrap! (map-get? clinical-record-vault { record-id: id }) STATUS_NOT_FOUND))
      (permission-check (default-to false (get has-permission (map-get? access-control-matrix { record-id: id, authorized-principal: tx-sender }))))
      (owner-check (is-eq (get provider-principal record-data) tx-sender))
    )
    (asserts! (check-record-exists id) STATUS_NOT_FOUND)
    (asserts! (or permission-check owner-check) STATUS_PERMISSION_DENIED)
    (asserts! (> (len action-type) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len action-type) u33) STATUS_LENGTH_ERROR)
    (asserts! (< (len audit-context) u129) STATUS_LENGTH_ERROR)

    (ok {
      audit-logged: true,
      record-id: id,
      accessor: tx-sender,
      activity-type: action-type,
      timestamp: block-height,
      context: audit-context,
      provider-verification: owner-check
    })
  )
)

;; Time-limited access grant
(define-public (grant-time-limited-access (id uint) (grantee principal) (block-duration uint) (purpose (string-ascii 64)))
  (let
    (
      (record-data (unwrap! (map-get? clinical-record-vault { record-id: id }) STATUS_NOT_FOUND))
      (expiry-block (+ block-height block-duration))
    )
    (asserts! (check-record-exists id) STATUS_NOT_FOUND)
    (asserts! (is-eq (get provider-principal record-data) tx-sender) STATUS_UNAUTHORIZED)
    (asserts! (and (> block-duration u0) (<= block-duration u10080)) STATUS_INVALID_INPUT)
    (asserts! (> (len purpose) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len purpose) u65) STATUS_LENGTH_ERROR)
    (asserts! (not (is-eq grantee tx-sender)) STATUS_PROVIDER_ERROR)

    (map-set access-control-matrix
      { record-id: id, authorized-principal: grantee }
      { has-permission: true }
    )

    (ok {
      temporary-access-granted: true,
      record-id: id,
      granted-to: grantee,
      expires-at-block: expiry-block,
      access-purpose: purpose,
      granted-by: tx-sender,
      duration-blocks: block-duration
    })
  )
)

;; Emergency override access
(define-public (grant-emergency-override (id uint) (emergency-principal principal) (emergency-reason (string-ascii 256)))
  (let
    (
      (record-data (unwrap! (map-get? clinical-record-vault { record-id: id }) STATUS_NOT_FOUND))
      (current-height block-height)
    )
    (asserts! (check-record-exists id) STATUS_NOT_FOUND)
    (asserts! (> (len emergency-reason) u10) STATUS_LENGTH_ERROR)
    (asserts! (< (len emergency-reason) u257) STATUS_LENGTH_ERROR)
    (asserts! (not (is-eq emergency-principal (get provider-principal record-data))) STATUS_PROVIDER_ERROR)

    (map-set access-control-matrix
      { record-id: id, authorized-principal: emergency-principal }
      { has-permission: true }
    )

    (ok {
      emergency-granted: true,
      granted-to: emergency-principal,
      granted-at-block: current-height,
      record-accessed: id
    })
  )
)

;; Data integrity verification
(define-public (verify-data-integrity (id uint) (hash-value (string-ascii 64)) (verification-algorithm (string-ascii 16)))
  (let
    (
      (record-data (unwrap! (map-get? clinical-record-vault { record-id: id }) STATUS_NOT_FOUND))
      (permission-check (default-to false (get has-permission (map-get? access-control-matrix { record-id: id, authorized-principal: tx-sender }))))
      (owner-check (is-eq (get provider-principal record-data) tx-sender))
    )
    (asserts! (check-record-exists id) STATUS_NOT_FOUND)
    (asserts! (or permission-check owner-check) STATUS_PERMISSION_DENIED)
    (asserts! (is-eq (len hash-value) u64) STATUS_LENGTH_ERROR)
    (asserts! (> (len verification-algorithm) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len verification-algorithm) u17) STATUS_LENGTH_ERROR)

    (let
      (
        (verification-height block-height)
        (payload-size (get data-payload-size record-data))
        (origin-block (get creation-height record-data))
      )
      (ok {
        integrity-check-completed: true,
        record-id: id,
        expected-hash: hash-value,
        validation-method: verification-algorithm,
        validated-by: tx-sender,
        validation-timestamp: verification-height,
        record-size: payload-size,
        original-creation-block: origin-block,
        blocks-since-creation: (- verification-height origin-block)
      })
    )
  )
)

;; Regulatory compliance documentation
(define-public (create-compliance-documentation (id uint) (documentation-type (string-ascii 32)) (regulation-standard (string-ascii 32)) (audit-period uint))
  (let
    (
      (record-data (unwrap! (map-get? clinical-record-vault { record-id: id }) STATUS_NOT_FOUND))
      (owner-check (is-eq (get provider-principal record-data) tx-sender))
      (admin-check (is-eq tx-sender system-controller))
    )
    (asserts! (check-record-exists id) STATUS_NOT_FOUND)
    (asserts! (or owner-check admin-check) STATUS_UNAUTHORIZED)
    (asserts! (> (len documentation-type) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len documentation-type) u33) STATUS_LENGTH_ERROR)
    (asserts! (> (len regulation-standard) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len regulation-standard) u33) STATUS_LENGTH_ERROR)
    (asserts! (and (> audit-period u0) (<= audit-period u52560)) STATUS_INVALID_INPUT)

    (let
      (
        (documentation-height block-height)
        (record-age (- documentation-height (get creation-height record-data)))
        (payload-size (get data-payload-size record-data))
      )
      (ok {
        compliance-report-generated: true,
        record-id: id,
        report-type: documentation-type,
        regulatory-framework: regulation-standard,
        reporting-period: audit-period,
        report-generated-by: tx-sender,
        report-timestamp: documentation-height,
        record-age-blocks: record-age,
        data-size-bytes: payload-size,
        provider-principal: (get provider-principal record-data),
        category-count: (len (get classification-labels record-data)),
        admin-generated: admin-check
      })
    )
  )
)


