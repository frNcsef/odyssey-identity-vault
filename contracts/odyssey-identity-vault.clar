;; odyssey-identity-vault

;; Validation error constants
(define-constant ERROR_RECORD_NOT_FOUND (err u401))
(define-constant ERROR_DUPLICATE_RECORD (err u402))
(define-constant ERROR_STRING_VALIDATION_FAILED (err u403))
(define-constant ERROR_NUMERIC_VALIDATION_FAILED (err u404))
(define-constant ERROR_PERMISSION_DENIED (err u405))
(define-constant ERROR_INVALID_PARAMETER (err u406))
(define-constant ERROR_OPERATION_DISABLED (err u407))
(define-constant ERROR_ACCESS_RESTRICTED (err u408))
(define-constant ERROR_AUTHENTICATION_REQUIRED (err u409))
(define-constant ERROR_PRINCIPAL_INVALID (err u410))
(define-constant ERROR_RESOURCE_EXISTS (err u411))
(define-constant ERROR_COLLECTION_EMPTY (err u412))

;; Sequential identifier tracker
(define-data-var record-sequence-tracker uint u0)

;; Primary data structure for record storage
(define-map quantum-record-storage
  { record-identifier: uint }
  {
    record-name: (string-ascii 64),
    custodian-principal: principal,
    numeric-score: uint,
    genesis-block: uint,
    geographic-marker: (string-ascii 32),
    metadata-content: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)


;; System administrator principal
(define-constant SYSTEM_ADMIN tx-sender)

;; Access control mapping structure
(define-map authorization-registry
  { record-identifier: uint, authorized-principal: principal }
  { 
    access-granted: bool,
    authorization-source: principal,
    authorization-height: uint
  }
)

;; User bookmark tracking structure
(define-map bookmark-registry
  { user-principal: principal, record-identifier: uint }
  {
    bookmark-height: uint,
    modification-height: uint
  }
)

;; Validation helper for classification tag
(define-private (validate-single-tag (tag-value (string-ascii 32)))
  (and 
    (> (len tag-value) u0)
    (< (len tag-value) u33)
  )
)

;; Validation helper for tag collection
(define-private (validate-tag-collection (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter validate-single-tag tag-list)) (len tag-list))
  )
)

;; Principal address validation helper
(define-private (validate-principal-address (target-principal principal))
  (not (is-eq target-principal 'ST000000000000000000002AMW42H))
)

;; Record existence verification helper
(define-private (verify-record-existence (record-identifier uint))
  (is-some (map-get? quantum-record-storage { record-identifier: record-identifier }))
)

;; Custodian verification helper
(define-private (verify-custodianship (record-identifier uint) (target-principal principal))
  (match (map-get? quantum-record-storage { record-identifier: record-identifier })
    record-payload (is-eq (get custodian-principal record-payload) target-principal)
    false
  )
)

;; Numeric score retrieval helper
(define-private (retrieve-numeric-score (record-identifier uint))
  (default-to u0 
    (get numeric-score 
      (map-get? quantum-record-storage { record-identifier: record-identifier })
    )
  )
)

;; Authorization verification helper
(define-private (verify-authorization (record-identifier uint) (target-principal principal))
  (match (map-get? authorization-registry { record-identifier: record-identifier, authorized-principal: target-principal })
    auth-payload (get access-granted auth-payload)
    false
  )
)

;; Bookmark status verification helper
(define-private (verify-bookmark-status (record-identifier uint) (target-principal principal))
  (is-some (map-get? bookmark-registry { user-principal: target-principal, record-identifier: record-identifier }))
)

;; Public interface for record registration
(define-public (register-quantum-record (name-param (string-ascii 64)) (score-param uint) (marker-param (string-ascii 32)) 
                                  (metadata-param (string-ascii 128)) (tags-param (list 10 (string-ascii 32))))
  (let
    (
      (next-record-identifier (+ (var-get record-sequence-tracker) u1))
    )
    (asserts! (> (len name-param) u0) ERROR_STRING_VALIDATION_FAILED)
    (asserts! (< (len name-param) u65) ERROR_STRING_VALIDATION_FAILED)
    (asserts! (> score-param u0) ERROR_NUMERIC_VALIDATION_FAILED)
    (asserts! (< score-param u1000000000) ERROR_NUMERIC_VALIDATION_FAILED)
    (asserts! (> (len marker-param) u0) ERROR_INVALID_PARAMETER)
    (asserts! (< (len marker-param) u33) ERROR_INVALID_PARAMETER)
    (asserts! (> (len metadata-param) u0) ERROR_STRING_VALIDATION_FAILED)
    (asserts! (< (len metadata-param) u129) ERROR_STRING_VALIDATION_FAILED)
    (asserts! (validate-tag-collection tags-param) ERROR_STRING_VALIDATION_FAILED)

    (map-insert quantum-record-storage
      { record-identifier: next-record-identifier }
      {
        record-name: name-param,
        custodian-principal: tx-sender,
        numeric-score: score-param,
        genesis-block: block-height,
        geographic-marker: marker-param,
        metadata-content: metadata-param,
        classification-tags: tags-param
      }
    )

    (map-insert authorization-registry
      { record-identifier: next-record-identifier, authorized-principal: tx-sender }
      { 
        access-granted: true,
        authorization-source: tx-sender,
        authorization-height: block-height
      }
    )
    (var-set record-sequence-tracker next-record-identifier)
    (ok next-record-identifier)
  )
)

;; Public interface for record modification
(define-public (modify-quantum-record (record-identifier uint) (updated-name (string-ascii 64)) (updated-score uint) 
                                  (updated-marker (string-ascii 32)) (updated-metadata (string-ascii 128)) 
                                  (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (record-payload (unwrap! (map-get? quantum-record-storage { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (verify-record-existence record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get custodian-principal record-payload) tx-sender) ERROR_PERMISSION_DENIED)
    (asserts! (> (len updated-name) u0) ERROR_STRING_VALIDATION_FAILED)
    (asserts! (< (len updated-name) u65) ERROR_STRING_VALIDATION_FAILED)
    (asserts! (> updated-score u0) ERROR_NUMERIC_VALIDATION_FAILED)
    (asserts! (< updated-score u1000000000) ERROR_NUMERIC_VALIDATION_FAILED)
    (asserts! (> (len updated-marker) u0) ERROR_INVALID_PARAMETER)
    (asserts! (< (len updated-marker) u33) ERROR_INVALID_PARAMETER)
    (asserts! (> (len updated-metadata) u0) ERROR_STRING_VALIDATION_FAILED)
    (asserts! (< (len updated-metadata) u129) ERROR_STRING_VALIDATION_FAILED)
    (asserts! (validate-tag-collection updated-tags) ERROR_STRING_VALIDATION_FAILED)

    (map-set quantum-record-storage
      { record-identifier: record-identifier }
      (merge record-payload { 
        record-name: updated-name, 
        numeric-score: updated-score, 
        geographic-marker: updated-marker, 
        metadata-content: updated-metadata, 
        classification-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Public interface for record deletion
(define-public (remove-quantum-record (record-identifier uint))
  (let
    (
      (record-payload (unwrap! (map-get? quantum-record-storage { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (verify-record-existence record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get custodian-principal record-payload) tx-sender) ERROR_PERMISSION_DENIED)

    (map-delete quantum-record-storage { record-identifier: record-identifier })
    (ok true)
  )
)

;; Public interface for authorization grant
(define-public (authorize-principal (record-identifier uint) (target-principal principal))
  (let
    (
      (record-payload (unwrap! (map-get? quantum-record-storage { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (verify-record-existence record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (verify-custodianship record-identifier tx-sender) ERROR_PERMISSION_DENIED)
    (asserts! (not (is-eq target-principal tx-sender)) ERROR_AUTHENTICATION_REQUIRED)

    (map-set authorization-registry
      { record-identifier: record-identifier, authorized-principal: target-principal }
      { 
        access-granted: true,
        authorization-source: tx-sender,
        authorization-height: block-height
      }
    )
    (ok true)
  )
)

;; Public interface for authorization revocation
(define-public (revoke-principal-authorization (record-identifier uint) (target-principal principal))
  (let
    (
      (record-payload (unwrap! (map-get? quantum-record-storage { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
      (auth-payload (unwrap! (map-get? authorization-registry { record-identifier: record-identifier, authorized-principal: target-principal }) ERROR_PERMISSION_DENIED))
    )
    (asserts! (verify-record-existence record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (verify-custodianship record-identifier tx-sender) ERROR_PERMISSION_DENIED)
    (asserts! (not (is-eq target-principal tx-sender)) ERROR_AUTHENTICATION_REQUIRED)

    (map-delete authorization-registry { record-identifier: record-identifier, authorized-principal: target-principal })
    (if (verify-bookmark-status record-identifier target-principal)
      (map-delete bookmark-registry { user-principal: target-principal, record-identifier: record-identifier })
      true
    )
    (ok true)
  )
)

;; Read-only interface for authorization check
(define-read-only (query-authorization-status (record-identifier uint) (target-principal principal))
  (ok (verify-authorization record-identifier target-principal))
)

;; Public interface for custodianship transfer
(define-public (transfer-custodianship (record-identifier uint) (successor-principal principal))
  (let
    (
      (record-payload (unwrap! (map-get? quantum-record-storage { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (verify-record-existence record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (verify-custodianship record-identifier tx-sender) ERROR_PERMISSION_DENIED)
    (asserts! (not (is-eq successor-principal tx-sender)) ERROR_AUTHENTICATION_REQUIRED)
    (asserts! (validate-principal-address successor-principal) ERROR_PRINCIPAL_INVALID)

    (map-set quantum-record-storage
      { record-identifier: record-identifier }
      (merge record-payload { custodian-principal: successor-principal })
    )

    (map-set authorization-registry
      { record-identifier: record-identifier, authorized-principal: successor-principal }
      {
        access-granted: true,
        authorization-source: tx-sender,
        authorization-height: block-height
      }
    )
    (ok true)
  )
)

;; Public interface for bookmark creation
(define-public (create-bookmark (record-identifier uint))
  (let
    (
      (record-payload (unwrap! (map-get? quantum-record-storage { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (verify-record-existence record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (verify-authorization record-identifier tx-sender) ERROR_ACCESS_RESTRICTED)
    (asserts! (not (verify-bookmark-status record-identifier tx-sender)) ERROR_RESOURCE_EXISTS)

    (map-insert bookmark-registry
      { user-principal: tx-sender, record-identifier: record-identifier }
      {
        bookmark-height: block-height,
        modification-height: block-height
      }
    )
    (ok true)
  )
)

;; Public interface for bookmark removal
(define-public (remove-bookmark (record-identifier uint))
  (let
    (
      (record-payload (unwrap! (map-get? quantum-record-storage { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (verify-record-existence record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (verify-bookmark-status record-identifier tx-sender) ERROR_COLLECTION_EMPTY)

    (map-delete bookmark-registry { user-principal: tx-sender, record-identifier: record-identifier })
    (ok true)
  )
)

;; Read-only interface for bookmark status query
(define-read-only (query-bookmark-status (record-identifier uint))
  (ok (verify-bookmark-status record-identifier tx-sender))
)

;; Public interface for verification code execution
(define-public (execute-verified-operation (record-identifier uint) (verification-code uint) (operation-label (string-ascii 32)))
  (let
    (
      (record-payload (unwrap! (map-get? quantum-record-storage { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
      (auth-payload (unwrap! (map-get? authorization-registry { record-identifier: record-identifier, authorized-principal: tx-sender }) ERROR_ACCESS_RESTRICTED))
      (computed-hash (+ record-identifier block-height (get numeric-score record-payload)))
    )
    (asserts! (verify-record-existence record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (verify-authorization record-identifier tx-sender) ERROR_ACCESS_RESTRICTED)
    (asserts! (> (len operation-label) u0) ERROR_STRING_VALIDATION_FAILED)
    (asserts! (< (len operation-label) u33) ERROR_STRING_VALIDATION_FAILED)
    (asserts! (> verification-code u0) ERROR_AUTHENTICATION_REQUIRED)

    (asserts! (is-eq (mod computed-hash u1000) (mod verification-code u1000)) ERROR_AUTHENTICATION_REQUIRED)

    (map-set authorization-registry
      { record-identifier: record-identifier, authorized-principal: tx-sender }
      (merge auth-payload { authorization-height: block-height })
    )

    (ok computed-hash)
  )
)

;; Public interface for activity logging
(define-public (record-activity-log (record-identifier uint) (activity-category (string-ascii 32)) (activity-details (string-ascii 96)))
  (let
    (
      (record-payload (unwrap! (map-get? quantum-record-storage { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (verify-record-existence record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (verify-authorization record-identifier tx-sender) ERROR_ACCESS_RESTRICTED)
    (asserts! (> (len activity-category) u0) ERROR_STRING_VALIDATION_FAILED)
    (asserts! (< (len activity-category) u33) ERROR_STRING_VALIDATION_FAILED)
    (asserts! (> (len activity-details) u0) ERROR_STRING_VALIDATION_FAILED)
    (asserts! (< (len activity-details) u97) ERROR_STRING_VALIDATION_FAILED)

    (map-set authorization-registry
      { record-identifier: record-identifier, authorized-principal: tx-sender }
      { 
        access-granted: true,
        authorization-source: tx-sender,
        authorization-height: block-height
      }
    )

    (ok block-height)
  )
)

;; Public interface for integrity validation
(define-public (perform-integrity-check (record-identifier uint))
  (let
    (
      (record-payload (unwrap! (map-get? quantum-record-storage { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
      (custodian-auth (map-get? authorization-registry { record-identifier: record-identifier, authorized-principal: (get custodian-principal record-payload) }))
    )
    (asserts! (verify-record-existence record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (verify-custodianship record-identifier tx-sender) ERROR_PERMISSION_DENIED)

    (asserts! (is-some custodian-auth) ERROR_ACCESS_RESTRICTED)
    (asserts! (and (> (len (get record-name record-payload)) u0) (< (len (get record-name record-payload)) u65)) ERROR_STRING_VALIDATION_FAILED)
    (asserts! (and (> (get numeric-score record-payload) u0) (< (get numeric-score record-payload) u1000000000)) ERROR_NUMERIC_VALIDATION_FAILED)
    (asserts! (and (> (len (get geographic-marker record-payload)) u0) (< (len (get geographic-marker record-payload)) u33)) ERROR_INVALID_PARAMETER)
    (asserts! (and (> (len (get metadata-content record-payload)) u0) (< (len (get metadata-content record-payload)) u129)) ERROR_STRING_VALIDATION_FAILED)
    (asserts! (validate-tag-collection (get classification-tags record-payload)) ERROR_STRING_VALIDATION_FAILED)

    (ok true)
  )
)

;; Administrative interface for forced transfer
(define-public (admin-execute-transfer (record-identifier uint) (successor-principal principal) (justification (string-ascii 64)))
  (let
    (
      (record-payload (unwrap! (map-get? quantum-record-storage { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender SYSTEM_ADMIN) ERROR_PERMISSION_DENIED)
    (asserts! (verify-record-existence record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (validate-principal-address successor-principal) ERROR_PRINCIPAL_INVALID)
    (asserts! (> (len justification) u0) ERROR_STRING_VALIDATION_FAILED)
    (asserts! (< (len justification) u65) ERROR_STRING_VALIDATION_FAILED)
    (asserts! (not (is-eq successor-principal (get custodian-principal record-payload))) ERROR_AUTHENTICATION_REQUIRED)

    (map-set quantum-record-storage
      { record-identifier: record-identifier }
      (merge record-payload { custodian-principal: successor-principal })
    )

    (map-set authorization-registry
      { record-identifier: record-identifier, authorized-principal: successor-principal }
      {
        access-granted: true,
        authorization-source: SYSTEM_ADMIN,
        authorization-height: block-height
      }
    )
    (ok true)
  )
)

;; Public interface for authorization reset
(define-public (reset-authorization-structure (record-identifier uint))
  (let
    (
      (record-payload (unwrap! (map-get? quantum-record-storage { record-identifier: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (verify-record-existence record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (verify-custodianship record-identifier tx-sender) ERROR_PERMISSION_DENIED)

    (map-set authorization-registry
      { record-identifier: record-identifier, authorized-principal: tx-sender }
      { 
        access-granted: true,
        authorization-source: tx-sender,
        authorization-height: block-height
      }
    )
    (ok true)
  )
)

