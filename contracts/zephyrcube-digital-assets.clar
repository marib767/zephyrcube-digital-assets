;; ZephyrCube Digital Assets Management Protocol
;; Advanced asset tracking and permission control system

;; ========================================
;; CORE CONSTANTS AND ERROR CODES
;; ========================================

;; Primary controller established at contract deployment
(define-constant PRIME-CONTROLLER tx-sender)

;; System response codes for error handling scenarios
(define-constant ERR-AUTH-VERIFICATION-FAILED (err u305)) 
(define-constant ERR-TARGET-PRINCIPAL-INVALID (err u306))  
(define-constant ERR-ASSET-NOT-FOUND (err u301))
(define-constant ERR-ASSET-ALREADY-EXISTS (err u302))  
(define-constant ERR-LABEL-FORMAT-ERROR (err u303)) 
(define-constant ERR-SIZE-PARAMETER-INVALID (err u304)) 
(define-constant ERR-ADMIN-ONLY-OPERATION (err u307))    
(define-constant ERR-ACCESS-DENIED (err u308))  

;; ========================================
;; DATA STORAGE AND STATE MANAGEMENT
;; ========================================

;; Sequential identifier for tracking total registered assets
(define-data-var asset-sequence-tracker uint u0)

;; Access control matrix for asset permissions
(define-map access-control-grid
  { asset-reference: uint, requesting-principal: principal }
  { permission-granted: bool }
)

;; Primary repository for digital asset information and metadata
(define-map digital-assets-repository
  { asset-reference: uint }
  {
    asset-label: (string-ascii 64),            ;; Descriptive name identifier
    owner-principal: principal,                ;; Current owner of the asset
    size-metric: uint,                         ;; Size or dimensional data
    creation-block-height: uint,               ;; Block when initially registered
    descriptive-metadata: (string-ascii 128), ;; Extended description field
    classification-tags: (list 10 (string-ascii 32)) ;; Categorization labels
  }
)

;; Transaction history and modification tracking system
(define-map modification-history-log
  { asset-reference: uint, sequence-number: uint }
  {
    operation-type: (string-ascii 32),
    executor-principal: principal,
    execution-block: uint,
    previous-state: (string-ascii 128),
    updated-state: (string-ascii 128)
  }
)

;; Sequential counter for modification history entries
(define-data-var history-sequence-counter uint u0)

;; ========================================
;; INTERNAL VALIDATION AND UTILITY FUNCTIONS
;; ========================================

;; Validates format and length constraints for individual classification tags
(define-private (verify-tag-format (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)     ;; Tag must contain characters
    (< (len tag) u33)    ;; Tag must respect length limit
  )
)

;; Comprehensive validation for classification tag collections
(define-private (validate-tag-collection (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)                           ;; Collection must not be empty
    (<= (len tag-list) u10)                         ;; Collection must not exceed limit
    (is-eq (len (filter verify-tag-format tag-list)) (len tag-list))  ;; All tags must be valid
  )
)

;; String length validation with configurable boundaries
(define-private (validate-string-constraints (input-string (string-ascii 64)) (minimum-length uint) (maximum-length uint))
  (and 
    (>= (len input-string) minimum-length)
    (<= (len input-string) maximum-length)
  )
)

;; Verifies existence of asset in the repository
(define-private (asset-exists-check (asset-reference uint))
  (is-some (map-get? digital-assets-repository { asset-reference: asset-reference }))
)

;; Confirms ownership rights for specified asset and principal
(define-private (validate-ownership-rights (asset-reference uint) (owner-candidate principal))
  (match (map-get? digital-assets-repository { asset-reference: asset-reference })
    asset-data (is-eq (get owner-principal asset-data) owner-candidate)
    false
  )
)

;; Extracts size metric from asset repository entry
(define-private (retrieve-asset-size (asset-reference uint))
  (default-to u0 
    (get size-metric 
      (map-get? digital-assets-repository { asset-reference: asset-reference })
    )
  )
)

;; Increments asset counter and returns updated value for new registrations
(define-private (increment-asset-counter)
  (let ((current-value (var-get asset-sequence-tracker)))
    (var-set asset-sequence-tracker (+ current-value u1))
    (ok current-value)
  )
)

;; Processes individual permission assignments in batch operations
(define-private (execute-permission-assignment (target-principal principal) (operation-context { asset-reference: uint, permission-mode: bool, processed-count: uint }))
  (let
    (
      (asset-ref (get asset-reference operation-context))
      (grant-mode (get permission-mode operation-context))
    )
    (if grant-mode
      ;; Permission granting logic
      (begin
        (map-set access-control-grid
          { asset-reference: asset-ref, requesting-principal: target-principal }
          { permission-granted: true }
        )
        (merge operation-context { processed-count: (+ (get processed-count operation-context) u1) })
      )
      ;; Permission revocation logic
      (begin
        (map-delete access-control-grid { asset-reference: asset-ref, requesting-principal: target-principal })
        (merge operation-context { processed-count: (+ (get processed-count operation-context) u1) })
      )
    )
  )
)

;; ========================================
;; PUBLIC INTERFACE AND TRANSACTION FUNCTIONS
;; ========================================

;; Asset registration with comprehensive metadata storage
(define-public (register-new-asset (label (string-ascii 64)) (size-value uint) (metadata (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-id (+ (var-get asset-sequence-tracker) u1))
    )
    ;; Input validation battery
    (asserts! (and (> (len label) u0) (< (len label) u65)) ERR-LABEL-FORMAT-ERROR)
    (asserts! (and (> size-value u0) (< size-value u1000000000)) ERR-SIZE-PARAMETER-INVALID)
    (asserts! (and (> (len metadata) u0) (< (len metadata) u129)) ERR-LABEL-FORMAT-ERROR)
    (asserts! (validate-tag-collection tags) ERR-LABEL-FORMAT-ERROR)

    ;; Repository entry creation
    (map-insert digital-assets-repository
      { asset-reference: next-asset-id }
      {
        asset-label: label,
        owner-principal: tx-sender,
        size-metric: size-value,
        creation-block-height: block-height,
        descriptive-metadata: metadata,
        classification-tags: tags
      }
    )

    ;; Owner permission initialization
    (map-insert access-control-grid
      { asset-reference: next-asset-id, requesting-principal: tx-sender }
      { permission-granted: true }
    )

    ;; Counter update and return new identifier
    (var-set asset-sequence-tracker next-asset-id)
    (ok next-asset-id)
  )
)

;; Comprehensive asset metadata modification
(define-public (update-asset-properties (asset-reference uint) (new-label (string-ascii 64)) (new-size uint) (new-metadata (string-ascii 128)) (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (existing-asset (unwrap! (map-get? digital-assets-repository { asset-reference: asset-reference }) ERR-ASSET-NOT-FOUND))
    )
    ;; Security and format validation
    (asserts! (asset-exists-check asset-reference) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get owner-principal existing-asset) tx-sender) ERR-AUTH-VERIFICATION-FAILED)
    (asserts! (and (> (len new-label) u0) (< (len new-label) u65)) ERR-LABEL-FORMAT-ERROR)
    (asserts! (and (> new-size u0) (< new-size u1000000000)) ERR-SIZE-PARAMETER-INVALID)
    (asserts! (and (> (len new-metadata) u0) (< (len new-metadata) u129)) ERR-LABEL-FORMAT-ERROR)
    (asserts! (validate-tag-collection new-tags) ERR-LABEL-FORMAT-ERROR)

    ;; Repository update with merged data
    (map-set digital-assets-repository
      { asset-reference: asset-reference }
      (merge existing-asset { 
        asset-label: new-label, 
        size-metric: new-size, 
        descriptive-metadata: new-metadata, 
        classification-tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Asset removal from repository
(define-public (delete-asset-entry (asset-reference uint))
  (let
    (
      (target-asset (unwrap! (map-get? digital-assets-repository { asset-reference: asset-reference }) ERR-ASSET-NOT-FOUND))
    )
    ;; Ownership verification
    (asserts! (asset-exists-check asset-reference) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get owner-principal target-asset) tx-sender) ERR-AUTH-VERIFICATION-FAILED)

    ;; Repository cleanup
    (map-delete digital-assets-repository { asset-reference: asset-reference })
    (ok true)
  )
)

;; Ownership transfer between principals
(define-public (transfer-asset-ownership (asset-reference uint) (recipient-principal principal))
  (let
    (
      (target-asset (unwrap! (map-get? digital-assets-repository { asset-reference: asset-reference }) ERR-ASSET-NOT-FOUND))
    )
    ;; Transfer validation
    (asserts! (asset-exists-check asset-reference) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get owner-principal target-asset) tx-sender) ERR-AUTH-VERIFICATION-FAILED)

    ;; Ownership update in repository
    (map-set digital-assets-repository
      { asset-reference: asset-reference }
      (merge target-asset { owner-principal: recipient-principal })
    )
    (ok true)
  )
)

;; Permission granting for asset access
(define-public (grant-asset-access (asset-reference uint) (beneficiary principal))
  (let
    (
      (target-asset (unwrap! (map-get? digital-assets-repository { asset-reference: asset-reference }) ERR-ASSET-NOT-FOUND))
      (current-permission (map-get? access-control-grid { asset-reference: asset-reference, requesting-principal: beneficiary }))
    )
    ;; Access control validation
    (asserts! (asset-exists-check asset-reference) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get owner-principal target-asset) tx-sender) ERR-AUTH-VERIFICATION-FAILED)
    (asserts! (not (is-eq beneficiary tx-sender)) ERR-TARGET-PRINCIPAL-INVALID)
    (asserts! (is-none current-permission) ERR-ASSET-ALREADY-EXISTS)

    ;; Permission matrix update
    (map-insert access-control-grid
      { asset-reference: asset-reference, requesting-principal: beneficiary }
      { permission-granted: true }
    )
    (ok true)
  )
)

;; Batch permission management for multiple principals
(define-public (execute-batch-permission-update (asset-reference uint) (principal-list (list 20 principal)) (grant-permission bool))
  (let
    (
      (target-asset (unwrap! (map-get? digital-assets-repository { asset-reference: asset-reference }) ERR-ASSET-NOT-FOUND))
    )
    ;; Batch operation validation
    (asserts! (asset-exists-check asset-reference) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get owner-principal target-asset) tx-sender) ERR-AUTH-VERIFICATION-FAILED)
    (asserts! (> (len principal-list) u0) ERR-TARGET-PRINCIPAL-INVALID)
    (asserts! (<= (len principal-list) u20) ERR-TARGET-PRINCIPAL-INVALID)

    ;; Batch processing execution
    (fold execute-permission-assignment principal-list { asset-reference: asset-reference, permission-mode: grant-permission, processed-count: u0 })
    (ok true)
  )
)

;; Multi-parameter asset authenticity verification
(define-public (verify-asset-authenticity (asset-reference uint) (expected-owner principal) (expected-size uint))
  (let
    (
      (target-asset (unwrap! (map-get? digital-assets-repository { asset-reference: asset-reference }) ERR-ASSET-NOT-FOUND))
      (actual-owner (get owner-principal target-asset))
      (actual-size (get size-metric target-asset))
      (creation-block (get creation-block-height target-asset))
      (access-exists (is-some (map-get? access-control-grid { asset-reference: asset-reference, requesting-principal: tx-sender })))
    )
    ;; Multi-layer authenticity verification
    (asserts! (asset-exists-check asset-reference) ERR-ASSET-NOT-FOUND)
    (asserts! (or access-exists (is-eq tx-sender actual-owner)) ERR-ACCESS-DENIED)
    (asserts! (is-eq actual-owner expected-owner) ERR-AUTH-VERIFICATION-FAILED)
    (asserts! (is-eq actual-size expected-size) ERR-SIZE-PARAMETER-INVALID)
    (asserts! (> creation-block u0) ERR-ASSET-NOT-FOUND)

    ;; Comprehensive verification response
    (ok {
      verified: true,
      creation-block-height: creation-block,
      current-block: block-height,
      block-age: (- block-height creation-block)
    })
  )
)

;; Historical modification tracking and logging
(define-public (log-asset-modification (asset-reference uint) (operation-description (string-ascii 32)) (old-value (string-ascii 128)) (updated-value (string-ascii 128)))
  (let
    (
      (target-asset (unwrap! (map-get? digital-assets-repository { asset-reference: asset-reference }) ERR-ASSET-NOT-FOUND))
      (next-sequence (+ (var-get history-sequence-counter) u1))
      (owner-check (is-eq tx-sender (get owner-principal target-asset)))
      (admin-check (is-eq tx-sender PRIME-CONTROLLER))
    )
    ;; Logging authorization verification
    (asserts! (asset-exists-check asset-reference) ERR-ASSET-NOT-FOUND)
    (asserts! (or owner-check admin-check) ERR-AUTH-VERIFICATION-FAILED)
    (asserts! (and (> (len operation-description) u0) (<= (len operation-description) u32)) ERR-LABEL-FORMAT-ERROR)
    (asserts! (<= (len old-value) u128) ERR-LABEL-FORMAT-ERROR)
    (asserts! (<= (len updated-value) u128) ERR-LABEL-FORMAT-ERROR)

    ;; History log entry creation
    (map-insert modification-history-log
      { asset-reference: asset-reference, sequence-number: next-sequence }
      {
        operation-type: operation-description,
        executor-principal: tx-sender,
        execution-block: block-height,
        previous-state: old-value,
        updated-state: updated-value
      }
    )

    ;; Sequence counter advancement
    (var-set history-sequence-counter next-sequence)
    (ok next-sequence)
  )
)

;; ========================================
;; READ-ONLY QUERY AND VALIDATION FUNCTIONS
;; ========================================

;; Metadata retrieval for specified asset
(define-public (retrieve-asset-metadata (asset-reference uint))
  (let
    (
      (target-asset (unwrap! (map-get? digital-assets-repository { asset-reference: asset-reference }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get descriptive-metadata target-asset))
  )
)

;; Access permission verification for principals
(define-public (check-access-permissions (asset-reference uint) (requesting-principal principal))
  (let
    (
      (permission-entry (map-get? access-control-grid { asset-reference: asset-reference, requesting-principal: requesting-principal }))
    )
    (ok (is-some permission-entry))
  )
)

;; Classification tag count for assets
(define-public (count-asset-tags (asset-reference uint))
  (let
    (
      (target-asset (unwrap! (map-get? digital-assets-repository { asset-reference: asset-reference }) ERR-ASSET-NOT-FOUND))
    )
    (ok (len (get classification-tags target-asset)))
  )
)

;; Label format validation utility
(define-public (validate-label-format (label (string-ascii 64)))
  (ok (and (> (len label) u0) (<= (len label) u64)))
)

;; Historical modification log retrieval
(define-read-only (retrieve-modification-log (asset-reference uint) (sequence-number uint))
  (map-get? modification-history-log { asset-reference: asset-reference, sequence-number: sequence-number })
)

