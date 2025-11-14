;; descendant-instruction-chain - Next-generation directive system

;; ========================================
;; DATA MAPS
;; ========================================

;; Primary archive storage structure
(define-map legacy-archive-entries
  { asset-identifier: uint }
  {
    asset-title: (string-ascii 64),
    custodian: principal,
    valuation-amount: uint,
    registration-height: uint,
    region-identifier: (string-ascii 32),
    annotation-data: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Custodian preference tracking structure
(define-map custodian-markers
  { custodian: principal, asset-identifier: uint }
  {
    marker-height: uint,
    marker-modified: uint
  }
)

;; Visibility control structure
(define-map visibility-grants
  { asset-identifier: uint, observer: principal }
  { 
    access-enabled: bool,
    authorized-by: principal,
    authorization-height: uint
  }
)

;; ========================================
;; ERROR CODE DEFINITIONS
;; ========================================
(define-constant ERR_ASSET_MISSING (err u301))
(define-constant ERR_ASSET_DUPLICATE (err u302))
(define-constant ERR_TITLE_FORMAT (err u303))
(define-constant ERR_VALUE_BOUNDS (err u304))
(define-constant ERR_ACCESS_DENIED (err u305))
(define-constant ERR_REGION_FORMAT (err u306))
(define-constant ERR_SERVICE_UNAVAILABLE (err u307))
(define-constant ERR_VISIBILITY_RESTRICTED (err u308))
(define-constant ERR_CREDENTIAL_FAILURE (err u309))
(define-constant ERR_PRINCIPAL_FORMAT (err u310))
(define-constant ERR_MARKER_DUPLICATE (err u311))
(define-constant ERR_MARKER_ABSENT (err u312))

;; ========================================
;; ADMINISTRATIVE CONSTANTS
;; ========================================
(define-constant PROTOCOL_ADMINISTRATOR tx-sender)

;; ========================================
;; STATE VARIABLES
;; ========================================
(define-data-var asset-sequence-counter uint u0)

;; ========================================
;; PUBLIC ARCHIVE FUNCTIONS
;; ========================================

;; Register new legacy archive entry
(define-public (register-legacy-entry (title (string-ascii 64)) (valuation uint) (region (string-ascii 32)) 
                                       (annotations (string-ascii 128)) (classifications (list 10 (string-ascii 32))))
  (let
    (
      (next-identifier (+ (var-get asset-sequence-counter) u1))
    )
    (asserts! (> (len title) u0) ERR_TITLE_FORMAT)
    (asserts! (< (len title) u65) ERR_TITLE_FORMAT)
    (asserts! (validate-valuation-bounds valuation) ERR_VALUE_BOUNDS)
    (asserts! (> (len region) u0) ERR_REGION_FORMAT)
    (asserts! (< (len region) u33) ERR_REGION_FORMAT)
    (asserts! (> (len annotations) u0) ERR_TITLE_FORMAT)
    (asserts! (< (len annotations) u129) ERR_TITLE_FORMAT)
    (asserts! (validate-classification-list classifications) ERR_TITLE_FORMAT)

    (map-insert legacy-archive-entries
      { asset-identifier: next-identifier }
      {
        asset-title: title,
        custodian: tx-sender,
        valuation-amount: valuation,
        registration-height: block-height,
        region-identifier: region,
        annotation-data: annotations,
        classification-tags: classifications
      }
    )

    (map-insert visibility-grants
      { asset-identifier: next-identifier, observer: tx-sender }
      { 
        access-enabled: true,
        authorized-by: tx-sender,
        authorization-height: block-height
      }
    )

    (var-set asset-sequence-counter next-identifier)
    (ok next-identifier)
  )
)

;; ========================================
;; ARCHIVE MODIFICATION FUNCTIONS
;; ========================================

;; Modify existing legacy archive entry
(define-public (modify-legacy-entry (identifier uint) (title (string-ascii 64)) (valuation uint) 
                                       (region (string-ascii 32)) (annotations (string-ascii 128)) 
                                       (classifications (list 10 (string-ascii 32))))
  (let
    (
      (existing-entry (unwrap! (map-get? legacy-archive-entries { asset-identifier: identifier }) ERR_ASSET_MISSING))
    )
    (asserts! (asset-exists-check identifier) ERR_ASSET_MISSING)
    (asserts! (is-eq (get custodian existing-entry) tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len title) u0) ERR_TITLE_FORMAT)
    (asserts! (< (len title) u65) ERR_TITLE_FORMAT)
    (asserts! (validate-valuation-bounds valuation) ERR_VALUE_BOUNDS)
    (asserts! (> (len region) u0) ERR_REGION_FORMAT)
    (asserts! (< (len region) u33) ERR_REGION_FORMAT)
    (asserts! (> (len annotations) u0) ERR_TITLE_FORMAT)
    (asserts! (< (len annotations) u129) ERR_TITLE_FORMAT)
    (asserts! (validate-classification-list classifications) ERR_TITLE_FORMAT)

    (map-set legacy-archive-entries
      { asset-identifier: identifier }
      (merge existing-entry { 
        asset-title: title, 
        valuation-amount: valuation, 
        region-identifier: region, 
        annotation-data: annotations, 
        classification-tags: classifications 
      })
    )
    (ok true)
  )
)

;; ========================================
;; CUSTODIAN TRANSFER FUNCTIONS
;; ========================================

;; Transfer custodianship to different principal
(define-public (transfer-custodianship (identifier uint) (recipient principal))
  (let
    (
      (existing-entry (unwrap! (map-get? legacy-archive-entries { asset-identifier: identifier }) ERR_ASSET_MISSING))
    )
    (asserts! (asset-exists-check identifier) ERR_ASSET_MISSING)
    (asserts! (verify-custodian-ownership identifier tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-eq recipient tx-sender)) ERR_CREDENTIAL_FAILURE)
    (asserts! (validate-principal-format recipient) ERR_PRINCIPAL_FORMAT)

    (map-set legacy-archive-entries
      { asset-identifier: identifier }
      (merge existing-entry { custodian: recipient })
    )

    (map-set visibility-grants
      { asset-identifier: identifier, observer: recipient }
      {
        access-enabled: true,
        authorized-by: tx-sender,
        authorization-height: block-height
      }
    )
    (ok true)
  )
)

;; Administrative custodianship reassignment protocol
(define-public (administrator-custodian-reassignment (identifier uint) (recipient principal) (rationale (string-ascii 64)))
  (let
    (
      (existing-entry (unwrap! (map-get? legacy-archive-entries { asset-identifier: identifier }) ERR_ASSET_MISSING))
    )
    (asserts! (is-eq tx-sender PROTOCOL_ADMINISTRATOR) ERR_ACCESS_DENIED)
    (asserts! (asset-exists-check identifier) ERR_ASSET_MISSING)
    (asserts! (validate-principal-format recipient) ERR_PRINCIPAL_FORMAT)
    (asserts! (> (len rationale) u0) ERR_TITLE_FORMAT)
    (asserts! (< (len rationale) u65) ERR_TITLE_FORMAT)
    (asserts! (not (is-eq recipient (get custodian existing-entry))) ERR_CREDENTIAL_FAILURE)

    (map-set legacy-archive-entries
      { asset-identifier: identifier }
      (merge existing-entry { custodian: recipient })
    )

    (map-set visibility-grants
      { asset-identifier: identifier, observer: recipient }
      {
        access-enabled: true,
        authorized-by: PROTOCOL_ADMINISTRATOR,
        authorization-height: block-height
      }
    )
    (ok true)
  )
)


;; ========================================
;; PRIVATE VALIDATION HELPERS
;; ========================================

;; Verify valuation within acceptable bounds
(define-private (validate-valuation-bounds (amount uint))
  (and (> amount u0) (< amount u1000000000))
)

;; Verify asset existence in storage
(define-private (asset-exists-check (identifier uint))
  (is-some (map-get? legacy-archive-entries { asset-identifier: identifier }))
)

;; Verify custodian ownership of asset
(define-private (verify-custodian-ownership (identifier uint) (caller principal))
  (match (map-get? legacy-archive-entries { asset-identifier: identifier })
    archive-entry (is-eq (get custodian archive-entry) caller)
    false
  )
)

;; Validate principal address format
(define-private (validate-principal-format (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; Verify observer visibility rights
(define-private (verify-visibility-rights (identifier uint) (observer principal))
  (match (map-get? visibility-grants { asset-identifier: identifier, observer: observer })
    grant-entry (get access-enabled grant-entry)
    false
  )
)

;; Verify marker existence for custodian
(define-private (verify-marker-existence (identifier uint) (custodian principal))
  (is-some (map-get? custodian-markers { custodian: custodian, asset-identifier: identifier }))
)

;; Extract valuation from asset entry
(define-private (extract-asset-valuation (identifier uint))
  (default-to u0 
    (get valuation-amount 
      (map-get? legacy-archive-entries { asset-identifier: identifier })
    )
  )
)

;; ========================================
;; CLASSIFICATION TAG VALIDATION
;; ========================================

;; Validate single classification tag
(define-private (validate-single-tag (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validate complete classification list
(define-private (validate-classification-list (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter validate-single-tag tag-collection)) (len tag-collection))
  )
)

;; ========================================
;; VISIBILITY PERMISSION FUNCTIONS
;; ========================================

;; Authorize visibility access to observer
(define-public (authorize-visibility-access (identifier uint) (observer principal))
  (let
    (
      (existing-entry (unwrap! (map-get? legacy-archive-entries { asset-identifier: identifier }) ERR_ASSET_MISSING))
    )
    (asserts! (asset-exists-check identifier) ERR_ASSET_MISSING)
    (asserts! (verify-custodian-ownership identifier tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-eq observer tx-sender)) ERR_CREDENTIAL_FAILURE)

    (map-set visibility-grants
      { asset-identifier: identifier, observer: observer }
      { 
        access-enabled: true,
        authorized-by: tx-sender,
        authorization-height: block-height
      }
    )
    (ok true)
  )
)

;; Revoke visibility access from observer
(define-public (revoke-visibility-access (identifier uint) (observer principal))
  (let
    (
      (existing-entry (unwrap! (map-get? legacy-archive-entries { asset-identifier: identifier }) ERR_ASSET_MISSING))
      (grant-entry (unwrap! (map-get? visibility-grants { asset-identifier: identifier, observer: observer }) ERR_ACCESS_DENIED))
    )
    (asserts! (asset-exists-check identifier) ERR_ASSET_MISSING)
    (asserts! (verify-custodian-ownership identifier tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-eq observer tx-sender)) ERR_CREDENTIAL_FAILURE)

    (map-delete visibility-grants { asset-identifier: identifier, observer: observer })

    (if (verify-marker-existence identifier observer)
      (map-delete custodian-markers { custodian: observer, asset-identifier: identifier })
      true
    )
    (ok true)
  )
)

;; ========================================
;; MARKER MANAGEMENT FUNCTIONS
;; ========================================

;; Create preference marker for asset
(define-public (create-preference-marker (identifier uint))
  (let
    (
      (existing-entry (unwrap! (map-get? legacy-archive-entries { asset-identifier: identifier }) ERR_ASSET_MISSING))
    )
    (asserts! (asset-exists-check identifier) ERR_ASSET_MISSING)
    (asserts! (verify-visibility-rights identifier tx-sender) ERR_VISIBILITY_RESTRICTED)
    (asserts! (not (verify-marker-existence identifier tx-sender)) ERR_MARKER_DUPLICATE)

    (map-insert custodian-markers
      { custodian: tx-sender, asset-identifier: identifier }
      {
        marker-height: block-height,
        marker-modified: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; SECURITY VERIFICATION FUNCTIONS
;; ========================================

;; Execute secure operation verification protocol
(define-public (execute-verification-protocol (identifier uint) (credential uint) (operation-type (string-ascii 32)))
  (let
    (
      (existing-entry (unwrap! (map-get? legacy-archive-entries { asset-identifier: identifier }) ERR_ASSET_MISSING))
      (grant-entry (unwrap! (map-get? visibility-grants { asset-identifier: identifier, observer: tx-sender }) ERR_VISIBILITY_RESTRICTED))
      (computed-hash (+ identifier block-height (get valuation-amount existing-entry)))
    )
    (asserts! (asset-exists-check identifier) ERR_ASSET_MISSING)
    (asserts! (verify-visibility-rights identifier tx-sender) ERR_VISIBILITY_RESTRICTED)
    (asserts! (> (len operation-type) u0) ERR_TITLE_FORMAT)
    (asserts! (< (len operation-type) u33) ERR_TITLE_FORMAT)
    (asserts! (> credential u0) ERR_CREDENTIAL_FAILURE)

    (asserts! (is-eq (mod computed-hash u1000) (mod credential u1000)) ERR_CREDENTIAL_FAILURE)

    (map-set visibility-grants
      { asset-identifier: identifier, observer: tx-sender }
      (merge grant-entry { authorization-height: block-height })
    )

    (ok computed-hash)
  )
)

;; Generate compliance audit record
(define-public (generate-compliance-record (identifier uint) (activity-type (string-ascii 32)) (activity-context (string-ascii 96)))
  (let
    (
      (existing-entry (unwrap! (map-get? legacy-archive-entries { asset-identifier: identifier }) ERR_ASSET_MISSING))
    )
    (asserts! (asset-exists-check identifier) ERR_ASSET_MISSING)
    (asserts! (verify-visibility-rights identifier tx-sender) ERR_VISIBILITY_RESTRICTED)
    (asserts! (> (len activity-type) u0) ERR_TITLE_FORMAT)
    (asserts! (< (len activity-type) u33) ERR_TITLE_FORMAT)
    (asserts! (> (len activity-context) u0) ERR_TITLE_FORMAT)
    (asserts! (< (len activity-context) u97) ERR_TITLE_FORMAT)

    (map-set visibility-grants
      { asset-identifier: identifier, observer: tx-sender }
      { 
        access-enabled: true,
        authorized-by: tx-sender,
        authorization-height: block-height
      }
    )

    (ok block-height)
  )
)

;; Perform comprehensive integrity validation
(define-public (perform-integrity-validation (identifier uint))
  (let
    (
      (existing-entry (unwrap! (map-get? legacy-archive-entries { asset-identifier: identifier }) ERR_ASSET_MISSING))
      (custodian-grant (map-get? visibility-grants { asset-identifier: identifier, observer: (get custodian existing-entry) }))
    )
    (asserts! (asset-exists-check identifier) ERR_ASSET_MISSING)
    (asserts! (verify-custodian-ownership identifier tx-sender) ERR_ACCESS_DENIED)

    (asserts! (is-some custodian-grant) ERR_VISIBILITY_RESTRICTED)
    (asserts! (and (> (len (get asset-title existing-entry)) u0) (< (len (get asset-title existing-entry)) u65)) ERR_TITLE_FORMAT)
    (asserts! (validate-valuation-bounds (get valuation-amount existing-entry)) ERR_VALUE_BOUNDS)
    (asserts! (and (> (len (get region-identifier existing-entry)) u0) (< (len (get region-identifier existing-entry)) u33)) ERR_REGION_FORMAT)
    (asserts! (and (> (len (get annotation-data existing-entry)) u0) (< (len (get annotation-data existing-entry)) u129)) ERR_TITLE_FORMAT)
    (asserts! (validate-classification-list (get classification-tags existing-entry)) ERR_TITLE_FORMAT)

    (ok true)
  )
)


