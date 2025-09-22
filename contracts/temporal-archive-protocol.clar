;; Temporal-Inventory-Bridge

;; System response codes for operational feedback
(define-constant INSUFFICIENT_PRIVILEGES (err u400))
(define-constant ARCHIVE_NOT_FOUND (err u401))
(define-constant DUPLICATE_ARCHIVE_ID (err u402))
(define-constant INVALID_METADATA_FORMAT (err u403))
(define-constant PARAMETER_OUT_OF_BOUNDS (err u404))
(define-constant AUTHORIZATION_MISMATCH (err u405))
(define-constant ADMIN_ACCESS_REQUIRED (err u406))
(define-constant ACCESS_VIOLATION (err u407))

;; Primary administrator with full system control
(define-constant protocol-administrator tx-sender)

;; Global counter for tracking total archives
(define-data-var total-archive-entries uint u0)

;; Permission mapping for user access control per archive
(define-map user-permissions-registry
  { entry-id: uint, user-address: principal }
  { has-read-access: bool }
)

;; Core archive data storage structure
(define-map lumina-archive-storage
  { entry-id: uint }
  {
    document-title: (string-ascii 64),
    creator-address: principal,
    data-size-bytes: uint,
    creation-timestamp: uint,
    descriptive-metadata: (string-ascii 128),
    category-labels: (list 10 (string-ascii 32))
  }
)

;; Internal helper functions for validation and verification

;; Checks if archive entry exists in the system
(define-private (does-entry-exist (entry-id uint))
  (is-some (map-get? lumina-archive-storage { entry-id: entry-id }))
)

;; Validates creator ownership of specific archive
(define-private (is-valid-creator (entry-id uint) (caller-address principal))
  (match (map-get? lumina-archive-storage { entry-id: entry-id })
    archive-info (is-eq (get creator-address archive-info) caller-address)
    false
  )
)

;; Retrieves data size for specified archive entry
(define-private (get-archive-data-size (entry-id uint))
  (default-to u0
    (get data-size-bytes
      (map-get? lumina-archive-storage { entry-id: entry-id })
    )
  )
)

;; Validates individual category label format
(define-private (is-label-valid (category-label (string-ascii 32)))
  (and 
    (> (len category-label) u0)
    (< (len category-label) u33)
  )
)

;; Validates complete category label collection
(define-private (validate-category-collection (label-list (list 10 (string-ascii 32))))
  (and
    (> (len label-list) u0)
    (<= (len label-list) u10)
    (is-eq (len (filter is-label-valid label-list)) (len label-list))
  )
)

;; Public interface functions for external interactions

;; Creates new archive entry with comprehensive validation
(define-public (create-archive-entry 
  (document-title (string-ascii 64))
  (data-size-bytes uint)
  (descriptive-metadata (string-ascii 128))
  (category-labels (list 10 (string-ascii 32)))
)
  (let
    (
      (new-entry-id (+ (var-get total-archive-entries) u1))
    )
    ;; Input validation checks
    (asserts! (> (len document-title) u0) PARAMETER_OUT_OF_BOUNDS)
    (asserts! (< (len document-title) u65) PARAMETER_OUT_OF_BOUNDS)
    (asserts! (> data-size-bytes u0) INVALID_METADATA_FORMAT)
    (asserts! (< data-size-bytes u1000000000) INVALID_METADATA_FORMAT)
    (asserts! (> (len descriptive-metadata) u0) PARAMETER_OUT_OF_BOUNDS)
    (asserts! (< (len descriptive-metadata) u129) PARAMETER_OUT_OF_BOUNDS)
    (asserts! (validate-category-collection category-labels) INVALID_METADATA_FORMAT)

    ;; Store archive data in main repository
    (map-insert lumina-archive-storage
      { entry-id: new-entry-id }
      {
        document-title: document-title,
        creator-address: tx-sender,
        data-size-bytes: data-size-bytes,
        creation-timestamp: block-height,
        descriptive-metadata: descriptive-metadata,
        category-labels: category-labels
      }
    )

    ;; Grant initial access permissions to creator
    (map-insert user-permissions-registry
      { entry-id: new-entry-id, user-address: tx-sender }
      { has-read-access: true }
    )

    ;; Update global archive counter
    (var-set total-archive-entries new-entry-id)
    (ok new-entry-id)
  )
)

;; Updates existing archive metadata with validation
(define-public (modify-archive-metadata 
  (entry-id uint)
  (updated-title (string-ascii 64))
  (updated-size uint)
  (updated-metadata (string-ascii 128))
  (updated-categories (list 10 (string-ascii 32)))
)
  (let
    (
      (current-archive (unwrap! (map-get? lumina-archive-storage { entry-id: entry-id }) ARCHIVE_NOT_FOUND))
    )
    ;; Permission and existence validation
    (asserts! (does-entry-exist entry-id) ARCHIVE_NOT_FOUND)
    (asserts! (is-eq (get creator-address current-archive) tx-sender) INSUFFICIENT_PRIVILEGES)
    (asserts! (> (len updated-title) u0) PARAMETER_OUT_OF_BOUNDS)
    (asserts! (< (len updated-title) u65) PARAMETER_OUT_OF_BOUNDS)
    (asserts! (> updated-size u0) INVALID_METADATA_FORMAT)
    (asserts! (< updated-size u1000000000) INVALID_METADATA_FORMAT)
    (asserts! (> (len updated-metadata) u0) PARAMETER_OUT_OF_BOUNDS)
    (asserts! (< (len updated-metadata) u129) PARAMETER_OUT_OF_BOUNDS)
    (asserts! (validate-category-collection updated-categories) INVALID_METADATA_FORMAT)

    ;; Apply updates to archive record
    (map-set lumina-archive-storage
      { entry-id: entry-id }
      (merge current-archive { 
        document-title: updated-title, 
        data-size-bytes: updated-size, 
        descriptive-metadata: updated-metadata, 
        category-labels: updated-categories 
      })
    )
    (ok true)
  )
)

;; Transfers archive ownership to different user
(define-public (transfer-archive-ownership (entry-id uint) (new-owner-address principal))
  (let
    (
      (archive-record (unwrap! (map-get? lumina-archive-storage { entry-id: entry-id }) ARCHIVE_NOT_FOUND))
    )
    ;; Ownership verification and existence check
    (asserts! (does-entry-exist entry-id) ARCHIVE_NOT_FOUND)
    (asserts! (is-eq (get creator-address archive-record) tx-sender) INSUFFICIENT_PRIVILEGES)

    ;; Update ownership record in storage
    (map-set lumina-archive-storage
      { entry-id: entry-id }
      (merge archive-record { creator-address: new-owner-address })
    )
    (ok true)
  )
)

;; Retrieves category labels for specified archive
(define-public (get-archive-categories (entry-id uint))
  (let
    (
      (archive-record (unwrap! (map-get? lumina-archive-storage { entry-id: entry-id }) ARCHIVE_NOT_FOUND))
    )
    (ok (get category-labels archive-record))
  )
)

;; Returns creator address for given archive entry
(define-public (get-archive-creator (entry-id uint))
  (let
    (
      (archive-record (unwrap! (map-get? lumina-archive-storage { entry-id: entry-id }) ARCHIVE_NOT_FOUND))
    )
    (ok (get creator-address archive-record))
  )
)

;; Provides creation timestamp for archive entry
(define-public (get-creation-timestamp (entry-id uint))
  (let
    (
      (archive-record (unwrap! (map-get? lumina-archive-storage { entry-id: entry-id }) ARCHIVE_NOT_FOUND))
    )
    (ok (get creation-timestamp archive-record))
  )
)

;; Returns current total number of archived entries
(define-public (get-total-archive-count)
  (ok (var-get total-archive-entries))
)

;; Provides data size information for archive entry
(define-public (get-entry-data-size (entry-id uint))
  (let
    (
      (archive-record (unwrap! (map-get? lumina-archive-storage { entry-id: entry-id }) ARCHIVE_NOT_FOUND))
    )
    (ok (get data-size-bytes archive-record))
  )
)

;; Returns descriptive metadata for specified archive
(define-public (get-archive-description (entry-id uint))
  (let
    (
      (archive-record (unwrap! (map-get? lumina-archive-storage { entry-id: entry-id }) ARCHIVE_NOT_FOUND))
    )
    (ok (get descriptive-metadata archive-record))
  )
)

;; Verifies user access permissions for archive entry
(define-public (check-user-access-rights (entry-id uint) (target-user principal))
  (let
    (
      (permission-record (unwrap! (map-get? user-permissions-registry { entry-id: entry-id, user-address: target-user }) ACCESS_VIOLATION))
    )
    (ok (get has-read-access permission-record))
  )
)

;; Grants read access to specified user for archive
(define-public (authorize-user-access (entry-id uint) (authorized-user principal))
  (let
    (
      (archive-record (unwrap! (map-get? lumina-archive-storage { entry-id: entry-id }) ARCHIVE_NOT_FOUND))
    )
    ;; Validate creator permissions and entry existence
    (asserts! (does-entry-exist entry-id) ARCHIVE_NOT_FOUND)
    (asserts! (is-eq (get creator-address archive-record) tx-sender) INSUFFICIENT_PRIVILEGES)

    (ok true)
  )
)

;; Removes user access permissions for archive entry
(define-public (revoke-user-access (entry-id uint) (target-user principal))
  (let
    (
      (archive-record (unwrap! (map-get? lumina-archive-storage { entry-id: entry-id }) ARCHIVE_NOT_FOUND))
    )
    ;; Permission validation and safety checks
    (asserts! (does-entry-exist entry-id) ARCHIVE_NOT_FOUND)
    (asserts! (is-eq (get creator-address archive-record) tx-sender) INSUFFICIENT_PRIVILEGES)
    (asserts! (not (is-eq target-user (get creator-address archive-record))) ACCESS_VIOLATION)

    ;; Update permission status to revoke access
    (map-set user-permissions-registry
      { entry-id: entry-id, user-address: target-user }
      { has-read-access: false }
    )
    (ok true)
  )
)


