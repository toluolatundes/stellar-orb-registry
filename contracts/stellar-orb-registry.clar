;; stellar-orb-manifest
;; Implements comprehensive access control and artifact lifecycle management
;; Features dynamic permission matrices and secure ownership transfers

;; -----------------------------
;; System Configuration Constants
;; -----------------------------

;; Primary system controller established at contract initialization
(define-constant NEXUS-CONTROLLER tx-sender)

;; Operation result codes for comprehensive error handling
(define-constant ERR-MALFORMED-IDENTIFIER (err u303))
(define-constant ERR-INVALID-PROPERTIES (err u304))
(define-constant ERR-UNAUTHORIZED-ACTION (err u305))
(define-constant ERR-TARGET-MISMATCH (err u306))
(define-constant ERR-CONTROLLER-ONLY (err u307))
(define-constant ERR-SECURITY-BREACH (err u308))
(define-constant ERR-ARTIFACT-MISSING (err u301))
(define-constant ERR-DUPLICATE-ARTIFACT (err u302))

;; -----------------------------
;; Global State Variables
;; -----------------------------

;; Master counter for tracking total registered artifacts
(define-data-var nexus-registry-total uint u0)

;; -----------------------------
;; Data Storage Mappings
;; -----------------------------

;; Core artifact registry with comprehensive metadata storage
(define-map quantum-artifact-registry
  { artifact-id: uint }
  {
    identifier: (string-ascii 64),
    creator: principal,
    quantum-level: uint,
    creation-block: uint,
    metadata: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for artifact visibility permissions
(define-map nexus-access-control
  { artifact-id: uint, accessor: principal }
  { access-granted: bool }
)

;; -----------------------------
;; Internal Validation Logic
;; -----------------------------

;; Verify if caller is the original creator of specified artifact
(define-private (confirm-artifact-creator? (artifact-id uint) (creator principal))
  (match (map-get? quantum-artifact-registry { artifact-id: artifact-id })
    registry-record (is-eq (get creator registry-record) creator)
    false
  )
)

;; Retrieve quantum-level property for specified artifact
(define-private (get-quantum-level (artifact-id uint))
  (default-to u0 
    (get quantum-level 
      (map-get? quantum-artifact-registry { artifact-id: artifact-id })
    )
  )
)

;; Validate individual classification tag format and constraints
(define-private (validate-single-tag? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Comprehensive validation for classification tag collections
(define-private (validate-tag-collection? (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-single-tag? tags)) (len tags))
  )
)

;; String length validation with configurable boundaries
(define-private (validate-string-boundaries (text (string-ascii 64)) (min-length uint) (max-length uint))
  (and 
    (>= (len text) min-length)
    (<= (len text) max-length)
  )
)

;; Safe increment operation for registry counter
(define-private (advance-registry-counter)
  (let ((current-count (var-get nexus-registry-total)))
    (var-set nexus-registry-total (+ current-count u1))
    (ok current-count)
  )
)

;; Check existence of artifact in registry
(define-private (artifact-exists? (artifact-id uint))
  (is-some (map-get? quantum-artifact-registry { artifact-id: artifact-id }))
)

;; -----------------------------
;; Public Interface Functions
;; -----------------------------

;; Validate identifier string format according to protocol standards
(define-public (validate-identifier-format (identifier (string-ascii 64)))
  (ok (and (> (len identifier) u0) (<= (len identifier) u64)))
)

;; Transfer artifact ownership to designated recipient
(define-public (transfer-artifact-ownership (artifact-id uint) (new-creator principal))
  (let
    (
      (registry-record (unwrap! (map-get? quantum-artifact-registry { artifact-id: artifact-id }) ERR-ARTIFACT-MISSING))
    )
    ;; Verify artifact exists in registry
    (asserts! (artifact-exists? artifact-id) ERR-ARTIFACT-MISSING)
    ;; Confirm caller is current owner
    (asserts! (is-eq (get creator registry-record) tx-sender) ERR-UNAUTHORIZED-ACTION)

    ;; Execute ownership transfer
    (map-set quantum-artifact-registry
      { artifact-id: artifact-id }
      (merge registry-record { creator: new-creator })
    )
    (ok true)
  )
)

;; Retrieve comprehensive artifact metadata information
(define-public (get-artifact-metadata (artifact-id uint))
  (let
    (
      (registry-record (unwrap! (map-get? quantum-artifact-registry { artifact-id: artifact-id }) ERR-ARTIFACT-MISSING))
    )
    (ok (get metadata registry-record))
  )
)

;; Verify accessor permissions for specified artifact
(define-public (check-access-permissions (artifact-id uint) (accessor principal))
  (let
    (
      (access-record (map-get? nexus-access-control { artifact-id: artifact-id, accessor: accessor }))
    )
    (ok (is-some access-record))
  )
)

;; Calculate total classification tags for artifact
(define-public (calculate-tag-count (artifact-id uint))
  (let
    (
      (registry-record (unwrap! (map-get? quantum-artifact-registry { artifact-id: artifact-id }) ERR-ARTIFACT-MISSING))
    )
    (ok (len (get classification-tags registry-record)))
  )
)

;; Register new quantum artifact in the nexus registry
(define-public (register-quantum-artifact (identifier (string-ascii 64)) (quantum-level uint) (metadata (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-artifact-id (+ (var-get nexus-registry-total) u1))
    )
    ;; Comprehensive input validation
    (asserts! (and (> (len identifier) u0) (< (len identifier) u65)) ERR-MALFORMED-IDENTIFIER)
    (asserts! (and (> quantum-level u0) (< quantum-level u1000000000)) ERR-INVALID-PROPERTIES)
    (asserts! (and (> (len metadata) u0) (< (len metadata) u129)) ERR-MALFORMED-IDENTIFIER)
    (asserts! (validate-tag-collection? classification-tags) ERR-MALFORMED-IDENTIFIER)

    ;; Create new registry entry
    (map-insert quantum-artifact-registry
      { artifact-id: next-artifact-id }
      {
        identifier: identifier,
        creator: tx-sender,
        quantum-level: quantum-level,
        creation-block: block-height,
        metadata: metadata,
        classification-tags: classification-tags
      }
    )

    ;; Establish creator access permissions
    (map-insert nexus-access-control
      { artifact-id: next-artifact-id, accessor: tx-sender }
      { access-granted: true }
    )

    ;; Update registry counter and return new identifier
    (var-set nexus-registry-total next-artifact-id)
    (ok next-artifact-id)
  )
)

;; Update existing artifact properties with comprehensive validation
(define-public (update-artifact-properties (artifact-id uint) (new-identifier (string-ascii 64)) (new-quantum-level uint) (new-metadata (string-ascii 128)) (new-classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (registry-record (unwrap! (map-get? quantum-artifact-registry { artifact-id: artifact-id }) ERR-ARTIFACT-MISSING))
    )
    ;; Existence and ownership verification
    (asserts! (artifact-exists? artifact-id) ERR-ARTIFACT-MISSING)
    (asserts! (is-eq (get creator registry-record) tx-sender) ERR-UNAUTHORIZED-ACTION)
    ;; Input validation for all properties
    (asserts! (and (> (len new-identifier) u0) (< (len new-identifier) u65)) ERR-MALFORMED-IDENTIFIER)
    (asserts! (and (> new-quantum-level u0) (< new-quantum-level u1000000000)) ERR-INVALID-PROPERTIES)
    (asserts! (and (> (len new-metadata) u0) (< (len new-metadata) u129)) ERR-MALFORMED-IDENTIFIER)
    (asserts! (validate-tag-collection? new-classification-tags) ERR-MALFORMED-IDENTIFIER)

    ;; Apply updates to registry record
    (map-set quantum-artifact-registry
      { artifact-id: artifact-id }
      (merge registry-record { 
        identifier: new-identifier, 
        quantum-level: new-quantum-level, 
        metadata: new-metadata, 
        classification-tags: new-classification-tags 
      })
    )
    (ok true)
  )
)

;; Permanently remove artifact from nexus registry
(define-public (deregister-quantum-artifact (artifact-id uint))
  (let
    (
      (registry-record (unwrap! (map-get? quantum-artifact-registry { artifact-id: artifact-id }) ERR-ARTIFACT-MISSING))
    )
    ;; Verify artifact exists and caller has authority
    (asserts! (artifact-exists? artifact-id) ERR-ARTIFACT-MISSING)
    (asserts! (is-eq (get creator registry-record) tx-sender) ERR-UNAUTHORIZED-ACTION)

    ;; Execute permanent removal from registry
    (map-delete quantum-artifact-registry { artifact-id: artifact-id })
    (ok true)
  )
)

