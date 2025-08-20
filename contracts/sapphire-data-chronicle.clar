;; sapphire-data-chronicle
;; Facilitates secure cataloging and lifecycle management of tokenized elements

;; -----------------------------
;; Core State Management Variables  
;; -----------------------------

;; Global tracking mechanism for sequential element allocation
(define-data-var global-sequence-tracker uint u0)

;; Authorization matrix for element accessibility control
(define-map access-control-matrix
  { element-hash: uint, accessor: principal }
  { has-access-rights: bool }
)

;; -----------------------------
;; System Configuration Parameters
;; -----------------------------

;; Protocol administrator established at contract deployment
(define-constant PROTOCOL-ADMIN tx-sender)

;; Comprehensive error code definitions for system responses
(define-constant ERR-ELEMENT-NOT-FOUND (err u301))
(define-constant ERR-DUPLICATE-ELEMENT (err u302))  
(define-constant ERR-INVALID-IDENTIFIER (err u303))
(define-constant ERR-DIMENSION-OUT-OF-BOUNDS (err u304))
(define-constant ERR-INSUFFICIENT-PRIVILEGES (err u305))
(define-constant ERR-INVALID-RECIPIENT (err u306))
(define-constant ERR-ADMIN-ONLY-OPERATION (err u307))
(define-constant ERR-ACCESS-DENIED (err u308))

;; -----------------------------
;; Primary Asset Storage Framework
;; -----------------------------

;; Comprehensive metadata repository for tracked elements
(define-map quantum-element-registry
  { element-hash: uint }
  {
    identifier-string: (string-ascii 64),
    creator-principal: principal,
    spatial-dimensions: uint,
    genesis-block-height: uint,
    descriptive-metadata: (string-ascii 128),
    taxonomy-labels: (list 10 (string-ascii 32))
  }
)

;; -----------------------------
;; Internal Processing Functions
;; -----------------------------

;; Validates string length constraints against defined boundaries
(define-private (check-string-boundaries (input-string (string-ascii 64)) (min-bound uint) (max-bound uint))
  (and
    (>= (len input-string) min-bound)
    (<= (len input-string) max-bound)
  )
)

;; Advances global sequence counter and returns previous value
(define-private (advance-sequence-counter)
  (let ((previous-value (var-get global-sequence-tracker)))
    (var-set global-sequence-tracker (+ previous-value u1))
    (ok previous-value)
  )
)

;; Determines existence status of element in registry
(define-private (element-exists-in-registry? (element-hash uint))
  (is-some (map-get? quantum-element-registry { element-hash: element-hash }))
)

;; Validates creator ownership of specified element
(define-private (verify-creator-ownership? (element-hash uint) (candidate-principal principal))
  (match (map-get? quantum-element-registry { element-hash: element-hash })
    element-record (is-eq (get creator-principal element-record) candidate-principal)
    false
  )
)

;; Extracts spatial dimension data from element registry
(define-private (extract-spatial-data (element-hash uint))
  (default-to u0
    (get spatial-dimensions
      (map-get? quantum-element-registry { element-hash: element-hash })
    )
  )
)

;; Performs validation check on individual taxonomy label format
(define-private (validate-taxonomy-label? (label (string-ascii 32)))
  (and
    (> (len label) u0)
    (< (len label) u33)
  )
)

;; Comprehensive validation suite for taxonomy label collections
(define-private (validate-taxonomy-collection? (label-collection (list 10 (string-ascii 32))))
  (and
    (> (len label-collection) u0)
    (<= (len label-collection) u10)
    (is-eq (len (filter validate-taxonomy-label? label-collection)) (len label-collection))
  )
)

;; -----------------------------
;; Public Interface Methods
;; -----------------------------

;; Establishes new element registration with comprehensive metadata
(define-public (establish-element-record (element-name (string-ascii 64)) (spatial-value uint) (metadata-description (string-ascii 128)) (taxonomy-set (list 10 (string-ascii 32))))
  (let
    (
      (next-element-id (+ (var-get global-sequence-tracker) u1))
    )
    ;; Comprehensive input validation pipeline
    (asserts! (and (> (len element-name) u0) (< (len element-name) u65)) ERR-INVALID-IDENTIFIER)
    (asserts! (and (> spatial-value u0) (< spatial-value u1000000000)) ERR-DIMENSION-OUT-OF-BOUNDS)
    (asserts! (and (> (len metadata-description) u0) (< (len metadata-description) u129)) ERR-INVALID-IDENTIFIER)
    (asserts! (validate-taxonomy-collection? taxonomy-set) ERR-INVALID-IDENTIFIER)

    ;; Registry insertion with complete metadata package
    (map-insert quantum-element-registry
      { element-hash: next-element-id }
      {
        identifier-string: element-name,
        creator-principal: tx-sender,
        spatial-dimensions: spatial-value,
        genesis-block-height: block-height,
        descriptive-metadata: metadata-description,
        taxonomy-labels: taxonomy-set
      }
    )

    ;; Initialize access permissions for creator
    (map-insert access-control-matrix
      { element-hash: next-element-id, accessor: tx-sender }
      { has-access-rights: true }
    )

    ;; Update global tracking state
    (var-set global-sequence-tracker next-element-id)
    (ok next-element-id)
  )
)

;; Comprehensive metadata modification for existing elements
(define-public (modify-element-metadata (element-hash uint) (new-identifier (string-ascii 64)) (new-spatial-value uint) (new-description (string-ascii 128)) (new-taxonomy (list 10 (string-ascii 32))))
  (let
    (
      (element-record (unwrap! (map-get? quantum-element-registry { element-hash: element-hash }) ERR-ELEMENT-NOT-FOUND))
    )
    ;; Authorization and existence verification
    (asserts! (element-exists-in-registry? element-hash) ERR-ELEMENT-NOT-FOUND)
    (asserts! (is-eq (get creator-principal element-record) tx-sender) ERR-INSUFFICIENT-PRIVILEGES)
    (asserts! (and (> (len new-identifier) u0) (< (len new-identifier) u65)) ERR-INVALID-IDENTIFIER)
    (asserts! (and (> new-spatial-value u0) (< new-spatial-value u1000000000)) ERR-DIMENSION-OUT-OF-BOUNDS)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-INVALID-IDENTIFIER)
    (asserts! (validate-taxonomy-collection? new-taxonomy) ERR-INVALID-IDENTIFIER)

    ;; Execute metadata update operation
    (map-set quantum-element-registry
      { element-hash: element-hash }
      (merge element-record {
        identifier-string: new-identifier,
        spatial-dimensions: new-spatial-value,
        descriptive-metadata: new-description,
        taxonomy-labels: new-taxonomy
      })
    )
    (ok true)
  )
)

;; Creator privilege transfer mechanism
(define-public (transfer-creator-privileges (element-hash uint) (target-principal principal))
  (let
    (
      (element-record (unwrap! (map-get? quantum-element-registry { element-hash: element-hash }) ERR-ELEMENT-NOT-FOUND))
    )
    (asserts! (element-exists-in-registry? element-hash) ERR-ELEMENT-NOT-FOUND)
    (asserts! (is-eq (get creator-principal element-record) tx-sender) ERR-INSUFFICIENT-PRIVILEGES)

    ;; Execute privilege transfer operation
    (map-set quantum-element-registry
      { element-hash: element-hash }
      (merge element-record { creator-principal: target-principal })
    )
    (ok true)
  )
)

;; Metadata description extraction service
(define-public (extract-element-description (element-hash uint))
  (let
    (
      (element-record (unwrap! (map-get? quantum-element-registry { element-hash: element-hash }) ERR-ELEMENT-NOT-FOUND))
    )
    (ok (get descriptive-metadata element-record))
  )
)

;; Access permission verification service
(define-public (check-access-permissions (element-hash uint) (accessor-principal principal))
  (let
    (
      (permission-record (map-get? access-control-matrix { element-hash: element-hash, accessor: accessor-principal }))
    )
    (ok (is-some permission-record))
  )
)

;; Taxonomy label count determination
(define-public (determine-taxonomy-count (element-hash uint))
  (let
    (
      (element-record (unwrap! (map-get? quantum-element-registry { element-hash: element-hash }) ERR-ELEMENT-NOT-FOUND))
    )
    (ok (len (get taxonomy-labels element-record)))
  )
)

;; Element identifier validation service  
(define-public (validate-element-identifier (test-identifier (string-ascii 64)))
  (ok (and (> (len test-identifier) u0) (<= (len test-identifier) u64)))
)

;; Element removal and cleanup operation
(define-public (remove-element-from-registry (element-hash uint))
  (let
    (
      (element-record (unwrap! (map-get? quantum-element-registry { element-hash: element-hash }) ERR-ELEMENT-NOT-FOUND))
    )
    (asserts! (element-exists-in-registry? element-hash) ERR-ELEMENT-NOT-FOUND)
    (asserts! (is-eq (get creator-principal element-record) tx-sender) ERR-INSUFFICIENT-PRIVILEGES)

    ;; Complete element removal from registry
    (map-delete quantum-element-registry { element-hash: element-hash })
    (ok true)
  )
)

