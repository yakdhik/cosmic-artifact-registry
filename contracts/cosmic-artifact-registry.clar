;; Cosmic Artifact Registry Smart Contract
;; Advanced distributed ledger system for comprehensive artifact management
;; Implements secure ownership protocols and access control mechanisms

;; =========================================
;; Administrative Control Structure
;; =========================================

;; Contract deployment authority principal
(define-constant CONTRACT-DEPLOYER tx-sender)

;; =========================================
;; Error Code Definitions and Status Management
;; =========================================

;; System validation error responses
(define-constant ERR-ARTIFACT-NOT-FOUND (err u301))
(define-constant ERR-DUPLICATE-ARTIFACT-ID (err u302))
(define-constant ERR-INVALID-NAME-FORMAT (err u303))
(define-constant ERR-DIMENSION-OUT-OF-BOUNDS (err u304))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u305))
(define-constant ERR-INVALID-RECIPIENT (err u306))
(define-constant ERR-ADMIN-ONLY-FUNCTION (err u307))
(define-constant ERR-VIEW-ACCESS-DENIED (err u308))

;; =========================================
;; Primary Storage Architecture
;; =========================================

;; Global artifact counter for unique identification
(define-data-var total-artifacts-registered uint u0)

;; Core artifact metadata storage structure
(define-map cosmic-artifact-vault
  { artifact-key: uint }
  {
    title: (string-ascii 64),
    creator: principal,
    size-metric: uint,
    creation-block: uint,
    description: (string-ascii 128),
    tag-collection: (list 10 (string-ascii 32))
  }
)

;; Access permission management matrix
(define-map access-control-matrix
  { artifact-key: uint, accessor: principal }
  { has-permission: bool }
)

;; =========================================
;; Internal Validation and Utility Operations
;; =========================================

;; Confirms existence of artifact in registry
(define-private (artifact-exists-check (artifact-key uint))
  (is-some (map-get? cosmic-artifact-vault { artifact-key: artifact-key }))
)

;; Validates creator ownership privileges
(define-private (validate-creator-authority (artifact-key uint) (requester principal))
  (match (map-get? cosmic-artifact-vault { artifact-key: artifact-key })
    artifact-data (is-eq (get creator artifact-data) requester)
    false
  )
)

;; Extracts size metrics from artifact record
(define-private (extract-size-metric (artifact-key uint))
  (default-to u0 
    (get size-metric 
      (map-get? cosmic-artifact-vault { artifact-key: artifact-key })
    )
  )
)

;; Comprehensive tag validation processor
(define-private (validate-tag-collection (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter validate-single-tag tag-list)) (len tag-list))
  )
)

;; Individual tag format validation
(define-private (validate-single-tag (tag-item (string-ascii 32)))
  (and 
    (> (len tag-item) u0)
    (< (len tag-item) u33)
  )
)

;; String length boundary verification
(define-private (check-string-boundaries (text-input (string-ascii 64)) (min-len uint) (max-len uint))
  (and 
    (>= (len text-input) min-len)
    (<= (len text-input) max-len)
  )
)

;; Counter increment with previous value return
(define-private (increment-artifact-counter)
  (let ((previous-count (var-get total-artifacts-registered)))
    (var-set total-artifacts-registered (+ previous-count u1))
    (ok previous-count)
  )
)

;; =========================================
;; Public Interface Functions
;; =========================================

;; Primary artifact registration endpoint
(define-public (create-new-artifact 
  (title (string-ascii 64)) 
  (size-metric uint) 
  (description (string-ascii 128)) 
  (tag-collection (list 10 (string-ascii 32))))
  (let
    (
      (next-artifact-id (+ (var-get total-artifacts-registered) u1))
    )
    ;; Comprehensive input validation sequence
    (asserts! (and (> (len title) u0) (< (len title) u65)) ERR-INVALID-NAME-FORMAT)
    (asserts! (and (> size-metric u0) (< size-metric u1000000000)) ERR-DIMENSION-OUT-OF-BOUNDS)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR-INVALID-NAME-FORMAT)
    (asserts! (validate-tag-collection tag-collection) ERR-INVALID-NAME-FORMAT)

    ;; Artifact registration in primary vault
    (map-insert cosmic-artifact-vault
      { artifact-key: next-artifact-id }
      {
        title: title,
        creator: tx-sender,
        size-metric: size-metric,
        creation-block: block-height,
        description: description,
        tag-collection: tag-collection
      }
    )

    ;; Initialize creator access permissions
    (map-insert access-control-matrix
      { artifact-key: next-artifact-id, accessor: tx-sender }
      { has-permission: true }
    )

    ;; Update global registry counter
    (var-set total-artifacts-registered next-artifact-id)
    (ok next-artifact-id)
  )
)

;; Artifact ownership transfer mechanism
(define-public (transfer-artifact-ownership (artifact-key uint) (new-creator principal))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifact-vault { artifact-key: artifact-key }) ERR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (artifact-exists-check artifact-key) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator artifact-data) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Execute ownership transfer
    (map-set cosmic-artifact-vault
      { artifact-key: artifact-key }
      (merge artifact-data { creator: new-creator })
    )
    (ok true)
  )
)

;; Comprehensive artifact metadata update
(define-public (update-artifact-metadata 
  (artifact-key uint) 
  (new-title (string-ascii 64)) 
  (new-size-metric uint) 
  (new-description (string-ascii 128)) 
  (new-tag-collection (list 10 (string-ascii 32))))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifact-vault { artifact-key: artifact-key }) ERR-ARTIFACT-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (artifact-exists-check artifact-key) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator artifact-data) tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (and (> (len new-title) u0) (< (len new-title) u65)) ERR-INVALID-NAME-FORMAT)
    (asserts! (and (> new-size-metric u0) (< new-size-metric u1000000000)) ERR-DIMENSION-OUT-OF-BOUNDS)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-INVALID-NAME-FORMAT)
    (asserts! (validate-tag-collection new-tag-collection) ERR-INVALID-NAME-FORMAT)

    ;; Execute comprehensive metadata update
    (map-set cosmic-artifact-vault
      { artifact-key: artifact-key }
      (merge artifact-data { 
        title: new-title, 
        size-metric: new-size-metric, 
        description: new-description, 
        tag-collection: new-tag-collection 
      })
    )
    (ok true)
  )
)

;; Permanent artifact removal from registry
(define-public (remove-artifact-permanently (artifact-key uint))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifact-vault { artifact-key: artifact-key }) ERR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (artifact-exists-check artifact-key) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator artifact-data) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Execute permanent deletion from vault
    (map-delete cosmic-artifact-vault { artifact-key: artifact-key })
    (ok true)
  )
)

;; =========================================
;; Information Retrieval Operations
;; =========================================

;; Description field extraction service
(define-public (get-artifact-description (artifact-key uint))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifact-vault { artifact-key: artifact-key }) ERR-ARTIFACT-NOT-FOUND))
    )
    (ok (get description artifact-data))
  )
)

;; Access permission verification service
(define-public (check-access-permission (artifact-key uint) (accessor principal))
  (let
    (
      (permission-record (map-get? access-control-matrix { artifact-key: artifact-key, accessor: accessor }))
    )
    (ok (is-some permission-record))
  )
)

;; Tag collection count calculation
(define-public (calculate-tag-count (artifact-key uint))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifact-vault { artifact-key: artifact-key }) ERR-ARTIFACT-NOT-FOUND))
    )
    (ok (len (get tag-collection artifact-data)))
  )
)

;; Title format compliance verification
(define-public (validate-title-format (title (string-ascii 64)))
  (ok (and (> (len title) u0) (<= (len title) u64)))
)

