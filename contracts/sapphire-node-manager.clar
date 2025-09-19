;; sapphire-node-manager

;; =========================================
;; System Configuration and Global State Variables
;; =========================================

;; Contract owner identification mechanism
(define-constant SYSTEM-OWNER tx-sender)

;; Error response definitions for various failure scenarios
(define-constant ERR-INVALID-MESH-PARAMETERS (err u304))
(define-constant ERR-ACCESS-FORBIDDEN (err u305))
(define-constant ERR-INVALID-RECIPIENT (err u306))
(define-constant ERR-OWNER-ONLY-ACTION (err u307))
(define-constant ERR-ACCESS-RIGHTS-MISSING (err u308))
(define-constant ERR-MESH-NOT-FOUND (err u301))
(define-constant ERR-MESH-EXISTS (err u302))
(define-constant ERR-INVALID-MESH-TITLE (err u303))

;; Global counter for tracking mesh entries
(define-data-var total-mesh-entries uint u0)

;; Primary mesh storage mapping structure
(define-map mesh-storage-vault
  { mesh-id: uint }
  {
    title: (string-ascii 64),
    creator: principal,
    parameters: uint,
    created-at: uint,
    description: (string-ascii 128),
    tags: (list 10 (string-ascii 32))
  }
)

;; Access control mapping for mesh visibility
(define-map access-control-matrix
  { mesh-id: uint, accessor: principal }
  { has-access: bool }
)

;; =========================================
;; Internal Helper Function Implementations
;; =========================================

;; Verification function to check mesh existence in storage
(define-private (mesh-exists-in-vault? (mesh-id uint))
  (is-some (map-get? mesh-storage-vault { mesh-id: mesh-id }))
)

;; Authorization check for mesh creator validation
(define-private (validate-mesh-creator? (mesh-id uint) (creator principal))
  (match (map-get? mesh-storage-vault { mesh-id: mesh-id })
    mesh-data (is-eq (get creator mesh-data) creator)
    false
  )
)

;; Parameter extraction utility for mesh configurations
(define-private (extract-mesh-parameters (mesh-id uint))
  (default-to u0 
    (get parameters 
      (map-get? mesh-storage-vault { mesh-id: mesh-id })
    )
  )
)

;; Tag validation system for mesh categorization
(define-private (validate-tag-collection? (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-single-tag? tags)) (len tags))
  )
)

;; Individual tag validation helper function
(define-private (validate-single-tag? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; String length validation utility function
(define-private (validate-string-bounds (text-input (string-ascii 64)) (min-len uint) (max-len uint))
  (and 
    (>= (len text-input) min-len)
    (<= (len text-input) max-len)
  )
)

;; Counter increment mechanism with previous value return
(define-private (increment-mesh-counter)
  (let ((previous-count (var-get total-mesh-entries)))
    (var-set total-mesh-entries (+ previous-count u1))
    (ok previous-count)
  )
)

;; =========================================
;; Public Interface Function Definitions
;; =========================================

;; Mesh creation and registration endpoint
(define-public (create-mesh-entry (title (string-ascii 64)) (parameters uint) (description (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-mesh-id (+ (var-get total-mesh-entries) u1))
    )
    ;; Parameter validation sequence
    (asserts! (and (> (len title) u0) (< (len title) u65)) ERR-INVALID-MESH-TITLE)
    (asserts! (and (> parameters u0) (< parameters u1000000000)) ERR-INVALID-MESH-PARAMETERS)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR-INVALID-MESH-TITLE)
    (asserts! (validate-tag-collection? tags) ERR-INVALID-MESH-TITLE)

    ;; Mesh data insertion into storage vault
    (map-insert mesh-storage-vault
      { mesh-id: next-mesh-id }
      {
        title: title,
        creator: tx-sender,
        parameters: parameters,
        created-at: block-height,
        description: description,
        tags: tags
      }
    )

    ;; Initial access rights configuration
    (map-insert access-control-matrix
      { mesh-id: next-mesh-id, accessor: tx-sender }
      { has-access: true }
    )

    ;; Update global mesh counter
    (var-set total-mesh-entries next-mesh-id)
    (ok next-mesh-id)
  )
)

;; Description retrieval function for mesh entries
(define-public (get-mesh-description (mesh-id uint))
  (let
    (
      (mesh-data (unwrap! (map-get? mesh-storage-vault { mesh-id: mesh-id }) ERR-MESH-NOT-FOUND))
    )
    (ok (get description mesh-data))
  )
)

;; Access permission verification for mesh entries
(define-public (check-accessor-permissions (mesh-id uint) (accessor principal))
  (let
    (
      (permission-record (map-get? access-control-matrix { mesh-id: mesh-id, accessor: accessor }))
    )
    (ok (is-some permission-record))
  )
)

;; Tag counting utility for mesh categorization
(define-public (calculate-mesh-tags (mesh-id uint))
  (let
    (
      (mesh-data (unwrap! (map-get? mesh-storage-vault { mesh-id: mesh-id }) ERR-MESH-NOT-FOUND))
    )
    (ok (len (get tags mesh-data)))
  )
)

;; Title validation service for mesh entries
(define-public (validate-mesh-title (title (string-ascii 64)))
  (ok (and (> (len title) u0) (<= (len title) u64)))
)

;; Ownership transfer mechanism for mesh entries
(define-public (transfer-mesh-ownership (mesh-id uint) (new-creator principal))
  (let
    (
      (mesh-data (unwrap! (map-get? mesh-storage-vault { mesh-id: mesh-id }) ERR-MESH-NOT-FOUND))
    )
    (asserts! (mesh-exists-in-vault? mesh-id) ERR-MESH-NOT-FOUND)
    (asserts! (is-eq (get creator mesh-data) tx-sender) ERR-ACCESS-FORBIDDEN)

    ;; Execute ownership transfer
    (map-set mesh-storage-vault
      { mesh-id: mesh-id }
      (merge mesh-data { creator: new-creator })
    )
    (ok true)
  )
)

;; Comprehensive mesh data update function
(define-public (update-mesh-configuration (mesh-id uint) (new-title (string-ascii 64)) (new-parameters uint) (new-description (string-ascii 128)) (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (mesh-data (unwrap! (map-get? mesh-storage-vault { mesh-id: mesh-id }) ERR-MESH-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (mesh-exists-in-vault? mesh-id) ERR-MESH-NOT-FOUND)
    (asserts! (is-eq (get creator mesh-data) tx-sender) ERR-ACCESS-FORBIDDEN)
    (asserts! (and (> (len new-title) u0) (< (len new-title) u65)) ERR-INVALID-MESH-TITLE)
    (asserts! (and (> new-parameters u0) (< new-parameters u1000000000)) ERR-INVALID-MESH-PARAMETERS)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-INVALID-MESH-TITLE)
    (asserts! (validate-tag-collection? new-tags) ERR-INVALID-MESH-TITLE)

    ;; Execute mesh configuration updates
    (map-set mesh-storage-vault
      { mesh-id: mesh-id }
      (merge mesh-data { 
        title: new-title, 
        parameters: new-parameters, 
        description: new-description, 
        tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Mesh deletion and cleanup operation
(define-public (delete-mesh-entry (mesh-id uint))
  (let
    (
      (mesh-data (unwrap! (map-get? mesh-storage-vault { mesh-id: mesh-id }) ERR-MESH-NOT-FOUND))
    )
    (asserts! (mesh-exists-in-vault? mesh-id) ERR-MESH-NOT-FOUND)
    (asserts! (is-eq (get creator mesh-data) tx-sender) ERR-ACCESS-FORBIDDEN)

    ;; Execute mesh removal from storage vault
    (map-delete mesh-storage-vault { mesh-id: mesh-id })
    (ok true)
  )
)

