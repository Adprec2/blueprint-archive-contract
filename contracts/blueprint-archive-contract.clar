;; Blueprint Archive Contract
;; Advanced digital asset management and categorization system

;; =========================================
;; Administrative Configuration and Error Handling
;; =========================================

;; System administrator principal designation
(define-constant NEXUS-CONTROLLER tx-sender)

;; Comprehensive error code definitions for system operations
(define-constant ERR-BLUEPRINT-METRICS-INVALID (err u304))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u305))
(define-constant ERR-INVALID-RECIPIENT (err u306))
(define-constant ERR-ADMIN-ONLY-FUNCTION (err u307))
(define-constant ERR-ACCESS-DENIED (err u308))
(define-constant ERR-BLUEPRINT-NOT-FOUND (err u301))
(define-constant ERR-BLUEPRINT-EXISTS (err u302))
(define-constant ERR-INVALID-TITLE (err u303))

;; Global blueprint sequence counter for unique identification
(define-data-var blueprint-sequence-number uint u0)

;; =========================================
;; Data Structure Definitions
;; =========================================

;; Primary blueprint storage mapping with comprehensive metadata
(define-map blueprint-registry
  { blueprint-id: uint }
  {
    title: (string-ascii 64),
    creator: principal,
    metrics: uint,
    creation-block: uint,
    description: (string-ascii 128),
    tags: (list 10 (string-ascii 32))
  }
)

;; Access control mapping for blueprint visibility management
(define-map access-control-matrix
  { blueprint-id: uint, accessor: principal }
  { authorized: bool }
)

;; =========================================
;; Private Utility Functions for System Operations
;; =========================================

;; Validates existence of blueprint in registry
(define-private (blueprint-exists-check (blueprint-id uint))
  (is-some (map-get? blueprint-registry { blueprint-id: blueprint-id }))
)

;; Verifies creator authorization for blueprint operations
(define-private (creator-authorization-check (blueprint-id uint) (requester principal))
  (match (map-get? blueprint-registry { blueprint-id: blueprint-id })
    blueprint-data (is-eq (get creator blueprint-data) requester)
    false
  )
)

;; Extracts metric value from blueprint record
(define-private (extract-blueprint-metrics (blueprint-id uint))
  (default-to u0 
    (get metrics 
      (map-get? blueprint-registry { blueprint-id: blueprint-id })
    )
  )
)

;; Comprehensive tag validation for blueprint categorization
(define-private (validate-tag-collection (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter validate-single-tag tag-list)) (len tag-list))
  )
)

;; Individual tag validation function
(define-private (validate-single-tag (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Text field validation with length constraints
(define-private (validate-text-constraints (text (string-ascii 64)) (min-len uint) (max-len uint))
  (and 
    (>= (len text) min-len)
    (<= (len text) max-len)
  )
)

;; Sequential counter management and retrieval
(define-private (increment-blueprint-counter)
  (let ((current-count (var-get blueprint-sequence-number)))
    (var-set blueprint-sequence-number (+ current-count u1))
    (ok current-count)
  )
)

;; =========================================
;; Public Interface Functions
;; =========================================

;; Blueprint creation function with comprehensive validation
(define-public (create-blueprint-entry (title (string-ascii 64)) (metrics uint) (description (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-blueprint-id (+ (var-get blueprint-sequence-number) u1))
    )
    ;; Comprehensive input validation sequence
    (asserts! (and (> (len title) u0) (< (len title) u65)) ERR-INVALID-TITLE)
    (asserts! (and (> metrics u0) (< metrics u1000000000)) ERR-BLUEPRINT-METRICS-INVALID)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR-INVALID-TITLE)
    (asserts! (validate-tag-collection tags) ERR-INVALID-TITLE)

    ;; Blueprint registry insertion
    (map-insert blueprint-registry
      { blueprint-id: next-blueprint-id }
      {
        title: title,
        creator: tx-sender,
        metrics: metrics,
        creation-block: block-height,
        description: description,
        tags: tags
      }
    )

    ;; Initial access permission assignment
    (map-insert access-control-matrix
      { blueprint-id: next-blueprint-id, accessor: tx-sender }
      { authorized: true }
    )

    ;; Counter update and return new ID
    (var-set blueprint-sequence-number next-blueprint-id)
    (ok next-blueprint-id)
  )
)

;; Blueprint description retrieval function
(define-public (get-blueprint-description (blueprint-id uint))
  (let
    (
      (blueprint-data (unwrap! (map-get? blueprint-registry { blueprint-id: blueprint-id }) ERR-BLUEPRINT-NOT-FOUND))
    )
    (ok (get description blueprint-data))
  )
)

;; Access verification function for blueprint viewing
(define-public (check-access-permissions (blueprint-id uint) (accessor principal))
  (let
    (
      (permission-record (map-get? access-control-matrix { blueprint-id: blueprint-id, accessor: accessor }))
    )
    (ok (is-some permission-record))
  )
)

;; Tag count calculation for blueprint categorization
(define-public (calculate-tag-count (blueprint-id uint))
  (let
    (
      (blueprint-data (unwrap! (map-get? blueprint-registry { blueprint-id: blueprint-id }) ERR-BLUEPRINT-NOT-FOUND))
    )
    (ok (len (get tags blueprint-data)))
  )
)

;; Title validation function for compliance checking
(define-public (validate-title-format (title (string-ascii 64)))
  (ok (and (> (len title) u0) (<= (len title) u64)))
)

;; Creator transfer function for blueprint ownership
(define-public (transfer-blueprint-ownership (blueprint-id uint) (new-creator principal))
  (let
    (
      (blueprint-data (unwrap! (map-get? blueprint-registry { blueprint-id: blueprint-id }) ERR-BLUEPRINT-NOT-FOUND))
    )
    (asserts! (blueprint-exists-check blueprint-id) ERR-BLUEPRINT-NOT-FOUND)
    (asserts! (is-eq (get creator blueprint-data) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Ownership record update
    (map-set blueprint-registry
      { blueprint-id: blueprint-id }
      (merge blueprint-data { creator: new-creator })
    )
    (ok true)
  )
)

;; Comprehensive blueprint modification function
(define-public (update-blueprint-metadata (blueprint-id uint) (new-title (string-ascii 64)) (new-metrics uint) (new-description (string-ascii 128)) (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (blueprint-data (unwrap! (map-get? blueprint-registry { blueprint-id: blueprint-id }) ERR-BLUEPRINT-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (blueprint-exists-check blueprint-id) ERR-BLUEPRINT-NOT-FOUND)
    (asserts! (is-eq (get creator blueprint-data) tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (and (> (len new-title) u0) (< (len new-title) u65)) ERR-INVALID-TITLE)
    (asserts! (and (> new-metrics u0) (< new-metrics u1000000000)) ERR-BLUEPRINT-METRICS-INVALID)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-INVALID-TITLE)
    (asserts! (validate-tag-collection new-tags) ERR-INVALID-TITLE)

    ;; Blueprint metadata update operation
    (map-set blueprint-registry
      { blueprint-id: blueprint-id }
      (merge blueprint-data { 
        title: new-title, 
        metrics: new-metrics, 
        description: new-description, 
        tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Blueprint removal function with authorization validation
(define-public (delete-blueprint-record (blueprint-id uint))
  (let
    (
      (blueprint-data (unwrap! (map-get? blueprint-registry { blueprint-id: blueprint-id }) ERR-BLUEPRINT-NOT-FOUND))
    )
    (asserts! (blueprint-exists-check blueprint-id) ERR-BLUEPRINT-NOT-FOUND)
    (asserts! (is-eq (get creator blueprint-data) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Blueprint registry removal operation
    (map-delete blueprint-registry { blueprint-id: blueprint-id })
    (ok true)
  )
)

