
;; meridian-catalog-engine

;; -----------------------------
;; ERROR HANDLING DEFINITIONS
;; -----------------------------
(define-constant ERR-ARTIFACT-NOT-FOUND (err u301))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u307))
(define-constant ERR-DUPLICATE-REGISTRATION (err u302))
(define-constant ERR-INVALID-IDENTIFIER (err u303))
(define-constant ERR-SIZE-CONSTRAINT-VIOLATION (err u304))
(define-constant ERR-PRIVILEGE-DENIED (err u305))
(define-constant ERR-INVALID-RECIPIENT (err u306))
(define-constant ERR-VIEW-PERMISSION-DENIED (err u308))

;; Primary system controller
(define-constant PROTOCOL-OVERSEER tx-sender)

;; -----------------------------
;; STATE MANAGEMENT VARIABLES
;; -----------------------------
;; Global counter for tracking registered artifacts
(define-data-var total-artifact-counter uint u0)

;; -----------------------------
;; CORE DATA MAPPINGS
;; -----------------------------
;; Central storage for artifact metadata and properties
(define-map artifact-vault
  { artifact-key: uint }
  {
    title: (string-ascii 64),
    creator: principal,
    magnitude: uint,
    creation-height: uint,
    description: (string-ascii 128),
    tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for artifact permissions
(define-map access-control-matrix
  { artifact-key: uint, entity: principal }
  { view-granted: bool }
)

;; -----------------------------
;; VALIDATION AND HELPER FUNCTIONS
;; -----------------------------
;; Confirms presence of artifact in the vault
(define-private (artifact-registered? (artifact-key uint))
  (is-some (map-get? artifact-vault { artifact-key: artifact-key }))
)

;; Validates creator ownership of specific artifact
(define-private (verify-creator-rights? (artifact-key uint) (creator principal))
  (match (map-get? artifact-vault { artifact-key: artifact-key })
    vault-entry (is-eq (get creator vault-entry) creator)
    false
  )
)

;; Extracts magnitude value from artifact record
(define-private (extract-artifact-magnitude (artifact-key uint))
  (default-to u0 
    (get magnitude 
      (map-get? artifact-vault { artifact-key: artifact-key })
    )
  )
)

;; Validates individual tag format and constraints
(define-private (validate-single-tag? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Performs comprehensive tag collection validation
(define-private (validate-tag-collection? (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-single-tag? tags)) (len tags))
  )
)

;; Generic string boundary validation function
(define-private (check-string-boundaries (text (string-ascii 64)) (min-length uint) (max-length uint))
  (and 
    (>= (len text) min-length)
    (<= (len text) max-length)
  )
)

;; Increments global counter and returns previous value
(define-private (advance-counter)
  (let ((previous-count (var-get total-artifact-counter)))
    (var-set total-artifact-counter (+ previous-count u1))
    (ok previous-count)
  )
)

;; -----------------------------
;; PUBLIC INTERFACE METHODS
;; -----------------------------
;; Creates new artifact entry with comprehensive validation
(define-public (create-artifact (title (string-ascii 64)) (magnitude uint) (description (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-artifact-id (+ (var-get total-artifact-counter) u1))
    )
    ;; Sequential validation of all input parameters
    (asserts! (and (> (len title) u0) (< (len title) u65)) ERR-INVALID-IDENTIFIER)
    (asserts! (and (> magnitude u0) (< magnitude u1000000000)) ERR-SIZE-CONSTRAINT-VIOLATION)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR-INVALID-IDENTIFIER)
    (asserts! (validate-tag-collection? tags) ERR-INVALID-IDENTIFIER)

    ;; Store artifact metadata in vault
    (map-insert artifact-vault
      { artifact-key: next-artifact-id }
      {
        title: title,
        creator: tx-sender,
        magnitude: magnitude,
        creation-height: block-height,
        description: description,
        tags: tags
      }
    )

    ;; Grant initial access permissions to creator
    (map-insert access-control-matrix
      { artifact-key: next-artifact-id, entity: tx-sender }
      { view-granted: true }
    )

    ;; Update global counter
    (var-set total-artifact-counter next-artifact-id)
    (ok next-artifact-id)
  )
)

;; Retrieves descriptive content for specified artifact
(define-public (get-artifact-description (artifact-key uint))
  (let
    (
      (vault-entry (unwrap! (map-get? artifact-vault { artifact-key: artifact-key }) ERR-ARTIFACT-NOT-FOUND))
    )
    (ok (get description vault-entry))
  )
)

;; Checks access permissions for entity and artifact combination
(define-public (check-access-rights (artifact-key uint) (entity principal))
  (let
    (
      (access-record (map-get? access-control-matrix { artifact-key: artifact-key, entity: entity }))
    )
    (ok (is-some access-record))
  )
)

;; Returns total number of tags associated with artifact
(define-public (get-tag-count (artifact-key uint))
  (let
    (
      (vault-entry (unwrap! (map-get? artifact-vault { artifact-key: artifact-key }) ERR-ARTIFACT-NOT-FOUND))
    )
    (ok (len (get tags vault-entry)))
  )
)

;; Validates title string against system constraints
(define-public (validate-title-format (title (string-ascii 64)))
  (ok (and (> (len title) u0) (<= (len title) u64)))
)

;; Transfers artifact ownership between principals
(define-public (reassign-ownership (artifact-key uint) (new-creator principal))
  (let
    (
      (vault-entry (unwrap! (map-get? artifact-vault { artifact-key: artifact-key }) ERR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (artifact-registered? artifact-key) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator vault-entry) tx-sender) ERR-PRIVILEGE-DENIED)

    ;; Update creator field in vault entry
    (map-set artifact-vault
      { artifact-key: artifact-key }
      (merge vault-entry { creator: new-creator })
    )
    (ok true)
  )
)

;; Updates existing artifact with new metadata
(define-public (update-artifact-metadata (artifact-key uint) (updated-title (string-ascii 64)) (updated-magnitude uint) (updated-description (string-ascii 128)) (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (vault-entry (unwrap! (map-get? artifact-vault { artifact-key: artifact-key }) ERR-ARTIFACT-NOT-FOUND))
    )
    ;; Validate permissions and input parameters
    (asserts! (artifact-registered? artifact-key) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator vault-entry) tx-sender) ERR-PRIVILEGE-DENIED)
    (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) ERR-INVALID-IDENTIFIER)
    (asserts! (and (> updated-magnitude u0) (< updated-magnitude u1000000000)) ERR-SIZE-CONSTRAINT-VIOLATION)
    (asserts! (and (> (len updated-description) u0) (< (len updated-description) u129)) ERR-INVALID-IDENTIFIER)
    (asserts! (validate-tag-collection? updated-tags) ERR-INVALID-IDENTIFIER)

    ;; Apply updates to vault entry
    (map-set artifact-vault
      { artifact-key: artifact-key }
      (merge vault-entry { 
        title: updated-title, 
        magnitude: updated-magnitude, 
        description: updated-description, 
        tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Permanently removes artifact from vault
(define-public (delete-artifact (artifact-key uint))
  (let
    (
      (vault-entry (unwrap! (map-get? artifact-vault { artifact-key: artifact-key }) ERR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (artifact-registered? artifact-key) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator vault-entry) tx-sender) ERR-PRIVILEGE-DENIED)

    ;; Remove from vault storage
    (map-delete artifact-vault { artifact-key: artifact-key })
    (ok true)
  )
)


