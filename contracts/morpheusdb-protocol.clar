;; MorpheusDB - Shape-shifting data transformation
;; Manages digital artifacts with comprehensive metadata tracking and access controls

;; Each digital artifact maintains complete provenance and classification data
;; System supports ownership transfer, permission management, and secure storage

;; -----------------------------
;; PROTOCOL ERROR DEFINITIONS  
;; -----------------------------

;; Critical system response codes for operational feedback
(define-constant ERR-ARTIFACT-NOT-FOUND (err u301))          ;; Triggered when specified artifact cannot be retrieved
(define-constant ERR-UNAUTHORIZED-ACCESS (err u307))         ;; Triggered when user lacks required system privileges  
(define-constant ERR-DUPLICATE-ENTRY (err u302))            ;; Triggered when attempting duplicate artifact registration
(define-constant ERR-INVALID-IDENTIFIER (err u303))         ;; Triggered when identifier fails validation protocols
(define-constant ERR-DIMENSION-OVERFLOW (err u304))         ;; Triggered when dimensional parameters exceed limits
(define-constant ERR-ACCESS-DENIED (err u305))              ;; Triggered when operation requires elevated permissions
(define-constant ERR-INVALID-TARGET (err u306))             ;; Triggered when target principal is malformed
(define-constant ERR-VIEW-RESTRICTED (err u308))            ;; Triggered when viewing rights are insufficient

;; System administrator with full protocol control
(define-constant PROTOCOL-OWNER tx-sender)

;; -----------------------------
;; STORAGE ARCHITECTURE
;; -----------------------------

;; Global counter tracking total registered digital artifacts
(define-data-var total-artifacts-registered uint u0)

;; Core storage mapping for digital artifact metadata
(define-map digital-artifact-vault
  { artifact-uid: uint }
  {
    title: (string-ascii 64),                    ;; Human-readable artifact designation
    creator: principal,                          ;; Principal address of original creator
    scale-factor: uint,                          ;; Numerical scale representation
    genesis-block: uint,                         ;; Block height of initial registration
    description: (string-ascii 128),             ;; Comprehensive artifact description
    tag-collection: (list 10 (string-ascii 32)) ;; Organizational classification tags
  }
)

;; Access control matrix for artifact viewing permissions
(define-map access-control-matrix
  { artifact-uid: uint, viewer: principal }
  { viewing-allowed: bool }
)

;; -----------------------------
;; INTERNAL VALIDATION LOGIC
;; -----------------------------

;; Verifies digital artifact presence in vault storage
(define-private (artifact-registered? (artifact-uid uint))
  (is-some (map-get? digital-artifact-vault { artifact-uid: artifact-uid }))
)

;; Validates creator ownership of specified artifact
(define-private (validate-creator-rights? (artifact-uid uint) (creator-address principal))
  (match (map-get? digital-artifact-vault { artifact-uid: artifact-uid })
    artifact-data (is-eq (get creator artifact-data) creator-address)
    false
  )
)

;; Extracts scale-factor value from artifact metadata
(define-private (extract-scale-factor (artifact-uid uint))
  (default-to u0 
    (get scale-factor 
      (map-get? digital-artifact-vault { artifact-uid: artifact-uid })
    )
  )
)

;; Performs individual tag format validation
(define-private (validate-single-tag? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Comprehensive validation for tag collection integrity
(define-private (validate-tag-collection? (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-single-tag? tags)) (len tags))
  )
)

;; String length boundary validation utility
(define-private (check-string-bounds (text (string-ascii 64)) (minimum uint) (maximum uint))
  (and 
    (>= (len text) minimum)
    (<= (len text) maximum)
  )
)

;; Atomic counter increment with return of previous state
(define-private (advance-artifact-counter)
  (let ((previous-count (var-get total-artifacts-registered)))
    (var-set total-artifacts-registered (+ previous-count u1))
    (ok previous-count)
  )
)

;; -----------------------------
;; PUBLIC PROTOCOL INTERFACE
;; -----------------------------

;; Primary artifact registration endpoint with full metadata capture
(define-public (register-digital-artifact (title (string-ascii 64)) (scale-factor uint) (description (string-ascii 128)) (tag-collection (list 10 (string-ascii 32))))
  (let
    (
      (next-artifact-uid (+ (var-get total-artifacts-registered) u1))
    )
    ;; Sequential validation of all input parameters
    (asserts! (and (> (len title) u0) (< (len title) u65)) ERR-INVALID-IDENTIFIER)
    (asserts! (and (> scale-factor u0) (< scale-factor u1000000000)) ERR-DIMENSION-OVERFLOW)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR-INVALID-IDENTIFIER)
    (asserts! (validate-tag-collection? tag-collection) ERR-INVALID-IDENTIFIER)

    ;; Atomic storage of artifact metadata
    (map-insert digital-artifact-vault
      { artifact-uid: next-artifact-uid }
      {
        title: title,
        creator: tx-sender,
        scale-factor: scale-factor,
        genesis-block: block-height,
        description: description,
        tag-collection: tag-collection
      }
    )

    ;; Initialize creator access permissions
    (map-insert access-control-matrix
      { artifact-uid: next-artifact-uid, viewer: tx-sender }
      { viewing-allowed: true }
    )

    ;; Commit counter update and return new identifier
    (var-set total-artifacts-registered next-artifact-uid)
    (ok next-artifact-uid)
  )
)

;; Description retrieval endpoint with existence validation
(define-public (get-artifact-description (artifact-uid uint))
  (let
    (
      (artifact-data (unwrap! (map-get? digital-artifact-vault { artifact-uid: artifact-uid }) ERR-ARTIFACT-NOT-FOUND))
    )
    (ok (get description artifact-data))
  )
)

;; Permission verification endpoint for access control
(define-public (check-viewing-permission (artifact-uid uint) (viewer principal))
  (let
    (
      (permission-data (map-get? access-control-matrix { artifact-uid: artifact-uid, viewer: viewer }))
    )
    (ok (is-some permission-data))
  )
)

;; Tag quantity calculation for artifact classification metrics
(define-public (calculate-tag-count (artifact-uid uint))
  (let
    (
      (artifact-data (unwrap! (map-get? digital-artifact-vault { artifact-uid: artifact-uid }) ERR-ARTIFACT-NOT-FOUND))
    )
    (ok (len (get tag-collection artifact-data)))
  )
)

;; Title format validation utility for external verification
(define-public (validate-title-format (title (string-ascii 64)))
  (ok (and (> (len title) u0) (<= (len title) u64)))
)

;; Ownership transfer protocol with authorization verification
(define-public (transfer-artifact-ownership (artifact-uid uint) (new-creator principal))
  (let
    (
      (artifact-data (unwrap! (map-get? digital-artifact-vault { artifact-uid: artifact-uid }) ERR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (artifact-registered? artifact-uid) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator artifact-data) tx-sender) ERR-ACCESS-DENIED)

    ;; Atomic ownership update operation
    (map-set digital-artifact-vault
      { artifact-uid: artifact-uid }
      (merge artifact-data { creator: new-creator })
    )
    (ok true)
  )
)

;; Comprehensive metadata modification endpoint with full validation
(define-public (update-artifact-metadata (artifact-uid uint) (new-title (string-ascii 64)) (new-scale-factor uint) (new-description (string-ascii 128)) (new-tag-collection (list 10 (string-ascii 32))))
  (let
    (
      (artifact-data (unwrap! (map-get? digital-artifact-vault { artifact-uid: artifact-uid }) ERR-ARTIFACT-NOT-FOUND))
    )
    ;; Multi-layer validation sequence
    (asserts! (artifact-registered? artifact-uid) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator artifact-data) tx-sender) ERR-ACCESS-DENIED)
    (asserts! (and (> (len new-title) u0) (< (len new-title) u65)) ERR-INVALID-IDENTIFIER)
    (asserts! (and (> new-scale-factor u0) (< new-scale-factor u1000000000)) ERR-DIMENSION-OVERFLOW)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-INVALID-IDENTIFIER)
    (asserts! (validate-tag-collection? new-tag-collection) ERR-INVALID-IDENTIFIER)

    ;; Atomic metadata replacement operation
    (map-set digital-artifact-vault
      { artifact-uid: artifact-uid }
      (merge artifact-data { 
        title: new-title, 
        scale-factor: new-scale-factor, 
        description: new-description, 
        tag-collection: new-tag-collection 
      })
    )
    (ok true)
  )
)

;; Permanent artifact removal protocol with ownership verification
(define-public (delete-artifact (artifact-uid uint))
  (let
    (
      (artifact-data (unwrap! (map-get? digital-artifact-vault { artifact-uid: artifact-uid }) ERR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (artifact-registered? artifact-uid) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator artifact-data) tx-sender) ERR-ACCESS-DENIED)

    ;; Irreversible artifact removal from storage
    (map-delete digital-artifact-vault { artifact-uid: artifact-uid })
    (ok true)
  )
)

