;; DraconicEssence-Command-Grid
;; -----------------------------
;; System Status Indicators
;; -----------------------------

;; Protocol execution response codes
(define-constant ARTIFACT-MISSING-ERROR (err u301))
(define-constant ACCESS-DENIED-ERROR (err u308))
(define-constant DUPLICATE-ENTRY-ERROR (err u302))
(define-constant INVALID-TARGET-ERROR (err u306))
(define-constant FORBIDDEN-ACTION-ERROR (err u307))
(define-constant VALUE-RANGE-ERROR (err u304))
(define-constant PERMISSION-DENIED-ERROR (err u305))
(define-constant FORMAT-VIOLATION-ERROR (err u303))

;; -----------------------------
;; Primary Configuration
;; -----------------------------

;; Protocol deployment authority identifier
(define-constant PROTOCOL-DEPLOYER tx-sender)

;; -----------------------------
;; Storage Infrastructure
;; -----------------------------

;; Asset viewing authorization registry
(define-map access-control-matrix
  { asset-identifier: uint, viewer-principal: principal }
  { access-authorized: bool }
)

;; Registry counter for tracking total registered assets
(define-data-var total-asset-registry uint u0)

;; Core asset information storage mechanism
(define-map primary-asset-database
  { asset-identifier: uint }
  {
    asset-designation: (string-ascii 64),
    guardian-principal: principal,
    value-assessment: uint,
    registration-height: uint,
    description-text: (string-ascii 128),
    category-tags: (list 10 (string-ascii 32))
  }
)

;; -----------------------------
;; Internal Validation Logic
;; -----------------------------

;; Check if asset exists in primary database
(define-private (asset-record-exists? (target-asset-id uint))
  (is-some (map-get? primary-asset-database { asset-identifier: target-asset-id }))
)

;; Verify single category tag meets requirements
(define-private (category-tag-valid? (tag-content (string-ascii 32)))
  (and 
    (> (len tag-content) u0)
    (< (len tag-content) u33)
  )
)

;; Validate complete category tag collection
(define-private (category-collection-valid? (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter category-tag-valid? tag-collection)) (len tag-collection))
  )
)

;; Text content boundary validation utility
(define-private (text-length-check (input-text (string-ascii 64)) (min-chars uint) (max-chars uint))
  (and 
    (>= (len input-text) min-chars)
    (<= (len input-text) max-chars)
  )
)

;; Confirm guardian ownership of specific asset
(define-private (verify-asset-ownership? (target-asset-id uint) (potential-owner principal))
  (match (map-get? primary-asset-database { asset-identifier: target-asset-id })
    asset-details (is-eq (get guardian-principal asset-details) potential-owner)
    false
  )
)

;; Extract value assessment from asset record
(define-private (get-asset-valuation (target-asset-id uint))
  (default-to u0 
    (get value-assessment 
      (map-get? primary-asset-database { asset-identifier: target-asset-id })
    )
  )
)

;; Increment registry counter and return previous value
(define-private (increment-asset-counter)
  (let ((previous-count (var-get total-asset-registry)))
    (var-set total-asset-registry (+ previous-count u1))
    (ok previous-count)
  )
)

;; -----------------------------
;; External Interface Functions
;; -----------------------------

;; Create new asset entry in registry system
(define-public (create-new-asset (name-designation (string-ascii 64)) (assessment-value uint) (asset-description (string-ascii 128)) (tag-categories (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-number (+ (var-get total-asset-registry) u1))
    )
    ;; Comprehensive input parameter validation
    (asserts! (and (> (len name-designation) u0) (< (len name-designation) u65)) FORMAT-VIOLATION-ERROR)
    (asserts! (and (> assessment-value u0) (< assessment-value u1000000000)) VALUE-RANGE-ERROR)
    (asserts! (and (> (len asset-description) u0) (< (len asset-description) u129)) FORMAT-VIOLATION-ERROR)
    (asserts! (category-collection-valid? tag-categories) FORMAT-VIOLATION-ERROR)

    ;; Store asset information in primary database
    (map-insert primary-asset-database
      { asset-identifier: next-asset-number }
      {
        asset-designation: name-designation,
        guardian-principal: tx-sender,
        value-assessment: assessment-value,
        registration-height: block-height,
        description-text: asset-description,
        category-tags: tag-categories
      }
    )

    ;; Grant initial access permissions to creator
    (map-insert access-control-matrix
      { asset-identifier: next-asset-number, viewer-principal: tx-sender }
      { access-authorized: true }
    )

    ;; Update global asset counter
    (var-set total-asset-registry next-asset-number)
    (ok next-asset-number)
  )
)

;; Retrieve asset description from database
(define-public (get-asset-description (target-asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? primary-asset-database { asset-identifier: target-asset-id }) ARTIFACT-MISSING-ERROR))
    )
    (ok (get description-text asset-record))
  )
)

;; Check viewer access authorization status
(define-public (check-viewer-authorization (target-asset-id uint) (viewer-account principal))
  (let
    (
      (authorization-entry (map-get? access-control-matrix { asset-identifier: target-asset-id, viewer-principal: viewer-account }))
    )
    (ok (is-some authorization-entry))
  )
)

;; Count total category tags for asset
(define-public (count-asset-categories (target-asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? primary-asset-database { asset-identifier: target-asset-id }) ARTIFACT-MISSING-ERROR))
    )
    (ok (len (get category-tags asset-record)))
  )
)

;; Validate designation format compliance
(define-public (check-designation-format (designation-input (string-ascii 64)))
  (ok (and (> (len designation-input) u0) (<= (len designation-input) u64)))
)

;; Transfer asset guardianship to new principal
(define-public (transfer-asset-guardianship (target-asset-id uint) (new-guardian-principal principal))
  (let
    (
      (current-asset-data (unwrap! (map-get? primary-asset-database { asset-identifier: target-asset-id }) ARTIFACT-MISSING-ERROR))
    )
    (asserts! (asset-record-exists? target-asset-id) ARTIFACT-MISSING-ERROR)
    (asserts! (is-eq (get guardian-principal current-asset-data) tx-sender) PERMISSION-DENIED-ERROR)

    ;; Update database with new guardian information
    (map-set primary-asset-database
      { asset-identifier: target-asset-id }
      (merge current-asset-data { guardian-principal: new-guardian-principal })
    )
    (ok true)
  )
)

;; Modify existing asset record parameters
(define-public (update-asset-parameters (target-asset-id uint) (updated-designation (string-ascii 64)) (updated-assessment uint) (updated-description (string-ascii 128)) (updated-categories (list 10 (string-ascii 32))))
  (let
    (
      (existing-asset-data (unwrap! (map-get? primary-asset-database { asset-identifier: target-asset-id }) ARTIFACT-MISSING-ERROR))
    )
    ;; Execute comprehensive parameter validation
    (asserts! (asset-record-exists? target-asset-id) ARTIFACT-MISSING-ERROR)
    (asserts! (is-eq (get guardian-principal existing-asset-data) tx-sender) PERMISSION-DENIED-ERROR)
    (asserts! (and (> (len updated-designation) u0) (< (len updated-designation) u65)) FORMAT-VIOLATION-ERROR)
    (asserts! (and (> updated-assessment u0) (< updated-assessment u1000000000)) VALUE-RANGE-ERROR)
    (asserts! (and (> (len updated-description) u0) (< (len updated-description) u129)) FORMAT-VIOLATION-ERROR)
    (asserts! (category-collection-valid? updated-categories) FORMAT-VIOLATION-ERROR)

    ;; Apply updates to database record
    (map-set primary-asset-database
      { asset-identifier: target-asset-id }
      (merge existing-asset-data { 
        asset-designation: updated-designation, 
        value-assessment: updated-assessment, 
        description-text: updated-description, 
        category-tags: updated-categories 
      })
    )
    (ok true)
  )
)

;; Permanently remove asset from registry
(define-public (remove-asset-from-registry (target-asset-id uint))
  (let
    (
      (asset-to-remove (unwrap! (map-get? primary-asset-database { asset-identifier: target-asset-id }) ARTIFACT-MISSING-ERROR))
    )
    (asserts! (asset-record-exists? target-asset-id) ARTIFACT-MISSING-ERROR)
    (asserts! (is-eq (get guardian-principal asset-to-remove) tx-sender) PERMISSION-DENIED-ERROR)

    ;; Execute permanent removal from database
    (map-delete primary-asset-database { asset-identifier: target-asset-id })
    (ok true)
  )
)

