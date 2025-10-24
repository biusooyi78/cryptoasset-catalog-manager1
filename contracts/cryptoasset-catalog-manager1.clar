;; cryptoasset-catalog-manager

;; ========================================
;; CONSTANT ERROR CODE DECLARATIONS
;; ========================================
(define-constant ERR_ITEM_MISSING (err u401))
(define-constant ERR_ITEM_EXISTS (err u402))
(define-constant ERR_INVALID_NAME (err u403))
(define-constant ERR_WEIGHT_INVALID (err u404))
(define-constant ERR_UNAUTHORIZED (err u405))
(define-constant ERR_INVALID_SECTOR (err u406))
(define-constant ERR_OPERATION_BLOCKED (err u407))
(define-constant ERR_NO_ACCESS (err u408))
(define-constant ERR_BAD_CREDENTIALS (err u409))
(define-constant ERR_PRINCIPAL_ERROR (err u410))
(define-constant ERR_ALREADY_FAVORITED (err u411))
(define-constant ERR_NOT_IN_FAVORITES (err u412))

;; ========================================
;; DATA VARIABLE INITIALIZATION
;; ========================================
(define-constant CONTRACT_DEPLOYER tx-sender)
(define-data-var item-counter uint u0)

;; ========================================
;; PRIMARY DATA STRUCTURE MAPPINGS
;; ========================================

(define-map asset-storage-map
  { item-id: uint }
  {
    asset-title: (string-ascii 64),
    owner-principal: principal,
    mass-value: uint,
    registration-height: uint,
    location-identifier: (string-ascii 32),
    metadata-info: (string-ascii 128),
    classification-list: (list 10 (string-ascii 32))
  }
)

(define-map owner-favorites-map
  { owner-principal: principal, item-id: uint }
  {
    added-at-block: uint,
    updated-at-block: uint
  }
)

(define-map permission-registry-map
  { item-id: uint, accessor-principal: principal }
  { 
    is-permitted: bool,
    granted-by: principal,
    granted-at-height: uint
  }
)

;; ========================================
;; PRIVATE HELPER FUNCTION DEFINITIONS
;; ========================================

(define-private (check-access-permission (item-id uint) (accessor principal))
  (match (map-get? permission-registry-map { item-id: item-id, accessor-principal: accessor })
    perm-data (get is-permitted perm-data)
    false
  )
)

(define-private (is-in-favorites (item-id uint) (owner principal))
  (is-some (map-get? owner-favorites-map { owner-principal: owner, item-id: item-id }))
)

(define-private (does-asset-exist (item-id uint))
  (is-some (map-get? asset-storage-map { item-id: item-id }))
)

(define-private (is-owner-of-asset (item-id uint) (owner principal))
  (match (map-get? asset-storage-map { item-id: item-id })
    asset-data (is-eq (get owner-principal asset-data) owner)
    false
  )
)

(define-private (is-valid-principal (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; ========================================
;; TAG VALIDATION FUNCTIONS
;; ========================================

(define-private (is-tag-valid (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

(define-private (are-tags-valid (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter is-tag-valid tags)) (len tags))
  )
)

;; ========================================
;; PUBLIC INTERFACE FUNCTIONS
;; ========================================

(define-public (register-new-asset (asset-title (string-ascii 64)) (mass uint) (location (string-ascii 32)) 
                                    (metadata (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (new-id (+ (var-get item-counter) u1))
    )
    (asserts! (> (len asset-title) u0) ERR_INVALID_NAME)
    (asserts! (< (len asset-title) u65) ERR_INVALID_NAME)
    (asserts! (> mass u0) ERR_WEIGHT_INVALID)
    (asserts! (< mass u1000000000) ERR_WEIGHT_INVALID)
    (asserts! (> (len location) u0) ERR_INVALID_SECTOR)
    (asserts! (< (len location) u33) ERR_INVALID_SECTOR)
    (asserts! (> (len metadata) u0) ERR_INVALID_NAME)
    (asserts! (< (len metadata) u129) ERR_INVALID_NAME)
    (asserts! (are-tags-valid tags) ERR_INVALID_NAME)

    (map-insert asset-storage-map
      { item-id: new-id }
      {
        asset-title: asset-title,
        owner-principal: tx-sender,
        mass-value: mass,
        registration-height: block-height,
        location-identifier: location,
        metadata-info: metadata,
        classification-list: tags
      }
    )

    (map-insert permission-registry-map
      { item-id: new-id, accessor-principal: tx-sender }
      { 
        is-permitted: true,
        granted-by: tx-sender,
        granted-at-height: block-height
      }
    )
    (var-set item-counter new-id)
    (ok new-id)
  )
)

;; ========================================
;; FAVORITES MANAGEMENT INTERFACE
;; ========================================

(define-public (add-to-favorites (item-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-storage-map { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (does-asset-exist item-id) ERR_ITEM_MISSING)
    (asserts! (check-access-permission item-id tx-sender) ERR_NO_ACCESS)
    (asserts! (not (is-in-favorites item-id tx-sender)) ERR_ALREADY_FAVORITED)

    (map-insert owner-favorites-map
      { owner-principal: tx-sender, item-id: item-id }
      {
        added-at-block: block-height,
        updated-at-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (remove-from-favorites (item-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-storage-map { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (does-asset-exist item-id) ERR_ITEM_MISSING)
    (asserts! (is-in-favorites item-id tx-sender) ERR_NOT_IN_FAVORITES)

    (map-delete owner-favorites-map { owner-principal: tx-sender, item-id: item-id })
    (ok true)
  )
)

(define-read-only (is-favorited (item-id uint))
  (ok (is-in-favorites item-id tx-sender))
)

;; ========================================
;; PERMISSION MANAGEMENT INTERFACE
;; ========================================

(define-public (grant-access (item-id uint) (accessor principal))
  (let
    (
      (asset-data (unwrap! (map-get? asset-storage-map { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (does-asset-exist item-id) ERR_ITEM_MISSING)
    (asserts! (is-owner-of-asset item-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq accessor tx-sender)) ERR_BAD_CREDENTIALS)

    (map-set permission-registry-map
      { item-id: item-id, accessor-principal: accessor }
      { 
        is-permitted: true,
        granted-by: tx-sender,
        granted-at-height: block-height
      }
    )
    (ok true)
  )
)

(define-public (revoke-access (item-id uint) (accessor principal))
  (let
    (
      (asset-data (unwrap! (map-get? asset-storage-map { item-id: item-id }) ERR_ITEM_MISSING))
      (perm-data (unwrap! (map-get? permission-registry-map { item-id: item-id, accessor-principal: accessor }) ERR_UNAUTHORIZED))
    )
    (asserts! (does-asset-exist item-id) ERR_ITEM_MISSING)
    (asserts! (is-owner-of-asset item-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq accessor tx-sender)) ERR_BAD_CREDENTIALS)

    (map-delete permission-registry-map { item-id: item-id, accessor-principal: accessor })
    (if (is-in-favorites item-id accessor)
      (map-delete owner-favorites-map { owner-principal: accessor, item-id: item-id })
      true
    )
    (ok true)
  )
)

(define-read-only (has-access (item-id uint) (accessor principal))
  (ok (check-access-permission item-id accessor))
)

;; ========================================
;; OWNERSHIP TRANSFER FUNCTIONS
;; ========================================

(define-public (transfer-ownership (item-id uint) (new-owner principal))
  (let
    (
      (asset-data (unwrap! (map-get? asset-storage-map { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (does-asset-exist item-id) ERR_ITEM_MISSING)
    (asserts! (is-owner-of-asset item-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq new-owner tx-sender)) ERR_BAD_CREDENTIALS)
    (asserts! (is-valid-principal new-owner) ERR_PRINCIPAL_ERROR)

    (map-set asset-storage-map
      { item-id: item-id }
      (merge asset-data { owner-principal: new-owner })
    )

    (map-set permission-registry-map
      { item-id: item-id, accessor-principal: new-owner }
      {
        is-permitted: true,
        granted-by: tx-sender,
        granted-at-height: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; ASSET MODIFICATION FUNCTIONS
;; ========================================

(define-public (update-asset-details (item-id uint) (new-title (string-ascii 64)) (new-mass uint) 
                                      (new-location (string-ascii 32)) (new-metadata (string-ascii 128)) 
                                      (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (asset-data (unwrap! (map-get? asset-storage-map { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (does-asset-exist item-id) ERR_ITEM_MISSING)
    (asserts! (is-eq (get owner-principal asset-data) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> (len new-title) u0) ERR_INVALID_NAME)
    (asserts! (< (len new-title) u65) ERR_INVALID_NAME)
    (asserts! (> new-mass u0) ERR_WEIGHT_INVALID)
    (asserts! (< new-mass u1000000000) ERR_WEIGHT_INVALID)
    (asserts! (> (len new-location) u0) ERR_INVALID_SECTOR)
    (asserts! (< (len new-location) u33) ERR_INVALID_SECTOR)
    (asserts! (> (len new-metadata) u0) ERR_INVALID_NAME)
    (asserts! (< (len new-metadata) u129) ERR_INVALID_NAME)
    (asserts! (are-tags-valid new-tags) ERR_INVALID_NAME)

    (map-set asset-storage-map
      { item-id: item-id }
      (merge asset-data { 
        asset-title: new-title, 
        mass-value: new-mass, 
        location-identifier: new-location, 
        metadata-info: new-metadata, 
        classification-list: new-tags 
      })
    )
    (ok true)
  )
)

(define-public (delete-asset (item-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-storage-map { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (does-asset-exist item-id) ERR_ITEM_MISSING)
    (asserts! (is-eq (get owner-principal asset-data) tx-sender) ERR_UNAUTHORIZED)

    (map-delete asset-storage-map { item-id: item-id })
    (ok true)
  )
)

;; ========================================
;; ADVANCED SECURITY OPERATIONS
;; ========================================

(define-public (perform-security-check (item-id uint) (verification-code uint) (operation-type (string-ascii 32)))
  (let
    (
      (asset-data (unwrap! (map-get? asset-storage-map { item-id: item-id }) ERR_ITEM_MISSING))
      (perm-data (unwrap! (map-get? permission-registry-map { item-id: item-id, accessor-principal: tx-sender }) ERR_NO_ACCESS))
      (computed-hash (+ item-id block-height (get mass-value asset-data)))
    )
    (asserts! (does-asset-exist item-id) ERR_ITEM_MISSING)
    (asserts! (check-access-permission item-id tx-sender) ERR_NO_ACCESS)
    (asserts! (> (len operation-type) u0) ERR_INVALID_NAME)
    (asserts! (< (len operation-type) u33) ERR_INVALID_NAME)
    (asserts! (> verification-code u0) ERR_BAD_CREDENTIALS)

    (asserts! (is-eq (mod computed-hash u1000) (mod verification-code u1000)) ERR_BAD_CREDENTIALS)

    (map-set permission-registry-map
      { item-id: item-id, accessor-principal: tx-sender }
      (merge perm-data { granted-at-height: block-height })
    )

    (ok computed-hash)
  )
)

(define-public (create-activity-log (item-id uint) (activity-type (string-ascii 32)) (activity-note (string-ascii 96)))
  (let
    (
      (asset-data (unwrap! (map-get? asset-storage-map { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (does-asset-exist item-id) ERR_ITEM_MISSING)
    (asserts! (check-access-permission item-id tx-sender) ERR_NO_ACCESS)
    (asserts! (> (len activity-type) u0) ERR_INVALID_NAME)
    (asserts! (< (len activity-type) u33) ERR_INVALID_NAME)
    (asserts! (> (len activity-note) u0) ERR_INVALID_NAME)
    (asserts! (< (len activity-note) u97) ERR_INVALID_NAME)

    (map-set permission-registry-map
      { item-id: item-id, accessor-principal: tx-sender }
      { 
        is-permitted: true,
        granted-by: tx-sender,
        granted-at-height: block-height
      }
    )

    (ok block-height)
  )
)

(define-public (verify-asset-integrity (item-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-storage-map { item-id: item-id }) ERR_ITEM_MISSING))
      (owner-perm (map-get? permission-registry-map { item-id: item-id, accessor-principal: (get owner-principal asset-data) }))
    )
    (asserts! (does-asset-exist item-id) ERR_ITEM_MISSING)
    (asserts! (is-owner-of-asset item-id tx-sender) ERR_UNAUTHORIZED)

    (asserts! (is-some owner-perm) ERR_NO_ACCESS)
    (asserts! (and (> (len (get asset-title asset-data)) u0) (< (len (get asset-title asset-data)) u65)) ERR_INVALID_NAME)
    (asserts! (and (> (get mass-value asset-data) u0) (< (get mass-value asset-data) u1000000000)) ERR_WEIGHT_INVALID)
    (asserts! (and (> (len (get location-identifier asset-data)) u0) (< (len (get location-identifier asset-data)) u33)) ERR_INVALID_SECTOR)
    (asserts! (and (> (len (get metadata-info asset-data)) u0) (< (len (get metadata-info asset-data)) u129)) ERR_INVALID_NAME)
    (asserts! (are-tags-valid (get classification-list asset-data)) ERR_INVALID_NAME)

    (ok true)
  )
)

(define-public (admin-override-ownership (item-id uint) (new-owner principal) (justification (string-ascii 64)))
  (let
    (
      (asset-data (unwrap! (map-get? asset-storage-map { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (is-eq tx-sender CONTRACT_DEPLOYER) ERR_UNAUTHORIZED)
    (asserts! (does-asset-exist item-id) ERR_ITEM_MISSING)
    (asserts! (is-valid-principal new-owner) ERR_PRINCIPAL_ERROR)
    (asserts! (> (len justification) u0) ERR_INVALID_NAME)
    (asserts! (< (len justification) u65) ERR_INVALID_NAME)
    (asserts! (not (is-eq new-owner (get owner-principal asset-data))) ERR_BAD_CREDENTIALS)

    (map-set asset-storage-map
      { item-id: item-id }
      (merge asset-data { owner-principal: new-owner })
    )

    (map-set permission-registry-map
      { item-id: item-id, accessor-principal: new-owner }
      {
        is-permitted: true,
        granted-by: CONTRACT_DEPLOYER,
        granted-at-height: block-height
      }
    )
    (ok true)
  )
)

(define-public (clear-all-permissions (item-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-storage-map { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (does-asset-exist item-id) ERR_ITEM_MISSING)
    (asserts! (is-owner-of-asset item-id tx-sender) ERR_UNAUTHORIZED)

    (map-set permission-registry-map
      { item-id: item-id, accessor-principal: tx-sender }
      { 
        is-permitted: true,
        granted-by: tx-sender,
        granted-at-height: block-height
      }
    )
    (ok true)
  )
)


