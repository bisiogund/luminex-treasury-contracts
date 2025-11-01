;; luminex-treasury

;; ========================================
;; ERROR RESPONSE DEFINITIONS
;; ========================================
(define-constant ERR_ITEM_NOT_FOUND (err u301))
(define-constant ERR_ITEM_ALREADY_EXISTS (err u302))
(define-constant ERR_INVALID_NAME (err u303))
(define-constant ERR_INVALID_MASS (err u304))
(define-constant ERR_UNAUTHORIZED (err u305))
(define-constant ERR_INVALID_SOURCE (err u306))
(define-constant ERR_FORBIDDEN_ACTION (err u307))
(define-constant ERR_VIEW_DENIED (err u308))
(define-constant ERR_BREACH_DETECTED (err u309))
(define-constant ERR_INVALID_OWNER (err u310))
(define-constant ERR_PREFERENCE_EXISTS (err u311))
(define-constant ERR_PREFERENCE_NOT_FOUND (err u312))

;; ========================================
;; OWNERSHIP VERIFICATION MECHANISMS
;; ========================================
(define-private (verify-owner-rights (item-id uint) (owner-address principal))
  (match (map-get? asset-registry { asset-id: item-id })
    asset-data (is-eq (get custodian-address asset-data) owner-address)
    false
  )
)

(define-private (validate-address (owner-address principal))
  (not (is-eq owner-address 'ST000000000000000000002AMW42H))
)

(define-private (check-view-permission (item-id uint) (viewer-address principal))
  (match (map-get? access-control-list { asset-id: item-id, viewer-address: viewer-address })
    access-data (get access-enabled access-data)
    false
  )
)

(define-private (check-preference-exists (item-id uint) (owner-address principal))
  (is-some (map-get? preference-tracker { custodian-address: owner-address, asset-id: item-id }))
)

(define-private (get-asset-mass (item-id uint))
  (default-to u0 
    (get mass-grams 
      (map-get? asset-registry { asset-id: item-id })
    )
  )
)

;; ========================================
;; COUNTER FOR ASSET TRACKING
;; ========================================
(define-data-var asset-counter uint u0)

;; ========================================
;; SUPREME AUTHORITY PRINCIPAL
;; ========================================
(define-constant PROTOCOL_ADMINISTRATOR tx-sender)

;; ========================================
;; PREFERENCE TRACKING STORAGE
;; ========================================
(define-map preference-tracker
  { custodian-address: principal, asset-id: uint }
  {
    preference-timestamp: uint,
    last-update-timestamp: uint
  }
)

;; ========================================
;; ACCESS CONTROL LIST REGISTRY
;; ========================================
(define-map access-control-list
  { asset-id: uint, viewer-address: principal }
  {
    access-enabled: bool,
    grantor-address: principal,
    granted-at-block: uint
  }
)

;; ========================================
;; PRIMARY ASSET STORAGE MAP
;; ========================================
(define-map asset-registry
  { asset-id: uint }
  {
    item-name: (string-ascii 64),
    custodian-address: principal,
    mass-grams: uint,
    registration-block: uint,
    source-location: (string-ascii 32),
    technical-description: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; ========================================
;; ASSET EXISTENCE VALIDATION
;; ========================================
(define-private (asset-exists (item-id uint))
  (is-some (map-get? asset-registry { asset-id: item-id }))
)

;; ========================================
;; PREFERENCE MANAGEMENT FUNCTIONS
;; ========================================

(define-public (add-preference (item-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-registry { asset-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (asset-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (check-view-permission item-id tx-sender) ERR_VIEW_DENIED)
    (asserts! (not (check-preference-exists item-id tx-sender)) ERR_PREFERENCE_EXISTS)

    (map-insert preference-tracker
      { custodian-address: tx-sender, asset-id: item-id }
      {
        preference-timestamp: block-height,
        last-update-timestamp: block-height
      }
    )
    (ok true)
  )
)

(define-public (remove-preference (item-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-registry { asset-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (asset-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (check-preference-exists item-id tx-sender) ERR_PREFERENCE_NOT_FOUND)

    (map-delete preference-tracker { custodian-address: tx-sender, asset-id: item-id })
    (ok true)
  )
)

(define-read-only (get-preference-status (item-id uint))
  (ok (check-preference-exists item-id tx-sender))
)

;; ========================================
;; ASSET REGISTRATION FUNCTIONALITY
;; ========================================

(define-public (create-asset (name (string-ascii 64)) (mass uint) (source (string-ascii 32)) 
                             (description (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (new-asset-id (+ (var-get asset-counter) u1))
    )
    (asserts! (> (len name) u0) ERR_INVALID_NAME)
    (asserts! (< (len name) u65) ERR_INVALID_NAME)
    (asserts! (> mass u0) ERR_INVALID_MASS)
    (asserts! (< mass u1000000000) ERR_INVALID_MASS)
    (asserts! (> (len source) u0) ERR_INVALID_SOURCE)
    (asserts! (< (len source) u33) ERR_INVALID_SOURCE)
    (asserts! (> (len description) u0) ERR_INVALID_NAME)
    (asserts! (< (len description) u129) ERR_INVALID_NAME)
    (asserts! (validate-tag-collection tags) ERR_INVALID_NAME)

    (map-insert asset-registry
      { asset-id: new-asset-id }
      {
        item-name: name,
        custodian-address: tx-sender,
        mass-grams: mass,
        registration-block: block-height,
        source-location: source,
        technical-description: description,
        classification-tags: tags
      }
    )

    (map-insert access-control-list
      { asset-id: new-asset-id, viewer-address: tx-sender }
      { 
        access-enabled: true,
        grantor-address: tx-sender,
        granted-at-block: block-height
      }
    )
    (var-set asset-counter new-asset-id)
    (ok new-asset-id)
  )
)

;; ========================================
;; ASSET MODIFICATION OPERATIONS
;; ========================================

(define-public (update-asset-details (item-id uint) (new-name (string-ascii 64)) (new-mass uint) 
                                     (new-source (string-ascii 32)) (new-description (string-ascii 128)) 
                                     (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (asset-data (unwrap! (map-get? asset-registry { asset-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (asset-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-eq (get custodian-address asset-data) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> (len new-name) u0) ERR_INVALID_NAME)
    (asserts! (< (len new-name) u65) ERR_INVALID_NAME)
    (asserts! (> new-mass u0) ERR_INVALID_MASS)
    (asserts! (< new-mass u1000000000) ERR_INVALID_MASS)
    (asserts! (> (len new-source) u0) ERR_INVALID_SOURCE)
    (asserts! (< (len new-source) u33) ERR_INVALID_SOURCE)
    (asserts! (> (len new-description) u0) ERR_INVALID_NAME)
    (asserts! (< (len new-description) u129) ERR_INVALID_NAME)
    (asserts! (validate-tag-collection new-tags) ERR_INVALID_NAME)

    (map-set asset-registry
      { asset-id: item-id }
      (merge asset-data { 
        item-name: new-name, 
        mass-grams: new-mass, 
        source-location: new-source, 
        technical-description: new-description, 
        classification-tags: new-tags 
      })
    )
    (ok true)
  )
)

(define-public (delete-asset (item-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-registry { asset-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (asset-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-eq (get custodian-address asset-data) tx-sender) ERR_UNAUTHORIZED)

    (map-delete asset-registry { asset-id: item-id })
    (ok true)
  )
)

;; ========================================
;; OWNERSHIP TRANSFER MECHANICS
;; ========================================

(define-public (transfer-ownership (item-id uint) (new-owner principal))
  (let
    (
      (asset-data (unwrap! (map-get? asset-registry { asset-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (asset-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (verify-owner-rights item-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq new-owner tx-sender)) ERR_BREACH_DETECTED)
    (asserts! (validate-address new-owner) ERR_INVALID_OWNER)

    (map-set asset-registry
      { asset-id: item-id }
      (merge asset-data { custodian-address: new-owner })
    )

    (map-set access-control-list
      { asset-id: item-id, viewer-address: new-owner }
      {
        access-enabled: true,
        grantor-address: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; ACCESS PERMISSION CONTROLS
;; ========================================

(define-public (grant-view-access (item-id uint) (viewer principal))
  (let
    (
      (asset-data (unwrap! (map-get? asset-registry { asset-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (asset-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (verify-owner-rights item-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq viewer tx-sender)) ERR_BREACH_DETECTED)

    (map-set access-control-list
      { asset-id: item-id, viewer-address: viewer }
      { 
        access-enabled: true,
        grantor-address: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (revoke-view-access (item-id uint) (viewer principal))
  (let
    (
      (asset-data (unwrap! (map-get? asset-registry { asset-id: item-id }) ERR_ITEM_NOT_FOUND))
      (access-data (unwrap! (map-get? access-control-list { asset-id: item-id, viewer-address: viewer }) ERR_UNAUTHORIZED))
    )
    (asserts! (asset-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (verify-owner-rights item-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq viewer tx-sender)) ERR_BREACH_DETECTED)

    (map-delete access-control-list { asset-id: item-id, viewer-address: viewer })
    (if (check-preference-exists item-id viewer)
      (map-delete preference-tracker { custodian-address: viewer, asset-id: item-id })
      true
    )
    (ok true)
  )
)


;; ========================================
;; TAG VALIDATION LOGIC
;; ========================================
(define-private (validate-single-tag (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

(define-private (validate-tag-collection (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter validate-single-tag tag-list)) (len tag-list))
  )
)

;; ========================================
;; ADVANCED SECURITY OPERATIONS
;; ========================================

(define-public (perform-security-verification (item-id uint) (security-token uint) (operation-label (string-ascii 32)))
  (let
    (
      (asset-data (unwrap! (map-get? asset-registry { asset-id: item-id }) ERR_ITEM_NOT_FOUND))
      (access-data (unwrap! (map-get? access-control-list { asset-id: item-id, viewer-address: tx-sender }) ERR_VIEW_DENIED))
      (verification-hash (+ item-id block-height (get mass-grams asset-data)))
    )
    (asserts! (asset-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (check-view-permission item-id tx-sender) ERR_VIEW_DENIED)
    (asserts! (> (len operation-label) u0) ERR_INVALID_NAME)
    (asserts! (< (len operation-label) u33) ERR_INVALID_NAME)
    (asserts! (> security-token u0) ERR_BREACH_DETECTED)

    (asserts! (is-eq (mod verification-hash u1000) (mod security-token u1000)) ERR_BREACH_DETECTED)

    (map-set access-control-list
      { asset-id: item-id, viewer-address: tx-sender }
      (merge access-data { granted-at-block: block-height })
    )

    (ok verification-hash)
  )
)

(define-public (log-access-event (item-id uint) (event-type (string-ascii 32)) (event-notes (string-ascii 96)))
  (let
    (
      (asset-data (unwrap! (map-get? asset-registry { asset-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (asset-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (check-view-permission item-id tx-sender) ERR_VIEW_DENIED)
    (asserts! (> (len event-type) u0) ERR_INVALID_NAME)
    (asserts! (< (len event-type) u33) ERR_INVALID_NAME)
    (asserts! (> (len event-notes) u0) ERR_INVALID_NAME)
    (asserts! (< (len event-notes) u97) ERR_INVALID_NAME)

    (map-set access-control-list
      { asset-id: item-id, viewer-address: tx-sender }
      { 
        access-enabled: true,
        grantor-address: tx-sender,
        granted-at-block: block-height
      }
    )

    (ok block-height)
  )
)

(define-public (verify-asset-integrity (item-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-registry { asset-id: item-id }) ERR_ITEM_NOT_FOUND))
      (owner-access (map-get? access-control-list { asset-id: item-id, viewer-address: (get custodian-address asset-data) }))
    )
    (asserts! (asset-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (verify-owner-rights item-id tx-sender) ERR_UNAUTHORIZED)

    (asserts! (is-some owner-access) ERR_VIEW_DENIED)
    (asserts! (and (> (len (get item-name asset-data)) u0) (< (len (get item-name asset-data)) u65)) ERR_INVALID_NAME)
    (asserts! (and (> (get mass-grams asset-data) u0) (< (get mass-grams asset-data) u1000000000)) ERR_INVALID_MASS)
    (asserts! (and (> (len (get source-location asset-data)) u0) (< (len (get source-location asset-data)) u33)) ERR_INVALID_SOURCE)
    (asserts! (and (> (len (get technical-description asset-data)) u0) (< (len (get technical-description asset-data)) u129)) ERR_INVALID_NAME)
    (asserts! (validate-tag-collection (get classification-tags asset-data)) ERR_INVALID_NAME)

    (ok true)
  )
)

(define-public (emergency-ownership-override (item-id uint) (new-custodian principal) (override-reason (string-ascii 64)))
  (let
    (
      (asset-data (unwrap! (map-get? asset-registry { asset-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender PROTOCOL_ADMINISTRATOR) ERR_UNAUTHORIZED)
    (asserts! (asset-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (validate-address new-custodian) ERR_INVALID_OWNER)
    (asserts! (> (len override-reason) u0) ERR_INVALID_NAME)
    (asserts! (< (len override-reason) u65) ERR_INVALID_NAME)
    (asserts! (not (is-eq new-custodian (get custodian-address asset-data))) ERR_BREACH_DETECTED)

    (map-set asset-registry
      { asset-id: item-id }
      (merge asset-data { custodian-address: new-custodian })
    )

    (map-set access-control-list
      { asset-id: item-id, viewer-address: new-custodian }
      {
        access-enabled: true,
        grantor-address: PROTOCOL_ADMINISTRATOR,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (revoke-all-access-permissions (item-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-registry { asset-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (asset-exists item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (verify-owner-rights item-id tx-sender) ERR_UNAUTHORIZED)

    (map-set access-control-list
      { asset-id: item-id, viewer-address: tx-sender }
      { 
        access-enabled: true,
        grantor-address: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)


