;; meteor-treasure-tracker

;; ========================================
;; CONSTANT ERROR CODE DEFINITIONS
;; ========================================
(define-constant ERR_ITEM_MISSING (err u401))
(define-constant ERR_ITEM_EXISTS (err u402))
(define-constant ERR_INVALID_NAME (err u403))
(define-constant ERR_WEIGHT_INVALID (err u404))
(define-constant ERR_UNAUTHORIZED (err u405))
(define-constant ERR_SECTOR_INVALID (err u406))
(define-constant ERR_DISABLED_FEATURE (err u407))
(define-constant ERR_FORBIDDEN (err u408))
(define-constant ERR_BAD_CREDENTIALS (err u409))
(define-constant ERR_INVALID_ENTITY (err u410))
(define-constant ERR_ALREADY_FAVORITED (err u411))
(define-constant ERR_NO_FAVORITES (err u412))

;; ========================================
;; DATA VARIABLES AND ADMIN SETTINGS
;; ========================================
(define-data-var item-counter uint u0)
(define-constant CONTRACT_OWNER tx-sender)

;; ========================================
;; PRIMARY DATA MAP STRUCTURES
;; ========================================

(define-map treasure-records
  { item-id: uint }
  {
    item-title: (string-ascii 64),
    owner-principal: principal,
    mass-value: uint,
    registered-height: uint,
    location-zone: (string-ascii 32),
    metadata-info: (string-ascii 128),
    label-set: (list 10 (string-ascii 32))
  }
)

(define-map owner-favorites
  { owner-principal: principal, item-id: uint }
  {
    added-at: uint,
    updated-at: uint
  }
)

(define-map access-permissions
  { item-id: uint, accessor-principal: principal }
  { 
    can-view: bool,
    granted-by: principal,
    permission-height: uint
  }
)


;; ========================================
;; TAG VALIDATION UTILITIES
;; ========================================

(define-private (is-valid-label (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

(define-private (validate-label-list (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter is-valid-label tags)) (len tags))
  )
)


;; ========================================
;; PRIVATE HELPER FUNCTIONS
;; ========================================


(define-private (check-in-favorites (item-id uint) (owner principal))
  (is-some (map-get? owner-favorites { owner-principal: owner, item-id: item-id }))
)

(define-private (get-item-mass (item-id uint))
  (default-to u0 
    (get mass-value 
      (map-get? treasure-records { item-id: item-id })
    )
  )
)


(define-private (item-exists (item-id uint))
  (is-some (map-get? treasure-records { item-id: item-id }))
)

(define-private (is-item-owner (item-id uint) (claimer principal))
  (match (map-get? treasure-records { item-id: item-id })
    data (is-eq (get owner-principal data) claimer)
    false
  )
)

(define-private (valid-principal (entity principal))
  (not (is-eq entity 'ST000000000000000000002AMW42H))
)

(define-private (check-can-view (item-id uint) (viewer principal))
  (match (map-get? access-permissions { item-id: item-id, accessor-principal: viewer })
    perms (get can-view perms)
    false
  )
)

;; ========================================
;; OWNERSHIP TRANSFER FUNCTION
;; ========================================

(define-public (transfer-ownership (item-id uint) (new-owner principal))
  (let
    (
      (data (unwrap! (map-get? treasure-records { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (is-item-owner item-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq new-owner tx-sender)) ERR_BAD_CREDENTIALS)
    (asserts! (valid-principal new-owner) ERR_INVALID_ENTITY)

    (map-set treasure-records
      { item-id: item-id }
      (merge data { owner-principal: new-owner })
    )

    (map-set access-permissions
      { item-id: item-id, accessor-principal: new-owner }
      {
        can-view: true,
        granted-by: tx-sender,
        permission-height: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; TREASURE DATA UPDATE FUNCTION
;; ========================================

(define-public (update-treasure-info (item-id uint) (new-title (string-ascii 64)) (new-mass uint) 
                                     (new-zone (string-ascii 32)) (new-info (string-ascii 128)) 
                                     (new-labels (list 10 (string-ascii 32))))
  (let
    (
      (data (unwrap! (map-get? treasure-records { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (is-eq (get owner-principal data) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> (len new-title) u0) ERR_INVALID_NAME)
    (asserts! (< (len new-title) u65) ERR_INVALID_NAME)
    (asserts! (> new-mass u0) ERR_WEIGHT_INVALID)
    (asserts! (< new-mass u1000000000) ERR_WEIGHT_INVALID)
    (asserts! (> (len new-zone) u0) ERR_SECTOR_INVALID)
    (asserts! (< (len new-zone) u33) ERR_SECTOR_INVALID)
    (asserts! (> (len new-info) u0) ERR_INVALID_NAME)
    (asserts! (< (len new-info) u129) ERR_INVALID_NAME)
    (asserts! (validate-label-list new-labels) ERR_INVALID_NAME)

    (map-set treasure-records
      { item-id: item-id }
      (merge data { 
        item-title: new-title, 
        mass-value: new-mass, 
        location-zone: new-zone, 
        metadata-info: new-info, 
        label-set: new-labels 
      })
    )
    (ok true)
  )
)

;; ========================================
;; TREASURE DELETION FUNCTION
;; ========================================

(define-public (delete-treasure (item-id uint))
  (let
    (
      (data (unwrap! (map-get? treasure-records { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (is-eq (get owner-principal data) tx-sender) ERR_UNAUTHORIZED)

    (map-delete treasure-records { item-id: item-id })
    (ok true)
  )
)


;; ========================================
;; TREASURE REGISTRATION FUNCTION
;; ========================================

(define-public (register-new-treasure (item-title (string-ascii 64)) (mass uint) (zone (string-ascii 32)) 
                                      (info (string-ascii 128)) (labels (list 10 (string-ascii 32))))
  (let
    (
      (new-id (+ (var-get item-counter) u1))
    )
    (asserts! (> (len item-title) u0) ERR_INVALID_NAME)
    (asserts! (< (len item-title) u65) ERR_INVALID_NAME)
    (asserts! (> mass u0) ERR_WEIGHT_INVALID)
    (asserts! (< mass u1000000000) ERR_WEIGHT_INVALID)
    (asserts! (> (len zone) u0) ERR_SECTOR_INVALID)
    (asserts! (< (len zone) u33) ERR_SECTOR_INVALID)
    (asserts! (> (len info) u0) ERR_INVALID_NAME)
    (asserts! (< (len info) u129) ERR_INVALID_NAME)
    (asserts! (validate-label-list labels) ERR_INVALID_NAME)

    (map-insert treasure-records
      { item-id: new-id }
      {
        item-title: item-title,
        owner-principal: tx-sender,
        mass-value: mass,
        registered-height: block-height,
        location-zone: zone,
        metadata-info: info,
        label-set: labels
      }
    )

    (map-insert access-permissions
      { item-id: new-id, accessor-principal: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        permission-height: block-height
      }
    )
    (var-set item-counter new-id)
    (ok new-id)
  )
)

;; ========================================
;; FAVORITE LIST OPERATIONS
;; ========================================

(define-public (add-to-favorites (item-id uint))
  (let
    (
      (data (unwrap! (map-get? treasure-records { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (check-can-view item-id tx-sender) ERR_FORBIDDEN)
    (asserts! (not (check-in-favorites item-id tx-sender)) ERR_ALREADY_FAVORITED)

    (map-insert owner-favorites
      { owner-principal: tx-sender, item-id: item-id }
      {
        added-at: block-height,
        updated-at: block-height
      }
    )
    (ok true)
  )
)

(define-public (remove-from-favorites (item-id uint))
  (let
    (
      (data (unwrap! (map-get? treasure-records { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (check-in-favorites item-id tx-sender) ERR_NO_FAVORITES)

    (map-delete owner-favorites { owner-principal: tx-sender, item-id: item-id })
    (ok true)
  )
)

;; ========================================
;; ACCESS PERMISSION MANAGEMENT
;; ========================================

(define-public (grant-view-permission (item-id uint) (viewer principal))
  (let
    (
      (data (unwrap! (map-get? treasure-records { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (is-item-owner item-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq viewer tx-sender)) ERR_BAD_CREDENTIALS)

    (map-set access-permissions
      { item-id: item-id, accessor-principal: viewer }
      { 
        can-view: true,
        granted-by: tx-sender,
        permission-height: block-height
      }
    )
    (ok true)
  )
)

(define-public (revoke-view-permission (item-id uint) (viewer principal))
  (let
    (
      (data (unwrap! (map-get? treasure-records { item-id: item-id }) ERR_ITEM_MISSING))
      (perms (unwrap! (map-get? access-permissions { item-id: item-id, accessor-principal: viewer }) ERR_UNAUTHORIZED))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (is-item-owner item-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq viewer tx-sender)) ERR_BAD_CREDENTIALS)

    (map-delete access-permissions { item-id: item-id, accessor-principal: viewer })
    (if (check-in-favorites item-id viewer)
      (map-delete owner-favorites { owner-principal: viewer, item-id: item-id })
      true
    )
    (ok true)
  )
)

;; ========================================
;; SECURITY VERIFICATION SYSTEM
;; ========================================

(define-public (perform-security-check (item-id uint) (code uint) (op-desc (string-ascii 32)))
  (let
    (
      (data (unwrap! (map-get? treasure-records { item-id: item-id }) ERR_ITEM_MISSING))
      (perms (unwrap! (map-get? access-permissions { item-id: item-id, accessor-principal: tx-sender }) ERR_FORBIDDEN))
      (hash-value (+ item-id block-height (get mass-value data)))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (check-can-view item-id tx-sender) ERR_FORBIDDEN)
    (asserts! (> (len op-desc) u0) ERR_INVALID_NAME)
    (asserts! (< (len op-desc) u33) ERR_INVALID_NAME)
    (asserts! (> code u0) ERR_BAD_CREDENTIALS)

    (asserts! (is-eq (mod hash-value u1000) (mod code u1000)) ERR_BAD_CREDENTIALS)

    (map-set access-permissions
      { item-id: item-id, accessor-principal: tx-sender }
      (merge perms { permission-height: block-height })
    )

    (ok hash-value)
  )
)

;; ========================================
;; AUDIT TRAIL GENERATION
;; ========================================

(define-public (create-audit-entry (item-id uint) (event-type (string-ascii 32)) (description (string-ascii 96)))
  (let
    (
      (data (unwrap! (map-get? treasure-records { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (check-can-view item-id tx-sender) ERR_FORBIDDEN)
    (asserts! (> (len event-type) u0) ERR_INVALID_NAME)
    (asserts! (< (len event-type) u33) ERR_INVALID_NAME)
    (asserts! (> (len description) u0) ERR_INVALID_NAME)
    (asserts! (< (len description) u97) ERR_INVALID_NAME)

    (map-set access-permissions
      { item-id: item-id, accessor-principal: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        permission-height: block-height
      }
    )

    (ok block-height)
  )
)

;; ========================================
;; INTEGRITY VALIDATION SYSTEM
;; ========================================

(define-public (check-treasure-integrity (item-id uint))
  (let
    (
      (data (unwrap! (map-get? treasure-records { item-id: item-id }) ERR_ITEM_MISSING))
      (owner-perms (map-get? access-permissions { item-id: item-id, accessor-principal: (get owner-principal data) }))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (is-item-owner item-id tx-sender) ERR_UNAUTHORIZED)

    (asserts! (is-some owner-perms) ERR_FORBIDDEN)
    (asserts! (and (> (len (get item-title data)) u0) (< (len (get item-title data)) u65)) ERR_INVALID_NAME)
    (asserts! (and (> (get mass-value data) u0) (< (get mass-value data) u1000000000)) ERR_WEIGHT_INVALID)
    (asserts! (and (> (len (get location-zone data)) u0) (< (len (get location-zone data)) u33)) ERR_SECTOR_INVALID)
    (asserts! (and (> (len (get metadata-info data)) u0) (< (len (get metadata-info data)) u129)) ERR_INVALID_NAME)
    (asserts! (validate-label-list (get label-set data)) ERR_INVALID_NAME)

    (ok true)
  )
)

;; ========================================
;; ADMIN EMERGENCY OVERRIDE
;; ========================================

(define-public (admin-force-transfer (item-id uint) (new-owner principal) (reason (string-ascii 64)))
  (let
    (
      (data (unwrap! (map-get? treasure-records { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (valid-principal new-owner) ERR_INVALID_ENTITY)
    (asserts! (> (len reason) u0) ERR_INVALID_NAME)
    (asserts! (< (len reason) u65) ERR_INVALID_NAME)
    (asserts! (not (is-eq new-owner (get owner-principal data))) ERR_BAD_CREDENTIALS)

    (map-set treasure-records
      { item-id: item-id }
      (merge data { owner-principal: new-owner })
    )

    (map-set access-permissions
      { item-id: item-id, accessor-principal: new-owner }
      {
        can-view: true,
        granted-by: CONTRACT_OWNER,
        permission-height: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; MASS PERMISSION REVOCATION
;; ========================================

(define-public (clear-all-permissions (item-id uint))
  (let
    (
      (data (unwrap! (map-get? treasure-records { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (is-item-owner item-id tx-sender) ERR_UNAUTHORIZED)

    (map-set access-permissions
      { item-id: item-id, accessor-principal: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        permission-height: block-height
      }
    )
    (ok true)
  )
)


