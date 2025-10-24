;; norbital-treasure-vault
;; Decentralized system for managing and tracking valuable cosmic specimens

;; ========================================
;; ERROR CODES
;; ========================================
(define-constant ERR_SPECIMEN_NOT_FOUND (err u301))
(define-constant ERR_SPECIMEN_EXISTS (err u302))
(define-constant ERR_INVALID_NAME (err u303))
(define-constant ERR_INVALID_MASS (err u304))
(define-constant ERR_NOT_AUTHORIZED (err u305))
(define-constant ERR_INVALID_LOCATION (err u306))
(define-constant ERR_OPERATION_BLOCKED (err u307))
(define-constant ERR_NO_ACCESS (err u308))
(define-constant ERR_BAD_CREDENTIALS (err u309))
(define-constant ERR_INVALID_ADDRESS (err u310))
(define-constant ERR_ALREADY_IN_COLLECTION (err u311))
(define-constant ERR_NOT_IN_COLLECTION (err u312))

;; ========================================
;; CONSTANTS
;; ========================================
(define-constant CONTRACT_ADMIN tx-sender)

;; ========================================
;; DATA STORAGE
;; ========================================
(define-data-var specimen-id-counter uint u0)

;; ========================================
;; DATA MAPS
;; ========================================

(define-map specimen-registry
  { specimen-id: uint }
  {
    specimen-name: (string-ascii 64),
    custodian-address: principal,
    mass-value: uint,
    registration-height: uint,
    origin-region: (string-ascii 32),
    metadata-notes: (string-ascii 128),
    category-tags: (list 10 (string-ascii 32))
  }
)

(define-map custodian-collection-tracker
  { custodian-principal: principal, specimen-id: uint }
  {
    added-at-height: uint,
    updated-at-height: uint
  }
)

(define-map permission-ledger
  { specimen-id: uint, accessor-principal: principal }
  { 
    has-access: bool,
    granted-by: principal,
    granted-at-height: uint
  }
)


;; ========================================
;; PRIVATE HELPER FUNCTIONS
;; ========================================

(define-private (does-specimen-exist (specimen-id uint))
  (is-some (map-get? specimen-registry { specimen-id: specimen-id }))
)

(define-private (is-custodian (specimen-id uint) (addr principal))
  (match (map-get? specimen-registry { specimen-id: specimen-id })
    record (is-eq (get custodian-address record) addr)
    false
  )
)


(define-public (validate-specimen-integrity (specimen-id uint))
  (let
    (
      (record (unwrap! (map-get? specimen-registry { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
      (custodian-permission (map-get? permission-ledger { specimen-id: specimen-id, accessor-principal: (get custodian-address record) }))
    )
    (asserts! (does-specimen-exist specimen-id) ERR_SPECIMEN_NOT_FOUND)
    (asserts! (is-custodian specimen-id tx-sender) ERR_NOT_AUTHORIZED)

    (asserts! (is-some custodian-permission) ERR_NO_ACCESS)
    (asserts! (and (> (len (get specimen-name record)) u0) (< (len (get specimen-name record)) u65)) ERR_INVALID_NAME)
    (asserts! (and (> (get mass-value record) u0) (< (get mass-value record) u1000000000)) ERR_INVALID_MASS)
    (asserts! (and (> (len (get origin-region record)) u0) (< (len (get origin-region record)) u33)) ERR_INVALID_LOCATION)
    (asserts! (and (> (len (get metadata-notes record)) u0) (< (len (get metadata-notes record)) u129)) ERR_INVALID_NAME)
    (asserts! (validate-all-tags (get category-tags record)) ERR_INVALID_NAME)

    (ok true)
  )
)

(define-public (emergency-custodian-override (specimen-id uint) (new-custodian principal) (justification (string-ascii 64)))
  (let
    (
      (record (unwrap! (map-get? specimen-registry { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT_ADMIN) ERR_NOT_AUTHORIZED)
    (asserts! (does-specimen-exist specimen-id) ERR_SPECIMEN_NOT_FOUND)
    (asserts! (is-valid-address new-custodian) ERR_INVALID_ADDRESS)
    (asserts! (> (len justification) u0) ERR_INVALID_NAME)
    (asserts! (< (len justification) u65) ERR_INVALID_NAME)
    (asserts! (not (is-eq new-custodian (get custodian-address record))) ERR_BAD_CREDENTIALS)

    (map-set specimen-registry
      { specimen-id: specimen-id }
      (merge record { custodian-address: new-custodian })
    )

    (map-set permission-ledger
      { specimen-id: specimen-id, accessor-principal: new-custodian }
      {
        has-access: true,
        granted-by: CONTRACT_ADMIN,
        granted-at-height: block-height
      }
    )
    (ok true)
  )
)

(define-public (reset-all-permissions (specimen-id uint))
  (let
    (
      (record (unwrap! (map-get? specimen-registry { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    (asserts! (does-specimen-exist specimen-id) ERR_SPECIMEN_NOT_FOUND)
    (asserts! (is-custodian specimen-id tx-sender) ERR_NOT_AUTHORIZED)

    (map-set permission-ledger
      { specimen-id: specimen-id, accessor-principal: tx-sender }
      { 
        has-access: true,
        granted-by: tx-sender,
        granted-at-height: block-height
      }
    )
    (ok true)
  )
)

(define-private (is-valid-address (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

(define-private (has-viewing-access (specimen-id uint) (addr principal))
  (match (map-get? permission-ledger { specimen-id: specimen-id, accessor-principal: addr })
    permission (get has-access permission)
    false
  )
)

(define-private (is-in-collection (specimen-id uint) (addr principal))
  (is-some (map-get? custodian-collection-tracker { custodian-principal: addr, specimen-id: specimen-id }))
)

(define-private (validate-tag (tag-value (string-ascii 32)))
  (and 
    (> (len tag-value) u0)
    (< (len tag-value) u33)
  )
)

(define-private (validate-all-tags (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter validate-tag tag-list)) (len tag-list))
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - CORE OPERATIONS
;; ========================================

(define-public (register-new-specimen (name (string-ascii 64)) (mass uint) (region (string-ascii 32)) 
                                      (notes (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (new-id (+ (var-get specimen-id-counter) u1))
    )
    (asserts! (> (len name) u0) ERR_INVALID_NAME)
    (asserts! (< (len name) u65) ERR_INVALID_NAME)
    (asserts! (> mass u0) ERR_INVALID_MASS)
    (asserts! (< mass u1000000000) ERR_INVALID_MASS)
    (asserts! (> (len region) u0) ERR_INVALID_LOCATION)
    (asserts! (< (len region) u33) ERR_INVALID_LOCATION)
    (asserts! (> (len notes) u0) ERR_INVALID_NAME)
    (asserts! (< (len notes) u129) ERR_INVALID_NAME)
    (asserts! (validate-all-tags tags) ERR_INVALID_NAME)

    (map-insert specimen-registry
      { specimen-id: new-id }
      {
        specimen-name: name,
        custodian-address: tx-sender,
        mass-value: mass,
        registration-height: block-height,
        origin-region: region,
        metadata-notes: notes,
        category-tags: tags
      }
    )

    (map-insert permission-ledger
      { specimen-id: new-id, accessor-principal: tx-sender }
      { 
        has-access: true,
        granted-by: tx-sender,
        granted-at-height: block-height
      }
    )
    (var-set specimen-id-counter new-id)
    (ok new-id)
  )
)

(define-public (add-to-personal-collection (specimen-id uint))
  (let
    (
      (record (unwrap! (map-get? specimen-registry { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    (asserts! (does-specimen-exist specimen-id) ERR_SPECIMEN_NOT_FOUND)
    (asserts! (has-viewing-access specimen-id tx-sender) ERR_NO_ACCESS)
    (asserts! (not (is-in-collection specimen-id tx-sender)) ERR_ALREADY_IN_COLLECTION)

    (map-insert custodian-collection-tracker
      { custodian-principal: tx-sender, specimen-id: specimen-id }
      {
        added-at-height: block-height,
        updated-at-height: block-height
      }
    )
    (ok true)
  )
)

(define-public (remove-from-personal-collection (specimen-id uint))
  (let
    (
      (record (unwrap! (map-get? specimen-registry { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    (asserts! (does-specimen-exist specimen-id) ERR_SPECIMEN_NOT_FOUND)
    (asserts! (is-in-collection specimen-id tx-sender) ERR_NOT_IN_COLLECTION)

    (map-delete custodian-collection-tracker { custodian-principal: tx-sender, specimen-id: specimen-id })
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - MODIFICATION
;; ========================================

(define-public (update-specimen-data (specimen-id uint) (name (string-ascii 64)) (mass uint) 
                                     (region (string-ascii 32)) (notes (string-ascii 128)) 
                                     (tags (list 10 (string-ascii 32))))
  (let
    (
      (record (unwrap! (map-get? specimen-registry { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    (asserts! (does-specimen-exist specimen-id) ERR_SPECIMEN_NOT_FOUND)
    (asserts! (is-eq (get custodian-address record) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (> (len name) u0) ERR_INVALID_NAME)
    (asserts! (< (len name) u65) ERR_INVALID_NAME)
    (asserts! (> mass u0) ERR_INVALID_MASS)
    (asserts! (< mass u1000000000) ERR_INVALID_MASS)
    (asserts! (> (len region) u0) ERR_INVALID_LOCATION)
    (asserts! (< (len region) u33) ERR_INVALID_LOCATION)
    (asserts! (> (len notes) u0) ERR_INVALID_NAME)
    (asserts! (< (len notes) u129) ERR_INVALID_NAME)
    (asserts! (validate-all-tags tags) ERR_INVALID_NAME)

    (map-set specimen-registry
      { specimen-id: specimen-id }
      (merge record { 
        specimen-name: name, 
        mass-value: mass, 
        origin-region: region, 
        metadata-notes: notes, 
        category-tags: tags 
      })
    )
    (ok true)
  )
)

(define-public (transfer-custodianship (specimen-id uint) (new-custodian principal))
  (let
    (
      (record (unwrap! (map-get? specimen-registry { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    (asserts! (does-specimen-exist specimen-id) ERR_SPECIMEN_NOT_FOUND)
    (asserts! (is-custodian specimen-id tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq new-custodian tx-sender)) ERR_BAD_CREDENTIALS)
    (asserts! (is-valid-address new-custodian) ERR_INVALID_ADDRESS)

    (map-set specimen-registry
      { specimen-id: specimen-id }
      (merge record { custodian-address: new-custodian })
    )

    (map-set permission-ledger
      { specimen-id: specimen-id, accessor-principal: new-custodian }
      {
        has-access: true,
        granted-by: tx-sender,
        granted-at-height: block-height
      }
    )
    (ok true)
  )
)

(define-public (delete-specimen-record (specimen-id uint))
  (let
    (
      (record (unwrap! (map-get? specimen-registry { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    (asserts! (does-specimen-exist specimen-id) ERR_SPECIMEN_NOT_FOUND)
    (asserts! (is-eq (get custodian-address record) tx-sender) ERR_NOT_AUTHORIZED)

    (map-delete specimen-registry { specimen-id: specimen-id })
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - ACCESS CONTROL
;; ========================================

(define-public (grant-access-permission (specimen-id uint) (recipient principal))
  (let
    (
      (record (unwrap! (map-get? specimen-registry { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    (asserts! (does-specimen-exist specimen-id) ERR_SPECIMEN_NOT_FOUND)
    (asserts! (is-custodian specimen-id tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq recipient tx-sender)) ERR_BAD_CREDENTIALS)

    (map-set permission-ledger
      { specimen-id: specimen-id, accessor-principal: recipient }
      { 
        has-access: true,
        granted-by: tx-sender,
        granted-at-height: block-height
      }
    )
    (ok true)
  )
)

(define-public (revoke-access-permission (specimen-id uint) (target principal))
  (let
    (
      (record (unwrap! (map-get? specimen-registry { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
      (permission (unwrap! (map-get? permission-ledger { specimen-id: specimen-id, accessor-principal: target }) ERR_NOT_AUTHORIZED))
    )
    (asserts! (does-specimen-exist specimen-id) ERR_SPECIMEN_NOT_FOUND)
    (asserts! (is-custodian specimen-id tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq target tx-sender)) ERR_BAD_CREDENTIALS)

    (map-delete permission-ledger { specimen-id: specimen-id, accessor-principal: target })
    (if (is-in-collection specimen-id target)
      (map-delete custodian-collection-tracker { custodian-principal: target, specimen-id: specimen-id })
      true
    )
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - ADVANCED SECURITY
;; ========================================

(define-public (verify-operation-authorization (specimen-id uint) (token uint) (operation (string-ascii 32)))
  (let
    (
      (record (unwrap! (map-get? specimen-registry { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
      (permission (unwrap! (map-get? permission-ledger { specimen-id: specimen-id, accessor-principal: tx-sender }) ERR_NO_ACCESS))
      (hash-result (+ specimen-id block-height (get mass-value record)))
    )
    (asserts! (does-specimen-exist specimen-id) ERR_SPECIMEN_NOT_FOUND)
    (asserts! (has-viewing-access specimen-id tx-sender) ERR_NO_ACCESS)
    (asserts! (> (len operation) u0) ERR_INVALID_NAME)
    (asserts! (< (len operation) u33) ERR_INVALID_NAME)
    (asserts! (> token u0) ERR_BAD_CREDENTIALS)

    (asserts! (is-eq (mod hash-result u1000) (mod token u1000)) ERR_BAD_CREDENTIALS)

    (map-set permission-ledger
      { specimen-id: specimen-id, accessor-principal: tx-sender }
      (merge permission { granted-at-height: block-height })
    )

    (ok hash-result)
  )
)

(define-public (log-access-event (specimen-id uint) (event-type (string-ascii 32)) (event-details (string-ascii 96)))
  (let
    (
      (record (unwrap! (map-get? specimen-registry { specimen-id: specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    (asserts! (does-specimen-exist specimen-id) ERR_SPECIMEN_NOT_FOUND)
    (asserts! (has-viewing-access specimen-id tx-sender) ERR_NO_ACCESS)
    (asserts! (> (len event-type) u0) ERR_INVALID_NAME)
    (asserts! (< (len event-type) u33) ERR_INVALID_NAME)
    (asserts! (> (len event-details) u0) ERR_INVALID_NAME)
    (asserts! (< (len event-details) u97) ERR_INVALID_NAME)

    (map-set permission-ledger
      { specimen-id: specimen-id, accessor-principal: tx-sender }
      { 
        has-access: true,
        granted-by: tx-sender,
        granted-at-height: block-height
      }
    )

    (ok block-height)
  )
)


