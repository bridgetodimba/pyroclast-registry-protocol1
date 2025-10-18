;; pyroclast-registry-protocol - Volcanic rock fragment reference for immutable data
;; ========================================
;; SYSTEM RESPONSE CODES
;; ========================================
(define-constant ERR_ARTIFACT_MISSING (err u301))
(define-constant ERR_ARTIFACT_EXISTS (err u302))
(define-constant ERR_INVALID_ID (err u303))
(define-constant ERR_VALUE_BOUNDS (err u304))
(define-constant ERR_NO_PERMISSION (err u305))
(define-constant ERR_BAD_SOURCE (err u306))
(define-constant ERR_FORBIDDEN (err u307))
(define-constant ERR_DENIED (err u308))
(define-constant ERR_BAD_AUTH (err u309))
(define-constant ERR_PRINCIPAL_CHECK (err u310))
(define-constant ERR_ALREADY_WATCHING (err u311))
(define-constant ERR_NOT_WATCHING (err u312))

;; ========================================
;; AUTHORITY PRINCIPAL
;; ========================================
(define-constant CONTRACT_AUTHORITY tx-sender)

;; ========================================
;; STATE VARIABLES
;; ========================================
(define-data-var artifact-id-sequence uint u0)

;; ========================================
;; DATA STRUCTURES
;; ========================================

(define-map artifact-records
  { artifact-id: uint }
  {
    title: (string-ascii 64),
    custodian: principal,
    mass-grams: uint,
    genesis-height: uint,
    location: (string-ascii 32),
    description: (string-ascii 128),
    tags: (list 10 (string-ascii 32))
  }
)

(define-map watchlist-entries
  { watcher: principal, artifact-id: uint }
  {
    added-at: uint,
    updated-at: uint
  }
)

(define-map access-grants
  { artifact-id: uint, granted-to: principal }
  {
    has-access: bool,
    grantor: principal,
    granted-at: uint
  }
)

;; ========================================
;; READ-ONLY QUERY FUNCTIONS
;; ========================================

(define-read-only (check-watchlist-status (artifact-id uint))
  (ok (is-watched-by artifact-id tx-sender))
)

(define-read-only (check-access-status (artifact-id uint) (user principal))
  (ok (has-access-to artifact-id user))
)

;; ========================================
;; PRIVATE UTILITY FUNCTIONS
;; ========================================

(define-private (artifact-registered? (id uint))
  (is-some (map-get? artifact-records { artifact-id: id }))
)

(define-private (is-custodian? (id uint) (user principal))
  (match (map-get? artifact-records { artifact-id: id })
    record (is-eq (get custodian record) user)
    false
  )
)

(define-private (valid-principal? (p principal))
  (not (is-eq p 'ST000000000000000000002AMW42H))
)

(define-private (has-access-to (id uint) (user principal))
  (match (map-get? access-grants { artifact-id: id, granted-to: user })
    grant (get has-access grant)
    false
  )
)

(define-private (is-watched-by (id uint) (user principal))
  (is-some (map-get? watchlist-entries { watcher: user, artifact-id: id }))
)

(define-private (get-artifact-mass (id uint))
  (default-to u0 
    (get mass-grams 
      (map-get? artifact-records { artifact-id: id })
    )
  )
)

;; ========================================
;; TAG VALIDATION LOGIC
;; ========================================

(define-private (valid-tag? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

(define-private (valid-tag-set? (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter valid-tag? tag-list)) (len tag-list))
  )
)

;; ========================================
;; CORE REGISTRATION OPERATIONS
;; ========================================

(define-public (register-new-artifact (title (string-ascii 64)) (mass uint) (location (string-ascii 32)) 
                                       (description (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (new-id (+ (var-get artifact-id-sequence) u1))
    )
    (asserts! (> (len title) u0) ERR_INVALID_ID)
    (asserts! (< (len title) u65) ERR_INVALID_ID)
    (asserts! (> mass u0) ERR_VALUE_BOUNDS)
    (asserts! (< mass u1000000000) ERR_VALUE_BOUNDS)
    (asserts! (> (len location) u0) ERR_BAD_SOURCE)
    (asserts! (< (len location) u33) ERR_BAD_SOURCE)
    (asserts! (> (len description) u0) ERR_INVALID_ID)
    (asserts! (< (len description) u129) ERR_INVALID_ID)
    (asserts! (valid-tag-set? tags) ERR_INVALID_ID)

    (map-insert artifact-records
      { artifact-id: new-id }
      {
        title: title,
        custodian: tx-sender,
        mass-grams: mass,
        genesis-height: block-height,
        location: location,
        description: description,
        tags: tags
      }
    )

    (map-insert access-grants
      { artifact-id: new-id, granted-to: tx-sender }
      { 
        has-access: true,
        grantor: tx-sender,
        granted-at: block-height
      }
    )

    (var-set artifact-id-sequence new-id)
    (ok new-id)
  )
)

(define-public (modify-artifact-data (id uint) (title (string-ascii 64)) (mass uint) 
                                      (location (string-ascii 32)) (description (string-ascii 128)) 
                                      (tags (list 10 (string-ascii 32))))
  (let
    (
      (record (unwrap! (map-get? artifact-records { artifact-id: id }) ERR_ARTIFACT_MISSING))
    )
    (asserts! (artifact-registered? id) ERR_ARTIFACT_MISSING)
    (asserts! (is-eq (get custodian record) tx-sender) ERR_NO_PERMISSION)
    (asserts! (> (len title) u0) ERR_INVALID_ID)
    (asserts! (< (len title) u65) ERR_INVALID_ID)
    (asserts! (> mass u0) ERR_VALUE_BOUNDS)
    (asserts! (< mass u1000000000) ERR_VALUE_BOUNDS)
    (asserts! (> (len location) u0) ERR_BAD_SOURCE)
    (asserts! (< (len location) u33) ERR_BAD_SOURCE)
    (asserts! (> (len description) u0) ERR_INVALID_ID)
    (asserts! (< (len description) u129) ERR_INVALID_ID)
    (asserts! (valid-tag-set? tags) ERR_INVALID_ID)

    (map-set artifact-records
      { artifact-id: id }
      (merge record { 
        title: title, 
        mass-grams: mass, 
        location: location, 
        description: description, 
        tags: tags 
      })
    )
    (ok true)
  )
)

(define-public (remove-artifact (id uint))
  (let
    (
      (record (unwrap! (map-get? artifact-records { artifact-id: id }) ERR_ARTIFACT_MISSING))
    )
    (asserts! (artifact-registered? id) ERR_ARTIFACT_MISSING)
    (asserts! (is-eq (get custodian record) tx-sender) ERR_NO_PERMISSION)

    (map-delete artifact-records { artifact-id: id })
    (ok true)
  )
)

;; ========================================
;; CUSTODIAN TRANSFER OPERATIONS
;; ========================================

(define-public (transfer-custodianship (id uint) (new-custodian principal))
  (let
    (
      (record (unwrap! (map-get? artifact-records { artifact-id: id }) ERR_ARTIFACT_MISSING))
    )
    (asserts! (artifact-registered? id) ERR_ARTIFACT_MISSING)
    (asserts! (is-custodian? id tx-sender) ERR_NO_PERMISSION)
    (asserts! (not (is-eq new-custodian tx-sender)) ERR_BAD_AUTH)
    (asserts! (valid-principal? new-custodian) ERR_PRINCIPAL_CHECK)

    (map-set artifact-records
      { artifact-id: id }
      (merge record { custodian: new-custodian })
    )

    (map-set access-grants
      { artifact-id: id, granted-to: new-custodian }
      {
        has-access: true,
        grantor: tx-sender,
        granted-at: block-height
      }
    )
    (ok true)
  )
)

(define-public (emergency-custody-transfer (id uint) (new-custodian principal) (reason (string-ascii 64)))
  (let
    (
      (record (unwrap! (map-get? artifact-records { artifact-id: id }) ERR_ARTIFACT_MISSING))
    )
    (asserts! (is-eq tx-sender CONTRACT_AUTHORITY) ERR_NO_PERMISSION)
    (asserts! (artifact-registered? id) ERR_ARTIFACT_MISSING)
    (asserts! (valid-principal? new-custodian) ERR_PRINCIPAL_CHECK)
    (asserts! (> (len reason) u0) ERR_INVALID_ID)
    (asserts! (< (len reason) u65) ERR_INVALID_ID)
    (asserts! (not (is-eq new-custodian (get custodian record))) ERR_BAD_AUTH)

    (map-set artifact-records
      { artifact-id: id }
      (merge record { custodian: new-custodian })
    )

    (map-set access-grants
      { artifact-id: id, granted-to: new-custodian }
      {
        has-access: true,
        grantor: CONTRACT_AUTHORITY,
        granted-at: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; ACCESS MANAGEMENT OPERATIONS
;; ========================================

(define-public (provide-access (id uint) (user principal))
  (let
    (
      (record (unwrap! (map-get? artifact-records { artifact-id: id }) ERR_ARTIFACT_MISSING))
    )
    (asserts! (artifact-registered? id) ERR_ARTIFACT_MISSING)
    (asserts! (is-custodian? id tx-sender) ERR_NO_PERMISSION)
    (asserts! (not (is-eq user tx-sender)) ERR_BAD_AUTH)

    (map-set access-grants
      { artifact-id: id, granted-to: user }
      { 
        has-access: true,
        grantor: tx-sender,
        granted-at: block-height
      }
    )
    (ok true)
  )
)

(define-public (revoke-access (id uint) (user principal))
  (let
    (
      (record (unwrap! (map-get? artifact-records { artifact-id: id }) ERR_ARTIFACT_MISSING))
      (grant (unwrap! (map-get? access-grants { artifact-id: id, granted-to: user }) ERR_NO_PERMISSION))
    )
    (asserts! (artifact-registered? id) ERR_ARTIFACT_MISSING)
    (asserts! (is-custodian? id tx-sender) ERR_NO_PERMISSION)
    (asserts! (not (is-eq user tx-sender)) ERR_BAD_AUTH)

    (map-delete access-grants { artifact-id: id, granted-to: user })

    (if (is-watched-by id user)
      (map-delete watchlist-entries { watcher: user, artifact-id: id })
      true
    )
    (ok true)
  )
)

(define-public (revoke-all-access (id uint))
  (let
    (
      (record (unwrap! (map-get? artifact-records { artifact-id: id }) ERR_ARTIFACT_MISSING))
    )
    (asserts! (artifact-registered? id) ERR_ARTIFACT_MISSING)
    (asserts! (is-custodian? id tx-sender) ERR_NO_PERMISSION)

    (map-set access-grants
      { artifact-id: id, granted-to: tx-sender }
      { 
        has-access: true,
        grantor: tx-sender,
        granted-at: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; WATCHLIST OPERATIONS
;; ========================================

(define-public (add-to-watchlist (id uint))
  (let
    (
      (record (unwrap! (map-get? artifact-records { artifact-id: id }) ERR_ARTIFACT_MISSING))
    )
    (asserts! (artifact-registered? id) ERR_ARTIFACT_MISSING)
    (asserts! (has-access-to id tx-sender) ERR_DENIED)
    (asserts! (not (is-watched-by id tx-sender)) ERR_ALREADY_WATCHING)

    (map-insert watchlist-entries
      { watcher: tx-sender, artifact-id: id }
      {
        added-at: block-height,
        updated-at: block-height
      }
    )
    (ok true)
  )
)

(define-public (remove-from-watchlist (id uint))
  (let
    (
      (record (unwrap! (map-get? artifact-records { artifact-id: id }) ERR_ARTIFACT_MISSING))
    )
    (asserts! (artifact-registered? id) ERR_ARTIFACT_MISSING)
    (asserts! (is-watched-by id tx-sender) ERR_NOT_WATCHING)

    (map-delete watchlist-entries { watcher: tx-sender, artifact-id: id })
    (ok true)
  )
)

;; ========================================
;; VERIFICATION OPERATIONS
;; ========================================

(define-public (run-layered-verification (id uint) (code uint) (op-type (string-ascii 32)))
  (let
    (
      (record (unwrap! (map-get? artifact-records { artifact-id: id }) ERR_ARTIFACT_MISSING))
      (grant (unwrap! (map-get? access-grants { artifact-id: id, granted-to: tx-sender }) ERR_DENIED))
      (hash-value (+ id block-height (get mass-grams record)))
    )
    (asserts! (artifact-registered? id) ERR_ARTIFACT_MISSING)
    (asserts! (has-access-to id tx-sender) ERR_DENIED)
    (asserts! (> (len op-type) u0) ERR_INVALID_ID)
    (asserts! (< (len op-type) u33) ERR_INVALID_ID)
    (asserts! (> code u0) ERR_BAD_AUTH)

    (asserts! (is-eq (mod hash-value u1000) (mod code u1000)) ERR_BAD_AUTH)

    (map-set access-grants
      { artifact-id: id, granted-to: tx-sender }
      (merge grant { granted-at: block-height })
    )

    (ok hash-value)
  )
)

(define-public (create-audit-record (id uint) (action (string-ascii 32)) (notes (string-ascii 96)))
  (let
    (
      (record (unwrap! (map-get? artifact-records { artifact-id: id }) ERR_ARTIFACT_MISSING))
    )
    (asserts! (artifact-registered? id) ERR_ARTIFACT_MISSING)
    (asserts! (has-access-to id tx-sender) ERR_DENIED)
    (asserts! (> (len action) u0) ERR_INVALID_ID)
    (asserts! (< (len action) u33) ERR_INVALID_ID)
    (asserts! (> (len notes) u0) ERR_INVALID_ID)
    (asserts! (< (len notes) u97) ERR_INVALID_ID)

    (map-set access-grants
      { artifact-id: id, granted-to: tx-sender }
      { 
        has-access: true,
        grantor: tx-sender,
        granted-at: block-height
      }
    )

    (ok block-height)
  )
)

(define-public (validate-artifact-integrity (id uint))
  (let
    (
      (record (unwrap! (map-get? artifact-records { artifact-id: id }) ERR_ARTIFACT_MISSING))
      (custodian-grant (map-get? access-grants { artifact-id: id, granted-to: (get custodian record) }))
    )
    (asserts! (artifact-registered? id) ERR_ARTIFACT_MISSING)
    (asserts! (is-custodian? id tx-sender) ERR_NO_PERMISSION)

    (asserts! (is-some custodian-grant) ERR_DENIED)
    (asserts! (and (> (len (get title record)) u0) (< (len (get title record)) u65)) ERR_INVALID_ID)
    (asserts! (and (> (get mass-grams record) u0) (< (get mass-grams record) u1000000000)) ERR_VALUE_BOUNDS)
    (asserts! (and (> (len (get location record)) u0) (< (len (get location record)) u33)) ERR_BAD_SOURCE)
    (asserts! (and (> (len (get description record)) u0) (< (len (get description record)) u129)) ERR_INVALID_ID)
    (asserts! (valid-tag-set? (get tags record)) ERR_INVALID_ID)

    (ok true)
  )
)

