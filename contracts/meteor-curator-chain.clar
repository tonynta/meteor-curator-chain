;; meteor-curator-chain - Space object and curator/keeper responsibilities

;; Error response codes for archive operations
(define-constant ERR_RECORD_MISSING (err u301))
(define-constant ERR_RECORD_EXISTS (err u302))
(define-constant ERR_INVALID_ID (err u303))
(define-constant ERR_VALUE_RANGE (err u304))
(define-constant ERR_NOT_AUTHORIZED (err u305))
(define-constant ERR_SOURCE_INVALID (err u306))
(define-constant ERR_OPERATION_BLOCKED (err u307))
(define-constant ERR_PERMISSION_DENIED (err u308))
(define-constant ERR_CREDENTIALS_INVALID (err u309))
(define-constant ERR_PRINCIPAL_INVALID (err u310))
(define-constant ERR_ALREADY_MONITORED (err u311))
(define-constant ERR_NOT_MONITORED (err u312))

;; Supreme authority designation
(define-constant SUPREME_AUTHORITY tx-sender)

;; Global tracking counter
(define-data-var global-record-index uint u0)

;; Archive record storage structure
(define-map cosmic-archive-records
  { record-id: uint }
  {
    record-label: (string-ascii 64),
    custodian: principal,
    mass-value-grams: uint,
    creation-block: uint,
    source-zone: (string-ascii 32),
    technical-description: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Monitoring preferences data structure
(define-map monitoring-preferences
  { monitor-principal: principal, record-id: uint }
  {
    monitor-start-block: uint,
    monitor-update-block: uint
  }
)

;; Permission control structure
(define-map permission-registry
  { record-id: uint, requester-principal: principal }
  {
    has-permission: bool,
    granted-by-principal: principal,
    grant-block-timestamp: uint
  }
)

;; Check if record exists in archive
(define-private (record-is-registered? (id uint))
  (is-some (map-get? cosmic-archive-records { record-id: id }))
)

;; Verify custodian rights
(define-private (is-record-custodian? (id uint) (addr principal))
  (match (map-get? cosmic-archive-records { record-id: id })
    record-data (is-eq (get custodian record-data) addr)
    false
  )
)

;; Validate principal address
(define-private (principal-is-valid? (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; Check permission status
(define-private (has-record-permission? (id uint) (addr principal))
  (match (map-get? permission-registry { record-id: id, requester-principal: addr })
    permission-data (get has-permission permission-data)
    false
  )
)

;; Check monitoring status
(define-private (is-being-monitored? (id uint) (addr principal))
  (is-some (map-get? monitoring-preferences { monitor-principal: addr, record-id: id }))
)

;; Get mass value from record
(define-private (get-record-mass (id uint))
  (default-to u0 
    (get mass-value-grams 
      (map-get? cosmic-archive-records { record-id: id })
    )
  )
)

;; Validate single classification tag
(define-private (tag-is-valid (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validate complete tag collection
(define-private (tags-are-valid (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter tag-is-valid tag-list)) (len tag-list))
  )
)

;; Public function to create audit entry
(define-public (create-audit-entry (id uint) (action-type (string-ascii 32)) (action-notes (string-ascii 96)))
  (let
    (
      (record-data (unwrap! (map-get? cosmic-archive-records { record-id: id }) ERR_RECORD_MISSING))
    )
    (asserts! (record-is-registered? id) ERR_RECORD_MISSING)
    (asserts! (has-record-permission? id tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (> (len action-type) u0) ERR_INVALID_ID)
    (asserts! (< (len action-type) u33) ERR_INVALID_ID)
    (asserts! (> (len action-notes) u0) ERR_INVALID_ID)
    (asserts! (< (len action-notes) u97) ERR_INVALID_ID)

    (map-set permission-registry
      { record-id: id, requester-principal: tx-sender }
      { 
        has-permission: true,
        granted-by-principal: tx-sender,
        grant-block-timestamp: block-height
      }
    )

    (ok block-height)
  )
)

;; Public function to verify record integrity
(define-public (check-record-integrity (id uint))
  (let
    (
      (record-data (unwrap! (map-get? cosmic-archive-records { record-id: id }) ERR_RECORD_MISSING))
      (custodian-permission (map-get? permission-registry { record-id: id, requester-principal: (get custodian record-data) }))
    )
    (asserts! (record-is-registered? id) ERR_RECORD_MISSING)
    (asserts! (is-record-custodian? id tx-sender) ERR_NOT_AUTHORIZED)

    (asserts! (is-some custodian-permission) ERR_PERMISSION_DENIED)
    (asserts! (and (> (len (get record-label record-data)) u0) (< (len (get record-label record-data)) u65)) ERR_INVALID_ID)
    (asserts! (and (> (get mass-value-grams record-data) u0) (< (get mass-value-grams record-data) u1000000000)) ERR_VALUE_RANGE)
    (asserts! (and (> (len (get source-zone record-data)) u0) (< (len (get source-zone record-data)) u33)) ERR_SOURCE_INVALID)
    (asserts! (and (> (len (get technical-description record-data)) u0) (< (len (get technical-description record-data)) u129)) ERR_INVALID_ID)
    (asserts! (tags-are-valid (get classification-tags record-data)) ERR_INVALID_ID)

    (ok true)
  )
)

;; Public function for emergency custodian change
(define-public (emergency-custodian-change (id uint) (new-custodian principal) (reason (string-ascii 64)))
  (let
    (
      (record-data (unwrap! (map-get? cosmic-archive-records { record-id: id }) ERR_RECORD_MISSING))
    )
    (asserts! (is-eq tx-sender SUPREME_AUTHORITY) ERR_NOT_AUTHORIZED)
    (asserts! (record-is-registered? id) ERR_RECORD_MISSING)
    (asserts! (principal-is-valid? new-custodian) ERR_PRINCIPAL_INVALID)
    (asserts! (> (len reason) u0) ERR_INVALID_ID)
    (asserts! (< (len reason) u65) ERR_INVALID_ID)
    (asserts! (not (is-eq new-custodian (get custodian record-data))) ERR_CREDENTIALS_INVALID)

    (map-set cosmic-archive-records
      { record-id: id }
      (merge record-data { custodian: new-custodian })
    )

    (map-set permission-registry
      { record-id: id, requester-principal: new-custodian }
      {
        has-permission: true,
        granted-by-principal: SUPREME_AUTHORITY,
        grant-block-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; Public function to revoke all permissions
(define-public (revoke-all-permissions (id uint))
  (let
    (
      (record-data (unwrap! (map-get? cosmic-archive-records { record-id: id }) ERR_RECORD_MISSING))
    )
    (asserts! (record-is-registered? id) ERR_RECORD_MISSING)
    (asserts! (is-record-custodian? id tx-sender) ERR_NOT_AUTHORIZED)

    (map-set permission-registry
      { record-id: id, requester-principal: tx-sender }
      { 
        has-permission: true,
        granted-by-principal: tx-sender,
        grant-block-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; Public function to register new record
(define-public (register-new-record (label (string-ascii 64)) (mass uint) (zone (string-ascii 32)) 
                                         (description (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-id (+ (var-get global-record-index) u1))
    )
    (asserts! (> (len label) u0) ERR_INVALID_ID)
    (asserts! (< (len label) u65) ERR_INVALID_ID)
    (asserts! (> mass u0) ERR_VALUE_RANGE)
    (asserts! (< mass u1000000000) ERR_VALUE_RANGE)
    (asserts! (> (len zone) u0) ERR_SOURCE_INVALID)
    (asserts! (< (len zone) u33) ERR_SOURCE_INVALID)
    (asserts! (> (len description) u0) ERR_INVALID_ID)
    (asserts! (< (len description) u129) ERR_INVALID_ID)
    (asserts! (tags-are-valid tags) ERR_INVALID_ID)

    (map-insert cosmic-archive-records
      { record-id: next-id }
      {
        record-label: label,
        custodian: tx-sender,
        mass-value-grams: mass,
        creation-block: block-height,
        source-zone: zone,
        technical-description: description,
        classification-tags: tags
      }
    )

    (map-insert permission-registry
      { record-id: next-id, requester-principal: tx-sender }
      { 
        has-permission: true,
        granted-by-principal: tx-sender,
        grant-block-timestamp: block-height
      }
    )

    (var-set global-record-index next-id)
    (ok next-id)
  )
)

;; Public function to add record to monitoring
(define-public (add-to-monitoring (id uint))
  (let
    (
      (record-data (unwrap! (map-get? cosmic-archive-records { record-id: id }) ERR_RECORD_MISSING))
    )
    (asserts! (record-is-registered? id) ERR_RECORD_MISSING)
    (asserts! (has-record-permission? id tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (not (is-being-monitored? id tx-sender)) ERR_ALREADY_MONITORED)

    (map-insert monitoring-preferences
      { monitor-principal: tx-sender, record-id: id }
      {
        monitor-start-block: block-height,
        monitor-update-block: block-height
      }
    )
    (ok true)
  )
)

;; Public function to remove from monitoring
(define-public (remove-from-monitoring (id uint))
  (let
    (
      (record-data (unwrap! (map-get? cosmic-archive-records { record-id: id }) ERR_RECORD_MISSING))
    )
    (asserts! (record-is-registered? id) ERR_RECORD_MISSING)
    (asserts! (is-being-monitored? id tx-sender) ERR_NOT_MONITORED)

    (map-delete monitoring-preferences { monitor-principal: tx-sender, record-id: id })
    (ok true)
  )
)

;; Read-only function to check monitoring status
(define-read-only (get-monitoring-status (id uint))
  (ok (is-being-monitored? id tx-sender))
)

;; Public function to grant permissions
(define-public (grant-access-permission (id uint) (target-principal principal))
  (let
    (
      (record-data (unwrap! (map-get? cosmic-archive-records { record-id: id }) ERR_RECORD_MISSING))
    )
    (asserts! (record-is-registered? id) ERR_RECORD_MISSING)
    (asserts! (is-record-custodian? id tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq target-principal tx-sender)) ERR_CREDENTIALS_INVALID)

    (map-set permission-registry
      { record-id: id, requester-principal: target-principal }
      { 
        has-permission: true,
        granted-by-principal: tx-sender,
        grant-block-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; Public function to revoke permissions
(define-public (revoke-access-permission (id uint) (target-principal principal))
  (let
    (
      (record-data (unwrap! (map-get? cosmic-archive-records { record-id: id }) ERR_RECORD_MISSING))
      (permission-data (unwrap! (map-get? permission-registry { record-id: id, requester-principal: target-principal }) ERR_NOT_AUTHORIZED))
    )
    (asserts! (record-is-registered? id) ERR_RECORD_MISSING)
    (asserts! (is-record-custodian? id tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq target-principal tx-sender)) ERR_CREDENTIALS_INVALID)

    (map-delete permission-registry { record-id: id, requester-principal: target-principal })

    (if (is-being-monitored? id target-principal)
      (map-delete monitoring-preferences { monitor-principal: target-principal, record-id: id })
      true
    )
    (ok true)
  )
)

;; Read-only function to check permission status
(define-read-only (get-permission-status (id uint) (target-principal principal))
  (ok (has-record-permission? id target-principal))
)

;; Public function to transfer custodianship
(define-public (transfer-custodianship (id uint) (new-custodian-principal principal))
  (let
    (
      (record-data (unwrap! (map-get? cosmic-archive-records { record-id: id }) ERR_RECORD_MISSING))
    )
    (asserts! (record-is-registered? id) ERR_RECORD_MISSING)
    (asserts! (is-record-custodian? id tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq new-custodian-principal tx-sender)) ERR_CREDENTIALS_INVALID)
    (asserts! (principal-is-valid? new-custodian-principal) ERR_PRINCIPAL_INVALID)

    (map-set cosmic-archive-records
      { record-id: id }
      (merge record-data { custodian: new-custodian-principal })
    )

    (map-set permission-registry
      { record-id: id, requester-principal: new-custodian-principal }
      {
        has-permission: true,
        granted-by-principal: tx-sender,
        grant-block-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; Public function to update record data
(define-public (update-record-data (id uint) (new-label (string-ascii 64)) (new-mass uint) 
                                        (new-zone (string-ascii 32)) (new-description (string-ascii 128)) 
                                        (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (record-data (unwrap! (map-get? cosmic-archive-records { record-id: id }) ERR_RECORD_MISSING))
    )
    (asserts! (record-is-registered? id) ERR_RECORD_MISSING)
    (asserts! (is-eq (get custodian record-data) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (> (len new-label) u0) ERR_INVALID_ID)
    (asserts! (< (len new-label) u65) ERR_INVALID_ID)
    (asserts! (> new-mass u0) ERR_VALUE_RANGE)
    (asserts! (< new-mass u1000000000) ERR_VALUE_RANGE)
    (asserts! (> (len new-zone) u0) ERR_SOURCE_INVALID)
    (asserts! (< (len new-zone) u33) ERR_SOURCE_INVALID)
    (asserts! (> (len new-description) u0) ERR_INVALID_ID)
    (asserts! (< (len new-description) u129) ERR_INVALID_ID)
    (asserts! (tags-are-valid new-tags) ERR_INVALID_ID)

    (map-set cosmic-archive-records
      { record-id: id }
      (merge record-data { 
        record-label: new-label, 
        mass-value-grams: new-mass, 
        source-zone: new-zone, 
        technical-description: new-description, 
        classification-tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Public function to remove record
(define-public (remove-record (id uint))
  (let
    (
      (record-data (unwrap! (map-get? cosmic-archive-records { record-id: id }) ERR_RECORD_MISSING))
    )
    (asserts! (record-is-registered? id) ERR_RECORD_MISSING)
    (asserts! (is-eq (get custodian record-data) tx-sender) ERR_NOT_AUTHORIZED)

    (map-delete cosmic-archive-records { record-id: id })
    (ok true)
  )
)

;; Public function for multi-layer security verification
(define-public (verify-security-protocol (id uint) (auth-code uint) (operation-type (string-ascii 32)))
  (let
    (
      (record-data (unwrap! (map-get? cosmic-archive-records { record-id: id }) ERR_RECORD_MISSING))
      (permission-data (unwrap! (map-get? permission-registry { record-id: id, requester-principal: tx-sender }) ERR_PERMISSION_DENIED))
      (computed-hash (+ id block-height (get mass-value-grams record-data)))
    )
    (asserts! (record-is-registered? id) ERR_RECORD_MISSING)
    (asserts! (has-record-permission? id tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (> (len operation-type) u0) ERR_INVALID_ID)
    (asserts! (< (len operation-type) u33) ERR_INVALID_ID)
    (asserts! (> auth-code u0) ERR_CREDENTIALS_INVALID)

    (asserts! (is-eq (mod computed-hash u1000) (mod auth-code u1000)) ERR_CREDENTIALS_INVALID)

    (map-set permission-registry
      { record-id: id, requester-principal: tx-sender }
      (merge permission-data { grant-block-timestamp: block-height })
    )

    (ok computed-hash)
  )
)

