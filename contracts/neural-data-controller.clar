;; Neural Data Controller
;; Control neural data access and sharing permissions, manage brain-computer interface connections, 
;; ensure cognitive privacy, coordinate therapeutic applications, and maintain neural data sovereignty

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-INVALID-DATA (err u402))
(define-constant ERR-ALREADY-EXISTS (err u403))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-INSUFFICIENT-PERMISSIONS (err u405))
(define-constant ERR-PRIVACY-VIOLATION (err u406))

;; Data Variables
(define-data-var next-neural-id uint u1)
(define-data-var next-session-id uint u1)
(define-data-var platform-fee uint u100) ;; Fee in microSTX

;; Neural Data Registry
(define-map neural-data-registry
  { data-id: uint }
  {
    owner: principal,
    data-hash: (buff 32),
    privacy-level: uint, ;; 1=public, 2=restricted, 3=private
    encryption-key: (buff 64),
    creation-time: uint,
    access-count: uint,
    therapeutic-approved: bool
  }
)

;; Access Permissions
(define-map access-permissions
  { data-id: uint, requester: principal }
  {
    permission-type: uint, ;; 1=read, 2=analyze, 3=therapeutic
    granted: bool,
    expiry-time: uint,
    conditions: (string-ascii 256)
  }
)

;; BCI Sessions
(define-map bci-sessions
  { session-id: uint }
  {
    user: principal,
    device-id: (string-ascii 64),
    session-start: uint,
    session-end: uint,
    data-points: uint,
    status: (string-ascii 32)
  }
)

;; Therapeutic Protocols
(define-map therapeutic-protocols
  { protocol-id: uint }
  {
    name: (string-ascii 128),
    creator: principal,
    target-condition: (string-ascii 64),
    stimulation-params: (string-ascii 256),
    safety-score: uint,
    approval-status: bool
  }
)

;; User Profiles
(define-map user-profiles
  { user: principal }
  {
    profile-hash: (buff 32),
    consent-level: uint,
    data-count: uint,
    therapeutic-consent: bool,
    privacy-settings: uint
  }
)

;; Privacy Audit Log
(define-map privacy-audit-log
  { log-id: uint }
  {
    user: principal,
    action: (string-ascii 64),
    timestamp: uint,
    data-accessed: uint,
    requester: principal
  }
)

;; Private Functions

(define-private (is-authorized (user principal))
  (or (is-eq user CONTRACT-OWNER) (is-eq user tx-sender))
)

(define-private (validate-privacy-level (level uint))
  (and (>= level u1) (<= level u3))
)

(define-private (check-data-owner (data-id uint) (user principal))
  (match (map-get? neural-data-registry { data-id: data-id })
    data-info (is-eq (get owner data-info) user)
    false
  )
)

(define-private (increment-data-id)
  (let ((current-id (var-get next-neural-id)))
    (var-set next-neural-id (+ current-id u1))
    current-id
  )
)

(define-private (increment-session-id)
  (let ((current-id (var-get next-session-id)))
    (var-set next-session-id (+ current-id u1))
    current-id
  )
)

(define-private (log-privacy-action (user principal) (action (string-ascii 64)) (data-id uint))
  (let ((log-id (var-get next-neural-id))) ;; Reusing counter for simplicity
    (map-set privacy-audit-log
      { log-id: log-id }
      {
        user: user,
        action: action,
        timestamp: block-height,
        data-accessed: data-id,
        requester: tx-sender
      }
    )
    true
  )
)

;; Public Functions

;; Register neural data with privacy protection
(define-public (register-neural-data (data-hash (buff 32)) (privacy-level uint) (encryption-key (buff 64)))
  (let
    (
      (data-id (increment-data-id))
      (user tx-sender)
    )
    (asserts! (validate-privacy-level privacy-level) ERR-INVALID-DATA)
    (asserts! (> (len data-hash) u0) ERR-INVALID-DATA)
    
    ;; Register the neural data
    (map-set neural-data-registry
      { data-id: data-id }
      {
        owner: user,
        data-hash: data-hash,
        privacy-level: privacy-level,
        encryption-key: encryption-key,
        creation-time: block-height,
        access-count: u0,
        therapeutic-approved: false
      }
    )
    
    ;; Update user profile
    (match (map-get? user-profiles { user: user })
      profile (map-set user-profiles
                { user: user }
                (merge profile { data-count: (+ (get data-count profile) u1) })
              )
      ;; Create new profile if doesn't exist
      (map-set user-profiles
        { user: user }
        {
          profile-hash: data-hash, ;; Simplified
          consent-level: u1,
          data-count: u1,
          therapeutic-consent: false,
          privacy-settings: privacy-level
        }
      )
    )
    
    ;; Log privacy action
    (log-privacy-action user "DATA_REGISTERED" data-id)
    
    (ok data-id)
  )
)

;; Grant data access permission
(define-public (grant-access-permission (data-id uint) (requester principal) (permission-type uint) (expiry-time uint) (conditions (string-ascii 256)))
  (let
    (
      (user tx-sender)
    )
    (asserts! (check-data-owner data-id user) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= permission-type u1) (<= permission-type u3)) ERR-INVALID-DATA)
    (asserts! (> expiry-time block-height) ERR-INVALID-DATA)
    
    ;; Grant permission
    (map-set access-permissions
      { data-id: data-id, requester: requester }
      {
        permission-type: permission-type,
        granted: true,
        expiry-time: expiry-time,
        conditions: conditions
      }
    )
    
    ;; Log privacy action
    (log-privacy-action user "PERMISSION_GRANTED" data-id)
    
    (ok true)
  )
)

;; Start BCI session
(define-public (start-bci-session (device-id (string-ascii 64)))
  (let
    (
      (session-id (increment-session-id))
      (user tx-sender)
    )
    (asserts! (> (len device-id) u0) ERR-INVALID-DATA)
    
    ;; Create BCI session
    (map-set bci-sessions
      { session-id: session-id }
      {
        user: user,
        device-id: device-id,
        session-start: block-height,
        session-end: u0,
        data-points: u0,
        status: "ACTIVE"
      }
    )
    
    ;; Log privacy action
    (log-privacy-action user "SESSION_STARTED" session-id)
    
    (ok session-id)
  )
)

;; End BCI session
(define-public (end-bci-session (session-id uint) (data-points uint))
  (let
    (
      (user tx-sender)
    )
    (match (map-get? bci-sessions { session-id: session-id })
      session-info
      (begin
        (asserts! (is-eq (get user session-info) user) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status session-info) "ACTIVE") ERR-INVALID-DATA)
        
        ;; Update session
        (map-set bci-sessions
          { session-id: session-id }
          (merge session-info {
            session-end: block-height,
            data-points: data-points,
            status: "COMPLETED"
          })
        )
        
        ;; Log privacy action
        (log-privacy-action user "SESSION_ENDED" session-id)
        
        (ok true)
      )
      ERR-NOT-FOUND
    )
  )
)

;; Approve for therapeutic use
(define-public (approve-therapeutic-use (data-id uint))
  (let
    (
      (user tx-sender)
    )
    (asserts! (check-data-owner data-id user) ERR-NOT-AUTHORIZED)
    
    (match (map-get? neural-data-registry { data-id: data-id })
      data-info
      (begin
        ;; Update therapeutic approval
        (map-set neural-data-registry
          { data-id: data-id }
          (merge data-info { therapeutic-approved: true })
        )
        
        ;; Log privacy action
        (log-privacy-action user "THERAPEUTIC_APPROVED" data-id)
        
        (ok true)
      )
      ERR-NOT-FOUND
    )
  )
)

;; Update privacy settings
(define-public (update-privacy-settings (new-consent-level uint) (therapeutic-consent bool))
  (let
    (
      (user tx-sender)
    )
    (asserts! (validate-privacy-level new-consent-level) ERR-INVALID-DATA)
    
    (match (map-get? user-profiles { user: user })
      profile
      (begin
        (map-set user-profiles
          { user: user }
          (merge profile {
            consent-level: new-consent-level,
            therapeutic-consent: therapeutic-consent,
            privacy-settings: new-consent-level
          })
        )
        
        ;; Log privacy action
        (log-privacy-action user "PRIVACY_UPDATED" u0)
        
        (ok true)
      )
      ERR-NOT-FOUND
    )
  )
)

;; Read-only functions

;; Get neural data info (respects privacy)
(define-read-only (get-neural-data-info (data-id uint))
  (match (map-get? neural-data-registry { data-id: data-id })
    data-info
    (if (or (is-eq (get owner data-info) tx-sender)
            (is-eq (get privacy-level data-info) u1))
      (ok data-info)
      ERR-INSUFFICIENT-PERMISSIONS
    )
    ERR-NOT-FOUND
  )
)

;; Check access permission
(define-read-only (check-access-permission (data-id uint) (requester principal))
  (match (map-get? access-permissions { data-id: data-id, requester: requester })
    permission
    (ok {
      granted: (get granted permission),
      expired: (< (get expiry-time permission) block-height),
      permission-type: (get permission-type permission)
    })
    ERR-NOT-FOUND
  )
)

;; Get user profile
(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles { user: user })
)

;; Get BCI session info
(define-read-only (get-bci-session (session-id uint))
  (map-get? bci-sessions { session-id: session-id })
)

