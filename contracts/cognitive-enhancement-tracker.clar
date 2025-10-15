;; Cognitive Enhancement Tracker
;; Track cognitive enhancement outcomes, measure neural interface effectiveness, calculate therapeutic improvements,
;; manage neurostimulation protocols, and optimize brain-computer interactions

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-INVALID-DATA (err u402))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-INSUFFICIENT-DATA (err u405))
(define-constant ERR-PROTOCOL-INACTIVE (err u406))

;; Enhancement Categories
(define-constant CATEGORY-MEMORY u1)
(define-constant CATEGORY-ATTENTION u2)
(define-constant CATEGORY-LEARNING u3)
(define-constant CATEGORY-MOTOR u4)
(define-constant CATEGORY-THERAPEUTIC u5)

;; Data Variables
(define-data-var next-enhancement-id uint u1)
(define-data-var next-protocol-id uint u1)
(define-data-var next-measurement-id uint u1)
(define-data-var platform-active bool true)

;; Enhancement Records
(define-map enhancement-records
  { enhancement-id: uint }
  {
    user: principal,
    category: uint,
    baseline-score: uint,
    current-score: uint,
    improvement-percentage: uint,
    session-count: uint,
    total-duration: uint, ;; in minutes
    start-date: uint,
    last-update: uint,
    status: (string-ascii 32)
  }
)

;; Protocol Library
(define-map protocol-library
  { protocol-id: uint }
  {
    name: (string-ascii 128),
    creator: principal,
    category: uint,
    description: (string-ascii 512),
    parameters: (string-ascii 256),
    effectiveness-score: uint, ;; 0-100
    usage-count: uint,
    success-rate: uint, ;; 0-100
    is-active: bool,
    safety-rating: uint, ;; 1-5 stars
    creation-time: uint
  }
)

;; Measurement Data
(define-map measurement-data
  { measurement-id: uint }
  {
    enhancement-id: uint,
    user: principal,
    measurement-type: (string-ascii 64),
    value: uint,
    timestamp: uint,
    session-id: uint,
    notes: (string-ascii 256)
  }
)

;; User Analytics
(define-map user-analytics
  { user: principal }
  {
    total-sessions: uint,
    total-improvements: uint,
    average-improvement: uint,
    best-category: uint,
    active-enhancements: uint,
    last-session: uint,
    total-time: uint
  }
)

;; Protocol Performance
(define-map protocol-performance
  { protocol-id: uint, user: principal }
  {
    sessions-completed: uint,
    improvement-achieved: uint,
    effectiveness-rating: uint,
    side-effects-reported: bool,
    recommendation-score: uint,
    last-used: uint
  }
)

;; Session Outcomes
(define-map session-outcomes
  { session-id: uint }
  {
    user: principal,
    protocol-id: uint,
    pre-score: uint,
    post-score: uint,
    improvement: uint,
    duration: uint,
    timestamp: uint,
    quality-rating: uint
  }
)

;; Private Functions

(define-private (is-valid-category (category uint))
  (and (>= category u1) (<= category u5))
)

(define-private (calculate-improvement-percentage (baseline uint) (current uint))
  (if (> baseline u0)
    (/ (* (- current baseline) u100) baseline)
    u0
  )
)

(define-private (increment-enhancement-id)
  (let ((current-id (var-get next-enhancement-id)))
    (var-set next-enhancement-id (+ current-id u1))
    current-id
  )
)

(define-private (increment-protocol-id)
  (let ((current-id (var-get next-protocol-id)))
    (var-set next-protocol-id (+ current-id u1))
    current-id
  )
)

(define-private (increment-measurement-id)
  (let ((current-id (var-get next-measurement-id)))
    (var-set next-measurement-id (+ current-id u1))
    current-id
  )
)

(define-private (update-user-analytics (user principal) (category uint) (improvement uint))
  (match (map-get? user-analytics { user: user })
    analytics
    (map-set user-analytics
      { user: user }
      (merge analytics {
        total-improvements: (+ (get total-improvements analytics) improvement),
        average-improvement: (/ (+ (get total-improvements analytics) improvement) 
                               (+ (get total-sessions analytics) u1)),
        total-sessions: (+ (get total-sessions analytics) u1),
        last-session: block-height
      })
    )
    ;; Create new analytics record
    (map-set user-analytics
      { user: user }
      {
        total-sessions: u1,
        total-improvements: improvement,
        average-improvement: improvement,
        best-category: category,
        active-enhancements: u1,
        last-session: block-height,
        total-time: u0
      }
    )
  )
)

;; Public Functions

;; Start enhancement tracking
(define-public (start-enhancement-tracking (category uint) (baseline-score uint))
  (let
    (
      (enhancement-id (increment-enhancement-id))
      (user tx-sender)
    )
    (asserts! (is-valid-category category) ERR-INVALID-DATA)
    (asserts! (> baseline-score u0) ERR-INVALID-DATA)
    (asserts! (var-get platform-active) ERR-PROTOCOL-INACTIVE)
    
    ;; Create enhancement record
    (map-set enhancement-records
      { enhancement-id: enhancement-id }
      {
        user: user,
        category: category,
        baseline-score: baseline-score,
        current-score: baseline-score,
        improvement-percentage: u0,
        session-count: u0,
        total-duration: u0,
        start-date: block-height,
        last-update: block-height,
        status: "ACTIVE"
      }
    )
    
    ;; Update user analytics
    (update-user-analytics user category u0)
    
    (ok enhancement-id)
  )
)

;; Record measurement data
(define-public (record-measurement (enhancement-id uint) (measurement-type (string-ascii 64)) (value uint) (session-id uint) (notes (string-ascii 256)))
  (let
    (
      (measurement-id (increment-measurement-id))
      (user tx-sender)
    )
    (match (map-get? enhancement-records { enhancement-id: enhancement-id })
      enhancement
      (begin
        (asserts! (is-eq (get user enhancement) user) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status enhancement) "ACTIVE") ERR-PROTOCOL-INACTIVE)
        
        ;; Record measurement
        (map-set measurement-data
          { measurement-id: measurement-id }
          {
            enhancement-id: enhancement-id,
            user: user,
            measurement-type: measurement-type,
            value: value,
            timestamp: block-height,
            session-id: session-id,
            notes: notes
          }
        )
        
        (ok measurement-id)
      )
      ERR-NOT-FOUND
    )
  )
)

;; Update enhancement progress
(define-public (update-enhancement-progress (enhancement-id uint) (new-score uint) (session-duration uint))
  (let
    (
      (user tx-sender)
    )
    (match (map-get? enhancement-records { enhancement-id: enhancement-id })
      enhancement
      (begin
        (asserts! (is-eq (get user enhancement) user) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status enhancement) "ACTIVE") ERR-PROTOCOL-INACTIVE)
        
        (let
          (
            (baseline (get baseline-score enhancement))
            (improvement (calculate-improvement-percentage baseline new-score))
          )
          ;; Update enhancement record
          (map-set enhancement-records
            { enhancement-id: enhancement-id }
            (merge enhancement {
              current-score: new-score,
              improvement-percentage: improvement,
              session-count: (+ (get session-count enhancement) u1),
              total-duration: (+ (get total-duration enhancement) session-duration),
              last-update: block-height
            })
          )
          
          ;; Update user analytics
          (update-user-analytics user (get category enhancement) improvement)
          
          (ok improvement)
        )
      )
      ERR-NOT-FOUND
    )
  )
)

;; Create enhancement protocol
(define-public (create-protocol (name (string-ascii 128)) (category uint) (description (string-ascii 512)) (parameters (string-ascii 256)) (safety-rating uint))
  (let
    (
      (protocol-id (increment-protocol-id))
      (creator tx-sender)
    )
    (asserts! (is-valid-category category) ERR-INVALID-DATA)
    (asserts! (and (>= safety-rating u1) (<= safety-rating u5)) ERR-INVALID-DATA)
    (asserts! (> (len name) u0) ERR-INVALID-DATA)
    
    ;; Create protocol
    (map-set protocol-library
      { protocol-id: protocol-id }
      {
        name: name,
        creator: creator,
        category: category,
        description: description,
        parameters: parameters,
        effectiveness-score: u0,
        usage-count: u0,
        success-rate: u0,
        is-active: true,
        safety-rating: safety-rating,
        creation-time: block-height
      }
    )
    
    (ok protocol-id)
  )
)

;; Record session outcome
(define-public (record-session-outcome (session-id uint) (protocol-id uint) (pre-score uint) (post-score uint) (duration uint) (quality-rating uint))
  (let
    (
      (user tx-sender)
      (improvement (if (> post-score pre-score) (- post-score pre-score) u0))
    )
    (asserts! (and (>= quality-rating u1) (<= quality-rating u5)) ERR-INVALID-DATA)
    
    ;; Record session outcome
    (map-set session-outcomes
      { session-id: session-id }
      {
        user: user,
        protocol-id: protocol-id,
        pre-score: pre-score,
        post-score: post-score,
        improvement: improvement,
        duration: duration,
        timestamp: block-height,
        quality-rating: quality-rating
      }
    )
    
    ;; Update protocol performance
    (match (map-get? protocol-performance { protocol-id: protocol-id, user: user })
      performance
      (map-set protocol-performance
        { protocol-id: protocol-id, user: user }
        (merge performance {
          sessions-completed: (+ (get sessions-completed performance) u1),
          improvement-achieved: (+ (get improvement-achieved performance) improvement),
          last-used: block-height
        })
      )
      ;; Create new performance record
      (map-set protocol-performance
        { protocol-id: protocol-id, user: user }
        {
          sessions-completed: u1,
          improvement-achieved: improvement,
          effectiveness-rating: quality-rating,
          side-effects-reported: false,
          recommendation-score: quality-rating,
          last-used: block-height
        }
      )
    )
    
    (ok true)
  )
)

;; Rate protocol effectiveness
(define-public (rate-protocol-effectiveness (protocol-id uint) (effectiveness-rating uint) (recommendation-score uint))
  (let
    (
      (user tx-sender)
    )
    (asserts! (and (>= effectiveness-rating u1) (<= effectiveness-rating u5)) ERR-INVALID-DATA)
    (asserts! (and (>= recommendation-score u1) (<= recommendation-score u5)) ERR-INVALID-DATA)
    
    (match (map-get? protocol-performance { protocol-id: protocol-id, user: user })
      performance
      (begin
        (map-set protocol-performance
          { protocol-id: protocol-id, user: user }
          (merge performance {
            effectiveness-rating: effectiveness-rating,
            recommendation-score: recommendation-score
          })
        )
        
        ;; Update protocol library with aggregated rating
        (match (map-get? protocol-library { protocol-id: protocol-id })
          protocol
          (map-set protocol-library
            { protocol-id: protocol-id }
            (merge protocol {
              usage-count: (+ (get usage-count protocol) u1),
              effectiveness-score: (/ (+ (get effectiveness-score protocol) effectiveness-rating) u2)
            })
          )
          false
        )
        
        (ok true)
      )
      ERR-NOT-FOUND
    )
  )
)

;; Read-only functions

;; Get enhancement record
(define-read-only (get-enhancement-record (enhancement-id uint))
  (map-get? enhancement-records { enhancement-id: enhancement-id })
)

;; Get user analytics
(define-read-only (get-user-analytics (user principal))
  (map-get? user-analytics { user: user })
)

;; Get protocol info
(define-read-only (get-protocol-info (protocol-id uint))
  (map-get? protocol-library { protocol-id: protocol-id })
)

;; Get protocol performance for user
(define-read-only (get-protocol-performance (protocol-id uint) (user principal))
  (map-get? protocol-performance { protocol-id: protocol-id, user: user })
)

;; Get session outcome
(define-read-only (get-session-outcome (session-id uint))
  (map-get? session-outcomes { session-id: session-id })
)

;; Get measurement data
(define-read-only (get-measurement-data (measurement-id uint))
  (map-get? measurement-data { measurement-id: measurement-id })
)

;; Calculate category performance
(define-read-only (calculate-category-performance (user principal) (category uint))
  (match (map-get? user-analytics { user: user })
    analytics
    (if (is-eq (get best-category analytics) category)
      (ok (get average-improvement analytics))
      (ok u0)
    )
    (ok u0)
  )
)

