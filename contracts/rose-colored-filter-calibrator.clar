;; title: rose-colored-filter-calibrator
;; version: 1.0.0
;; summary: Adjust the intensity of nostalgic enhancement filters based on current emotional needs
;; description: A sophisticated system that dynamically calibrates rose-colored filters for optimal nostalgic experience

;; traits
;;

;; token definitions
;;

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_FILTER (err u101))
(define-constant ERR_INVALID_INTENSITY (err u102))
(define-constant ERR_INVALID_EMOTIONAL_STATE (err u103))
(define-constant ERR_FILTER_NOT_FOUND (err u104))
(define-constant ERR_CALIBRATION_FAILED (err u105))
(define-constant ERR_INSUFFICIENT_BALANCE (err u106))

;; Maximum and minimum filter intensity values
(define-constant MAX_INTENSITY u100)
(define-constant MIN_INTENSITY u1)
(define-constant DEFAULT_INTENSITY u50)

;; Emotional state constants
(define-constant EMOTIONAL_HAPPY u1)
(define-constant EMOTIONAL_SAD u2)
(define-constant EMOTIONAL_NOSTALGIC u3)
(define-constant EMOTIONAL_MELANCHOLY u4)
(define-constant EMOTIONAL_JOYFUL u5)
(define-constant EMOTIONAL_CONTEMPLATIVE u6)

;; Filter type constants
(define-constant FILTER_CHILDHOOD u1)
(define-constant FILTER_TEENAGE u2)
(define-constant FILTER_FAMILY u3)
(define-constant FILTER_FRIENDSHIP u4)
(define-constant FILTER_ACHIEVEMENT u5)
(define-constant FILTER_ADVENTURE u6)

;; data vars
(define-data-var total-filters uint u0)
(define-data-var total-calibrations uint u0)
(define-data-var system-active bool true)
(define-data-var calibration-fee uint u10)
(define-data-var contract-balance uint u0)

;; data maps
;; Store user filter configurations
(define-map user-filters
  { user: principal, filter-id: uint }
  {
    filter-type: uint,
    intensity: uint,
    emotional-state: uint,
    last-calibrated: uint,
    calibration-count: uint,
    is-active: bool
  }
)

;; Store user emotional profiles
(define-map emotional-profiles
  { user: principal }
  {
    current-state: uint,
    happiness-baseline: uint,
    nostalgia-sensitivity: uint,
    last-assessment: uint,
    profile-completeness: uint
  }
)

;; Store calibration history
(define-map calibration-history
  { user: principal, calibration-id: uint }
  {
    filter-id: uint,
    old-intensity: uint,
    new-intensity: uint,
    emotional-state: uint,
    timestamp: uint,
    success: bool
  }
)

;; Store filter effectiveness metrics
(define-map filter-metrics
  { filter-id: uint }
  {
    usage-count: uint,
    average-intensity: uint,
    satisfaction-rating: uint,
    last-used: uint,
    effectiveness-score: uint
  }
)

;; Store user balances for calibration services
(define-map user-balances
  { user: principal }
  { balance: uint }
)

;; public functions

;; Initialize a new filter for a user
(define-public (create-filter (filter-type uint) (initial-intensity uint))
  (let
    (
      (filter-id (+ (var-get total-filters) u1))
      (current-block-height stacks-block-height)
    )
    (asserts! (is-valid-filter-type filter-type) ERR_INVALID_FILTER)
    (asserts! (is-valid-intensity initial-intensity) ERR_INVALID_INTENSITY)
    (asserts! (var-get system-active) ERR_UNAUTHORIZED)
    
    ;; Create the filter entry
    (map-set user-filters
      { user: tx-sender, filter-id: filter-id }
      {
        filter-type: filter-type,
        intensity: initial-intensity,
        emotional-state: EMOTIONAL_NOSTALGIC,
          last-calibrated: stacks-block-height,
        calibration-count: u0,
        is-active: true
      }
    )
    
    ;; Initialize filter metrics
    (map-set filter-metrics
      { filter-id: filter-id }
      {
        usage-count: u0,
        average-intensity: initial-intensity,
        satisfaction-rating: u0,
        last-used: stacks-block-height,
        effectiveness-score: u50
      }
    )
    
    ;; Update total filters counter
    (var-set total-filters filter-id)
    
    (ok filter-id)
  )
)

;; Calibrate filter intensity based on emotional needs
(define-public (calibrate-filter (filter-id uint) (target-intensity uint) (current-emotional-state uint))
  (let
    (
      (filter-key { user: tx-sender, filter-id: filter-id })
      (filter-data (unwrap! (map-get? user-filters filter-key) ERR_FILTER_NOT_FOUND))
      (calibration-id (+ (var-get total-calibrations) u1))
      (user-balance (default-to u0 (get balance (map-get? user-balances { user: tx-sender }))))
      (fee (var-get calibration-fee))
    )
    (asserts! (is-valid-intensity target-intensity) ERR_INVALID_INTENSITY)
    (asserts! (is-valid-emotional-state current-emotional-state) ERR_INVALID_EMOTIONAL_STATE)
    (asserts! (get is-active filter-data) ERR_FILTER_NOT_FOUND)
    (asserts! (>= user-balance fee) ERR_INSUFFICIENT_BALANCE)
    
    ;; Deduct calibration fee
    (map-set user-balances
      { user: tx-sender }
      { balance: (- user-balance fee) }
    )
    
    ;; Update contract balance
    (var-set contract-balance (+ (var-get contract-balance) fee))
    
    ;; Calculate optimal intensity based on emotional state
    (let
      (
        (optimal-intensity (calculate-optimal-intensity target-intensity current-emotional-state))
        (old-intensity (get intensity filter-data))
      )
      
      ;; Update filter configuration
      (map-set user-filters
        filter-key
        {
          filter-type: (get filter-type filter-data),
          intensity: optimal-intensity,
          emotional-state: current-emotional-state,
          last-calibrated: stacks-block-height,
          calibration-count: (+ (get calibration-count filter-data) u1),
          is-active: true
        }
      )
      
      ;; Record calibration history
      (map-set calibration-history
        { user: tx-sender, calibration-id: calibration-id }
        {
          filter-id: filter-id,
          old-intensity: old-intensity,
          new-intensity: optimal-intensity,
          emotional-state: current-emotional-state,
          timestamp: stacks-block-height,
          success: true
        }
      )
      
      ;; Update total calibrations
      (var-set total-calibrations calibration-id)
      
      (ok optimal-intensity)
    )
  )
)

;; Update emotional profile for better calibration
(define-public (update-emotional-profile (happiness-baseline uint) (nostalgia-sensitivity uint))
  (begin
    (asserts! (<= happiness-baseline MAX_INTENSITY) ERR_INVALID_EMOTIONAL_STATE)
    (asserts! (<= nostalgia-sensitivity MAX_INTENSITY) ERR_INVALID_EMOTIONAL_STATE)
    
    (map-set emotional-profiles
      { user: tx-sender }
      {
        current-state: EMOTIONAL_NOSTALGIC,
        happiness-baseline: happiness-baseline,
        nostalgia-sensitivity: nostalgia-sensitivity,
        last-assessment: stacks-block-height,
        profile-completeness: u75
      }
    )
    
    (ok true)
  )
)

;; Deactivate a filter
(define-public (deactivate-filter (filter-id uint))
  (let
    (
      (filter-key { user: tx-sender, filter-id: filter-id })
      (filter-data (unwrap! (map-get? user-filters filter-key) ERR_FILTER_NOT_FOUND))
    )
    (asserts! (get is-active filter-data) ERR_FILTER_NOT_FOUND)
    
    (map-set user-filters
      filter-key
      {
        filter-type: (get filter-type filter-data),
        intensity: (get intensity filter-data),
        emotional-state: (get emotional-state filter-data),
        last-calibrated: (get last-calibrated filter-data),
        calibration-count: (get calibration-count filter-data),
        is-active: false
      }
    )
    
    (ok true)
  )
)

;; Add funds to user balance for calibration services
(define-public (add-balance (amount uint))
  (let
    (
      (current-balance (default-to u0 (get balance (map-get? user-balances { user: tx-sender }))))
    )
    (map-set user-balances
      { user: tx-sender }
      { balance: (+ current-balance amount) }
    )
    (ok (+ current-balance amount))
  )
)

;; Admin function to toggle system status
(define-public (toggle-system-status)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set system-active (not (var-get system-active)))
    (ok (var-get system-active))
  )
)

;; read only functions

;; Get filter configuration for a user
(define-read-only (get-filter (user principal) (filter-id uint))
  (map-get? user-filters { user: user, filter-id: filter-id })
)

;; Get emotional profile for a user
(define-read-only (get-emotional-profile (user principal))
  (map-get? emotional-profiles { user: user })
)

;; Get calibration history entry
(define-read-only (get-calibration-history (user principal) (calibration-id uint))
  (map-get? calibration-history { user: user, calibration-id: calibration-id })
)

;; Get filter metrics
(define-read-only (get-filter-metrics (filter-id uint))
  (map-get? filter-metrics { filter-id: filter-id })
)

;; Get user balance
(define-read-only (get-user-balance (user principal))
  (default-to u0 (get balance (map-get? user-balances { user: user })))
)

;; Get system statistics
(define-read-only (get-system-stats)
  {
    total-filters: (var-get total-filters),
    total-calibrations: (var-get total-calibrations),
    system-active: (var-get system-active),
    calibration-fee: (var-get calibration-fee),
    contract-balance: (var-get contract-balance)
  }
)

;; Check if filter type is valid
(define-read-only (is-valid-filter-type (filter-type uint))
  (and
    (>= filter-type FILTER_CHILDHOOD)
    (<= filter-type FILTER_ADVENTURE)
  )
)

;; Check if intensity is valid
(define-read-only (is-valid-intensity (intensity uint))
  (and
    (>= intensity MIN_INTENSITY)
    (<= intensity MAX_INTENSITY)
  )
)

;; Check if emotional state is valid
(define-read-only (is-valid-emotional-state (state uint))
  (and
    (>= state EMOTIONAL_HAPPY)
    (<= state EMOTIONAL_CONTEMPLATIVE)
  )
)

;; Get recommended intensity based on emotional state and filter type
(define-read-only (get-recommended-intensity (filter-type uint) (emotional-state uint))
  (if (is-eq emotional-state EMOTIONAL_HAPPY)
    u75
    (if (is-eq emotional-state EMOTIONAL_SAD)
      u85
      (if (is-eq emotional-state EMOTIONAL_NOSTALGIC)
        u90
        (if (is-eq emotional-state EMOTIONAL_MELANCHOLY)
          u95
          (if (is-eq emotional-state EMOTIONAL_JOYFUL)
            u70
            u80 ;; EMOTIONAL_CONTEMPLATIVE
          )
        )
      )
    )
  )
)

;; private functions

;; Calculate optimal intensity based on target and emotional state
(define-private (calculate-optimal-intensity (target-intensity uint) (emotional-state uint))
  (let
    (
      (recommended (get-recommended-intensity u1 emotional-state))
      (weighted-target (/ (* target-intensity u7) u10))
      (weighted-recommended (/ (* recommended u3) u10))
    )
    (+ weighted-target weighted-recommended)
  )
)
