;; title: bittersweet-memory-balancer
;; version: 1.0.0
;; summary: Maintain optimal ratios of joy and melancholy in compressed nostalgic memories
;; description: An advanced system that balances emotional components of memories to preserve authenticity while optimizing recall

;; traits
;;

;; token definitions
;;

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_INVALID_MEMORY (err u201))
(define-constant ERR_INVALID_RATIO (err u202))
(define-constant ERR_MEMORY_NOT_FOUND (err u203))
(define-constant ERR_BALANCE_FAILED (err u204))
(define-constant ERR_INSUFFICIENT_FUNDS (err u205))
(define-constant ERR_MEMORY_LOCKED (err u206))
(define-constant ERR_INVALID_EMOTION_LEVEL (err u207))

;; Emotion level constants (0-100)
(define-constant MAX_EMOTION_LEVEL u100)
(define-constant MIN_EMOTION_LEVEL u0)
(define-constant OPTIMAL_BALANCE_THRESHOLD u10)

;; Memory type constants
(define-constant MEMORY_CHILDHOOD u1)
(define-constant MEMORY_FAMILY u2)
(define-constant MEMORY_FRIENDSHIP u3)
(define-constant MEMORY_ACHIEVEMENT u4)
(define-constant MEMORY_LOSS u5)
(define-constant MEMORY_CELEBRATION u6)
(define-constant MEMORY_ADVENTURE u7)

;; Emotional states
(define-constant EMOTION_JOY u1)
(define-constant EMOTION_MELANCHOLY u2)
(define-constant EMOTION_NOSTALGIA u3)
(define-constant EMOTION_BITTERSWEET u4)
(define-constant EMOTION_CONTENTMENT u5)
(define-constant EMOTION_LONGING u6)

;; Balance operation fees
(define-constant BALANCE_FEE u15)
(define-constant COMPRESSION_FEE u20)
(define-constant ANALYSIS_FEE u5)

;; data vars
(define-data-var total-memories uint u0)
(define-data-var total-balance-operations uint u0)
(define-data-var system-enabled bool true)
(define-data-var global-joy-avg uint u50)
(define-data-var global-melancholy-avg uint u50)
(define-data-var contract-revenue uint u0)

;; data maps
;; Store compressed memories with emotional components
(define-map compressed-memories
  { owner: principal, memory-id: uint }
  {
    memory-type: uint,
    joy-level: uint,
    melancholy-level: uint,
    nostalgia-intensity: uint,
    compression-ratio: uint,
    last-balanced: uint,
    balance-count: uint,
    is-locked: bool,
    authenticity-score: uint
  }
)

;; Store user emotional patterns
(define-map user-emotional-patterns
  { user: principal }
  {
    preferred-joy-ratio: uint,
    preferred-melancholy-ratio: uint,
    sensitivity-level: uint,
    balance-preference: uint,
    total-memories: uint,
    last-pattern-update: uint
  }
)

;; Store balance operation history
(define-map balance-history
  { owner: principal, operation-id: uint }
  {
    memory-id: uint,
    old-joy-level: uint,
    new-joy-level: uint,
    old-melancholy-level: uint,
    new-melancholy-level: uint,
    operation-type: uint,
    timestamp: uint,
    success: bool
  }
)

;; Store memory analytics
(define-map memory-analytics
  { memory-id: uint }
  {
    access-count: uint,
    average-session-duration: uint,
    emotional-stability: uint,
    user-satisfaction: uint,
    last-accessed: uint,
    optimization-score: uint
  }
)

;; Store user account balances
(define-map user-accounts
  { user: principal }
  {
    balance: uint,
    total-spent: uint,
    membership-level: uint
  }
)

;; Store system configuration
(define-map system-config
  { config-key: (string-ascii 32) }
  { config-value: uint }
)

;; public functions

;; Compress and store a new memory with initial emotional balance
(define-public (compress-memory (memory-type uint) (initial-joy uint) (initial-melancholy uint) (nostalgia-intensity uint))
  (let
    (
      (memory-id (+ (var-get total-memories) u1))
      (user-balance (default-to u0 (get balance (map-get? user-accounts { user: tx-sender }))))
    )
    (asserts! (is-valid-memory-type memory-type) ERR_INVALID_MEMORY)
    (asserts! (is-valid-emotion-level initial-joy) ERR_INVALID_EMOTION_LEVEL)
    (asserts! (is-valid-emotion-level initial-melancholy) ERR_INVALID_EMOTION_LEVEL)
    (asserts! (is-valid-emotion-level nostalgia-intensity) ERR_INVALID_EMOTION_LEVEL)
    (asserts! (>= user-balance COMPRESSION_FEE) ERR_INSUFFICIENT_FUNDS)
    (asserts! (var-get system-enabled) ERR_UNAUTHORIZED)
    
    ;; Deduct compression fee
    (map-set user-accounts
      { user: tx-sender }
      {
        balance: (- user-balance COMPRESSION_FEE),
        total-spent: (+ (default-to u0 (get total-spent (map-get? user-accounts { user: tx-sender }))) COMPRESSION_FEE),
        membership-level: (calculate-membership-level (+ (default-to u0 (get total-spent (map-get? user-accounts { user: tx-sender }))) COMPRESSION_FEE))
      }
    )
    
    ;; Calculate initial compression ratio and authenticity
    (let
      (
        (compression-ratio (calculate-compression-ratio initial-joy initial-melancholy))
        (authenticity-score (calculate-authenticity-score initial-joy initial-melancholy nostalgia-intensity))
      )
      
      ;; Store compressed memory
      (map-set compressed-memories
        { owner: tx-sender, memory-id: memory-id }
        {
          memory-type: memory-type,
          joy-level: initial-joy,
          melancholy-level: initial-melancholy,
          nostalgia-intensity: nostalgia-intensity,
          compression-ratio: compression-ratio,
          last-balanced: stacks-block-height,
          balance-count: u0,
          is-locked: false,
          authenticity-score: authenticity-score
        }
      )
      
      ;; Initialize memory analytics
      (map-set memory-analytics
        { memory-id: memory-id }
        {
          access-count: u0,
          average-session-duration: u0,
          emotional-stability: u75,
          user-satisfaction: u50,
          last-accessed: stacks-block-height,
          optimization-score: u60
        }
      )
      
      ;; Update total memories counter
      (var-set total-memories memory-id)
      
      ;; Update contract revenue
      (var-set contract-revenue (+ (var-get contract-revenue) COMPRESSION_FEE))
      
      (ok memory-id)
    )
  )
)

;; Balance emotional components of a memory
(define-public (balance-memory (memory-id uint) (target-joy uint) (target-melancholy uint))
  (let
    (
      (memory-key { owner: tx-sender, memory-id: memory-id })
      (memory-data (unwrap! (map-get? compressed-memories memory-key) ERR_MEMORY_NOT_FOUND))
      (operation-id (+ (var-get total-balance-operations) u1))
      (user-balance (default-to u0 (get balance (map-get? user-accounts { user: tx-sender }))))
    )
    (asserts! (is-valid-emotion-level target-joy) ERR_INVALID_EMOTION_LEVEL)
    (asserts! (is-valid-emotion-level target-melancholy) ERR_INVALID_EMOTION_LEVEL)
    (asserts! (not (get is-locked memory-data)) ERR_MEMORY_LOCKED)
    (asserts! (>= user-balance BALANCE_FEE) ERR_INSUFFICIENT_FUNDS)
    
    ;; Deduct balance fee
    (map-set user-accounts
      { user: tx-sender }
      {
        balance: (- user-balance BALANCE_FEE),
        total-spent: (+ (get total-spent (default-to { balance: u0, total-spent: u0, membership-level: u1 } (map-get? user-accounts { user: tx-sender }))) BALANCE_FEE),
        membership-level: (get membership-level (default-to { balance: u0, total-spent: u0, membership-level: u1 } (map-get? user-accounts { user: tx-sender })))
      }
    )
    
    ;; Calculate optimal balance based on memory type and user preferences
    (let
      (
        (balanced-joy (calculate-balanced-emotion target-joy (get memory-type memory-data) EMOTION_JOY))
        (balanced-melancholy (calculate-balanced-emotion target-melancholy (get memory-type memory-data) EMOTION_MELANCHOLY))
        (old-joy (get joy-level memory-data))
        (old-melancholy (get melancholy-level memory-data))
        (new-authenticity (calculate-authenticity-score balanced-joy balanced-melancholy (get nostalgia-intensity memory-data)))
      )
      
      ;; Update memory with new emotional balance
      (map-set compressed-memories
        memory-key
        {
          memory-type: (get memory-type memory-data),
          joy-level: balanced-joy,
          melancholy-level: balanced-melancholy,
          nostalgia-intensity: (get nostalgia-intensity memory-data),
          compression-ratio: (calculate-compression-ratio balanced-joy balanced-melancholy),
          last-balanced: stacks-block-height,
          balance-count: (+ (get balance-count memory-data) u1),
          is-locked: false,
          authenticity-score: new-authenticity
        }
      )
      
      ;; Record balance operation
      (map-set balance-history
        { owner: tx-sender, operation-id: operation-id }
        {
          memory-id: memory-id,
          old-joy-level: old-joy,
          new-joy-level: balanced-joy,
          old-melancholy-level: old-melancholy,
          new-melancholy-level: balanced-melancholy,
          operation-type: u1, ;; Standard balance operation
          timestamp: stacks-block-height,
          success: true
        }
      )
      
      ;; Update operation counter
      (var-set total-balance-operations operation-id)
      
      ;; Update contract revenue
      (var-set contract-revenue (+ (var-get contract-revenue) BALANCE_FEE))
      
      (ok { new-joy: balanced-joy, new-melancholy: balanced-melancholy, authenticity: new-authenticity })
    )
  )
)

;; Update user emotional patterns for better balancing
(define-public (update-emotional-pattern (joy-preference uint) (melancholy-preference uint) (sensitivity uint))
  (begin
    (asserts! (<= joy-preference MAX_EMOTION_LEVEL) ERR_INVALID_RATIO)
    (asserts! (<= melancholy-preference MAX_EMOTION_LEVEL) ERR_INVALID_RATIO)
    (asserts! (<= sensitivity MAX_EMOTION_LEVEL) ERR_INVALID_EMOTION_LEVEL)
    
    (let
      (
        (current-pattern (default-to { preferred-joy-ratio: u50, preferred-melancholy-ratio: u50, sensitivity-level: u50, balance-preference: u50, total-memories: u0, last-pattern-update: u0 } (map-get? user-emotional-patterns { user: tx-sender })))
      )
      (map-set user-emotional-patterns
        { user: tx-sender }
        {
          preferred-joy-ratio: joy-preference,
          preferred-melancholy-ratio: melancholy-preference,
          sensitivity-level: sensitivity,
          balance-preference: (/ (+ joy-preference melancholy-preference) u2),
          total-memories: (get total-memories current-pattern),
          last-pattern-update: stacks-block-height
        }
      )
    )
    
    (ok true)
  )
)

;; Lock or unlock a memory to prevent accidental modification
(define-public (toggle-memory-lock (memory-id uint))
  (let
    (
      (memory-key { owner: tx-sender, memory-id: memory-id })
      (memory-data (unwrap! (map-get? compressed-memories memory-key) ERR_MEMORY_NOT_FOUND))
    )
    (map-set compressed-memories
      memory-key
      {
        memory-type: (get memory-type memory-data),
        joy-level: (get joy-level memory-data),
        melancholy-level: (get melancholy-level memory-data),
        nostalgia-intensity: (get nostalgia-intensity memory-data),
        compression-ratio: (get compression-ratio memory-data),
        last-balanced: (get last-balanced memory-data),
        balance-count: (get balance-count memory-data),
        is-locked: (not (get is-locked memory-data)),
        authenticity-score: (get authenticity-score memory-data)
      }
    )
    
    (ok (not (get is-locked memory-data)))
  )
)

;; Add funds to user account
(define-public (deposit-funds (amount uint))
  (let
    (
      (current-account (default-to { balance: u0, total-spent: u0, membership-level: u1 } (map-get? user-accounts { user: tx-sender })))
    )
    (map-set user-accounts
      { user: tx-sender }
      {
        balance: (+ (get balance current-account) amount),
        total-spent: (get total-spent current-account),
        membership-level: (get membership-level current-account)
      }
    )
    
    (ok (+ (get balance current-account) amount))
  )
)

;; Admin function to toggle system status
(define-public (toggle-system)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set system-enabled (not (var-get system-enabled)))
    (ok (var-get system-enabled))
  )
)

;; read only functions

;; Get compressed memory data
(define-read-only (get-memory (owner principal) (memory-id uint))
  (map-get? compressed-memories { owner: owner, memory-id: memory-id })
)

;; Get user emotional pattern
(define-read-only (get-user-pattern (user principal))
  (map-get? user-emotional-patterns { user: user })
)

;; Get balance operation history
(define-read-only (get-balance-history (owner principal) (operation-id uint))
  (map-get? balance-history { owner: owner, operation-id: operation-id })
)

;; Get memory analytics
(define-read-only (get-memory-analytics (memory-id uint))
  (map-get? memory-analytics { memory-id: memory-id })
)

;; Get user account information
(define-read-only (get-user-account (user principal))
  (map-get? user-accounts { user: user })
)

;; Get system statistics
(define-read-only (get-system-statistics)
  {
    total-memories: (var-get total-memories),
    total-balance-operations: (var-get total-balance-operations),
    system-enabled: (var-get system-enabled),
    global-joy-avg: (var-get global-joy-avg),
    global-melancholy-avg: (var-get global-melancholy-avg),
    contract-revenue: (var-get contract-revenue)
  }
)

;; Check if memory type is valid
(define-read-only (is-valid-memory-type (memory-type uint))
  (and
    (>= memory-type MEMORY_CHILDHOOD)
    (<= memory-type MEMORY_ADVENTURE)
  )
)

;; Check if emotion level is valid
(define-read-only (is-valid-emotion-level (level uint))
  (and
    (>= level MIN_EMOTION_LEVEL)
    (<= level MAX_EMOTION_LEVEL)
  )
)

;; Calculate optimal emotional balance for memory type
(define-read-only (get-optimal-balance (memory-type uint) (current-joy uint) (current-melancholy uint))
  (let
    (
      (type-modifier (get-type-balance-modifier memory-type))
      (joy-adjustment (/ (* current-joy type-modifier) u100))
      (melancholy-adjustment (/ (* current-melancholy (- u100 type-modifier)) u100))
    )
    {
      optimal-joy: (+ current-joy joy-adjustment),
      optimal-melancholy: (+ current-melancholy melancholy-adjustment),
      balance-score: (calculate-balance-score (+ current-joy joy-adjustment) (+ current-melancholy melancholy-adjustment))
    }
  )
)

;; Get memory type balance modifier
(define-read-only (get-type-balance-modifier (memory-type uint))
  (if (is-eq memory-type MEMORY_CELEBRATION)
    u75  ;; More joy for celebrations
    (if (is-eq memory-type MEMORY_LOSS)
      u25  ;; More melancholy for losses
      (if (is-eq memory-type MEMORY_CHILDHOOD)
        u65  ;; Slightly more joy for childhood
        (if (is-eq memory-type MEMORY_ACHIEVEMENT)
          u70  ;; More joy for achievements
          u50  ;; Balanced for other types
        )
      )
    )
  )
)

;; private functions

;; Calculate compression ratio based on emotional levels
(define-private (calculate-compression-ratio (joy uint) (melancholy uint))
  (let
    (
      (total-emotion (+ joy melancholy))
      (emotion-variance (if (> joy melancholy) (- joy melancholy) (- melancholy joy)))
    )
    (if (> total-emotion u0)
      (/ (* emotion-variance u100) total-emotion)
      u50
    )
  )
)

;; Calculate authenticity score
(define-private (calculate-authenticity-score (joy uint) (melancholy uint) (nostalgia uint))
  (let
    (
      (balance-factor (calculate-balance-score joy melancholy))
      (nostalgia-factor (/ (* nostalgia u3) u10))
      (harmony-factor (/ (* (+ joy melancholy) u4) u10))
    )
    (/ (+ balance-factor nostalgia-factor harmony-factor) u3)
  )
)

;; Calculate emotional balance score
(define-private (calculate-balance-score (joy uint) (melancholy uint))
  (let
    (
      (total (+ joy melancholy))
      (difference (if (> joy melancholy) (- joy melancholy) (- melancholy joy)))
    )
    (if (> total u0)
      (- u100 (/ (* difference u100) total))
      u50
    )
  )
)

;; Calculate balanced emotion based on memory type and emotion type
(define-private (calculate-balanced-emotion (target uint) (memory-type uint) (emotion-type uint))
  (let
    (
      (type-modifier (get-type-balance-modifier memory-type))
      (emotion-modifier (if (is-eq emotion-type EMOTION_JOY) type-modifier (- u100 type-modifier)))
    )
    (/ (* target (+ u100 emotion-modifier)) u200)
  )
)

;; Calculate membership level based on total spending
(define-private (calculate-membership-level (total-spent uint))
  (if (>= total-spent u1000)
    u4  ;; Premium
    (if (>= total-spent u500)
      u3  ;; Gold
      (if (>= total-spent u100)
        u2  ;; Silver
        u1  ;; Basic
      )
    )
  )
)
