;; ========== CONSTANTS ==========

(define-constant MANAGER             tx-sender)
(define-constant ERR-NOT-MANAGER     (err u100))
(define-constant ERR-PAUSED          (err u101))
(define-constant ERR-ZERO-AMOUNT     (err u102))
(define-constant ERR-POOL-EXISTS     (err u103))
(define-constant ERR-POOL-MISSING    (err u104))
(define-constant ERR-OVER-CAP        (err u105))
(define-constant ERR-OVER-SUPPLY     (err u106))
(define-constant ERR-NO-ALLOCATION   (err u107))
(define-constant ERR-NOT-EXPIRED     (err u108))
(define-constant ERR-INSUF-HELD      (err u109))
(define-constant ERR-POOL-INACTIVE   (err u110))
(define-constant MIN-WINDOW          u10)        ;; minimum reservation window in blocks

;; ========== DATA VARS ==========

(define-data-var paused       bool false)
(define-data-var total-pools  uint u0)
(define-data-var total-allocs uint u0)

;; ========== DATA MAPS ==========

;; Resource pool registry
(define-map pools
  (string-ascii 32)
  {
    supply:       uint,   ;; total capacity units
    allocated:    uint,   ;; currently held units
    per-cap:      uint,   ;; max units any one principal can hold
    window:       uint,   ;; reservation lifespan in blocks
    active:       bool
  }
)

;; Per-principal per-pool allocation record
(define-map allocations
  { holder: principal, pool: (string-ascii 32) }
  {
    held:        uint,   ;; units currently held
    reserved-at: uint,   ;; block height when last allocated
    expires-at:  uint,   ;; block height when reservation expires
    total-taken: uint    ;; cumulative units ever requested
  }
)

;; ========== READ-ONLY ==========

(define-read-only (get-pool (name (string-ascii 32)))
  (map-get? pools name)
)

(define-read-only (get-allocation (holder principal) (pool (string-ascii 32)))
  (map-get? allocations { holder: holder, pool: pool })
)

(define-read-only (get-paused)       (var-get paused))
(define-read-only (get-total-pools)  (var-get total-pools))
(define-read-only (get-total-allocs) (var-get total-allocs))

(define-read-only (pool-available (name (string-ascii 32)))
  (match (map-get? pools name)
    entry (- (get supply entry) (get allocated entry))
    u0
  )
)

(define-read-only (is-expired (holder principal) (pool (string-ascii 32)))
  (match (map-get? allocations { holder: holder, pool: pool })
    entry (and (> (get held entry) u0) (>= stacks-block-height (get expires-at entry)))
    false
  )
)

(define-read-only (holder-available (holder principal) (pool (string-ascii 32)))
  (match (map-get? pools pool)
    p (let ((held (match (map-get? allocations { holder: holder, pool: pool })
                    a (get held a) u0)))
        (- (get per-cap p) held))
    u0
  )
)

;; ========== PRIVATE HELPERS ==========

(define-private (get-held (holder principal) (pool (string-ascii 32)))
  (match (map-get? allocations { holder: holder, pool: pool })
    entry (get held entry)
    u0
  )
)

(define-private (return-to-pool (name (string-ascii 32)) (amount uint))
  (match (map-get? pools name)
    entry (map-set pools name
            (merge entry { allocated: (- (get allocated entry) amount) }))
    false
  )
)

;; ========== PUBLIC FUNCTIONS ==========

(define-public (create-pool (name (string-ascii 32)) (supply uint) (per-cap uint) (window uint))
  (begin
    (asserts! (is-eq tx-sender MANAGER)     ERR-NOT-MANAGER)
    (asserts! (> supply u0)                 ERR-ZERO-AMOUNT)
    (asserts! (> per-cap u0)                ERR-ZERO-AMOUNT)
    (asserts! (>= window MIN-WINDOW)        ERR-ZERO-AMOUNT)
    (asserts! (is-none (map-get? pools name)) ERR-POOL-EXISTS)
    (map-set pools name
      { supply: supply, allocated: u0, per-cap: per-cap, window: window, active: true }
    )
    (var-set total-pools (+ (var-get total-pools) u1))
    (ok true)
  )
)

(define-public (request-allocation (pool (string-ascii 32)) (amount uint))
  (begin
    (asserts! (not (var-get paused)) ERR-PAUSED)
    (asserts! (> amount u0)          ERR-ZERO-AMOUNT)
    (let ((p (unwrap! (map-get? pools pool) ERR-POOL-MISSING)))
      (asserts! (get active p)                           ERR-POOL-INACTIVE)
      (asserts! (<= amount (pool-available pool))        ERR-OVER-SUPPLY)
      (asserts! (<= amount (holder-available tx-sender pool)) ERR-OVER-CAP)
      (let (
        (prev  (default-to
                 { held: u0, reserved-at: u0, expires-at: u0, total-taken: u0 }
                 (map-get? allocations { holder: tx-sender, pool: pool })))
        (exp   (+ stacks-block-height (get window p)))
      )
        (map-set allocations { holder: tx-sender, pool: pool }
          { held:        (+ (get held prev) amount),
            reserved-at: stacks-block-height,
            expires-at:  exp,
            total-taken: (+ (get total-taken prev) amount) }
        )
        (map-set pools pool (merge p { allocated: (+ (get allocated p) amount) }))
        (var-set total-allocs (+ (var-get total-allocs) u1))
        (ok exp)
      )
    )
  )
)

(define-public (release-allocation (pool (string-ascii 32)) (amount uint))
  (begin
    (asserts! (> amount u0) ERR-ZERO-AMOUNT)
    (let ((entry (unwrap! (map-get? allocations { holder: tx-sender, pool: pool })
                          ERR-NO-ALLOCATION)))
      (asserts! (>= (get held entry) amount) ERR-INSUF-HELD)
      (map-set allocations { holder: tx-sender, pool: pool }
        (merge entry { held: (- (get held entry) amount) })
      )
      (return-to-pool pool amount)
      (ok true)
    )
  )
)

(define-public (reclaim-expired (holder principal) (pool (string-ascii 32)))
  (begin
    (asserts! (is-eq tx-sender MANAGER) ERR-NOT-MANAGER)
    (asserts! (is-expired holder pool)  ERR-NOT-EXPIRED)
    (let ((entry (unwrap! (map-get? allocations { holder: holder, pool: pool })
                          ERR-NO-ALLOCATION)))
      (return-to-pool pool (get held entry))
      (map-set allocations { holder: holder, pool: pool }
        (merge entry { held: u0 })
      )
      (ok true)
    )
  )
)

;; ========== MANAGER FUNCTIONS ==========

(define-public (set-pool-active (name (string-ascii 32)) (state bool))
  (begin
    (asserts! (is-eq tx-sender MANAGER) ERR-NOT-MANAGER)
    (let ((p (unwrap! (map-get? pools name) ERR-POOL-MISSING)))
      (map-set pools name (merge p { active: state }))
      (ok true)
    )
  )
)

(define-public (set-paused (state bool))
  (begin
    (asserts! (is-eq tx-sender MANAGER) ERR-NOT-MANAGER)
    (var-set paused state)
    (ok true)
  )
)