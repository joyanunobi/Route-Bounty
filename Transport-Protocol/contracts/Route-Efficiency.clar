;; Route Optimization Reward System
;; A smart contract for rewarding drivers who optimize their delivery routes

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-input (err u103))
(define-constant err-insufficient-balance (err u104))
(define-constant err-unauthorized (err u105))
(define-constant err-route-not-completed (err u106))

;; Data Variables
(define-data-var reward-pool uint u0)
(define-data-var base-reward uint u1000)
(define-data-var efficiency-multiplier uint u150) ;; 1.5x represented as 150
(define-data-var route-counter uint u0)

;; Data Maps
(define-map routes
    uint
    {
        driver: principal,
        distance: uint,
        stops: uint,
        fuel-used: uint,
        time-taken: uint,
        efficiency-score: uint,
        completed: bool,
        timestamp: uint
    }
)

(define-map driver-stats
    principal
    {
        total-routes: uint,
        total-rewards: uint,
        average-efficiency: uint,
        last-route-id: uint
    }
)

(define-map route-rewards
    uint
    {
        amount: uint,
        claimed: bool
    }
)

;; Private Functions
(define-private (calculate-efficiency-score (distance uint) (stops uint) (fuel-used uint) (time-taken uint))
    (let
        (
            (distance-factor (/ (* distance u100) (+ fuel-used u1)))
            (time-factor (/ (* stops u100) (+ time-taken u1)))
            (efficiency (/ (+ distance-factor time-factor) u2))
        )
        efficiency
    )
)

(define-private (calculate-reward (efficiency-score uint))
    (let
        (
            (base (var-get base-reward))
            (multiplier (var-get efficiency-multiplier))
        )
        (if (> efficiency-score u50)
            (/ (* base multiplier efficiency-score) u10000)
            base
        )
    )
)

;; Public Functions

;; Submit a completed route
(define-public (submit-route (distance uint) (stops uint) (fuel-used uint) (time-taken uint))
    (let
        (
            (route-id (+ (var-get route-counter) u1))
            (efficiency (calculate-efficiency-score distance stops fuel-used time-taken))
            (reward (calculate-reward efficiency))
        )
        (asserts! (> distance u0) err-invalid-input)
        (asserts! (> stops u0) err-invalid-input)
        (asserts! (> fuel-used u0) err-invalid-input)
        (asserts! (> time-taken u0) err-invalid-input)
        (asserts! (>= (var-get reward-pool) reward) err-insufficient-balance)
        
        ;; Store route data
        (map-set routes route-id
            {
                driver: tx-sender,
                distance: distance,
                stops: stops,
                fuel-used: fuel-used,
                time-taken: time-taken,
                efficiency-score: efficiency,
                completed: true,
                timestamp: stacks-block-height
            }
        )
        
        ;; Store reward data
        (map-set route-rewards route-id
            {
                amount: reward,
                claimed: false
            }
        )
        
        ;; Update driver stats
        (match (map-get? driver-stats tx-sender)
            driver-data
                (map-set driver-stats tx-sender
                    {
                        total-routes: (+ (get total-routes driver-data) u1),
                        total-rewards: (get total-rewards driver-data),
                        average-efficiency: (/ (+ (* (get average-efficiency driver-data) (get total-routes driver-data)) efficiency) (+ (get total-routes driver-data) u1)),
                        last-route-id: route-id
                    }
                )
            (map-set driver-stats tx-sender
                {
                    total-routes: u1,
                    total-rewards: u0,
                    average-efficiency: efficiency,
                    last-route-id: route-id
                }
            )
        )
        
        ;; Update route counter
        (var-set route-counter route-id)
        
        (ok route-id)
    )
)

;; Claim reward for a completed route
(define-public (claim-reward (route-id uint))
    (let
        (
            (route-data (unwrap! (map-get? routes route-id) err-not-found))
            (reward-data (unwrap! (map-get? route-rewards route-id) err-not-found))
            (reward-amount (get amount reward-data))
            (driver-data (unwrap! (map-get? driver-stats tx-sender) err-not-found))
        )
        (asserts! (is-eq (get driver route-data) tx-sender) err-unauthorized)
        (asserts! (get completed route-data) err-route-not-completed)
        (asserts! (not (get claimed reward-data)) err-already-exists)
        (asserts! (>= (var-get reward-pool) reward-amount) err-insufficient-balance)
        
        ;; Mark reward as claimed
        (map-set route-rewards route-id
            {
                amount: reward-amount,
                claimed: true
            }
        )
        
        ;; Update driver total rewards
        (map-set driver-stats tx-sender
            (merge driver-data { total-rewards: (+ (get total-rewards driver-data) reward-amount) })
        )
        
        ;; Deduct from reward pool
        (var-set reward-pool (- (var-get reward-pool) reward-amount))
        
        (ok reward-amount)
    )
)

;; Add funds to the reward pool (owner only)
(define-public (fund-reward-pool (amount uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> amount u0) err-invalid-input)
        (var-set reward-pool (+ (var-get reward-pool) amount))
        (ok (var-get reward-pool))
    )
)

;; Update base reward (owner only)
(define-public (set-base-reward (new-reward uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> new-reward u0) err-invalid-input)
        (var-set base-reward new-reward)
        (ok new-reward)
    )
)

;; Update efficiency multiplier (owner only)
(define-public (set-efficiency-multiplier (new-multiplier uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> new-multiplier u0) err-invalid-input)
        (var-set efficiency-multiplier new-multiplier)
        (ok new-multiplier)
    )
)

;; Read-only Functions

;; Get route details
(define-read-only (get-route (route-id uint))
    (ok (map-get? routes route-id))
)

;; Get driver statistics
(define-read-only (get-driver-stats (driver principal))
    (ok (map-get? driver-stats driver))
)

;; Get route reward information
(define-read-only (get-route-reward (route-id uint))
    (ok (map-get? route-rewards route-id))
)

;; Get current reward pool balance
(define-read-only (get-reward-pool)
    (ok (var-get reward-pool))
)

;; Get base reward amount
(define-read-only (get-base-reward)
    (ok (var-get base-reward))
)

;; Get efficiency multiplier
(define-read-only (get-efficiency-multiplier)
    (ok (var-get efficiency-multiplier))
)

;; Get total number of routes
(define-read-only (get-route-count)
    (ok (var-get route-counter))
)

;; Check if caller is owner
(define-read-only (is-owner (caller principal))
    (ok (is-eq caller contract-owner))
)