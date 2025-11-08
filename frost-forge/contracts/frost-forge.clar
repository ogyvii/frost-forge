;; Frost Forge - Temperature-Based DeFi Protocol
;; A revolutionary AMM with thermal tokenomics and dynamic liquidity

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-insufficient-balance (err u101))
(define-constant err-invalid-amount (err u102))
(define-constant err-pool-not-found (err u103))
(define-constant err-invalid-temperature (err u104))
(define-constant err-slippage-exceeded (err u105))
(define-constant err-unauthorized (err u106))

;; Temperature thresholds (in basis points, 0-10000)
(define-constant temp-cold u2000)      ;; Below 20% = cold
(define-constant temp-warm u5000)      ;; 20-50% = warm  
(define-constant temp-hot u8000)       ;; Above 80% = hot

;; Fee structure (in basis points)
(define-constant fee-cold u10)         ;; 0.1% for cold pools
(define-constant fee-warm u30)         ;; 0.3% for warm pools
(define-constant fee-hot u50)          ;; 0.5% for hot pools

;; Token supply caps
(define-constant frost-supply u1000000000000) ;; 1M FROST tokens (6 decimals)
(define-constant initial-temp u5000)          ;; Start at 50% temperature

;; Data Variables
(define-data-var total-frost-supply uint u0)
(define-data-var total-crystal-supply uint u0)
(define-data-var total-vapor-supply uint u0)
(define-data-var protocol-paused bool false)

;; Data Maps

;; FROST Governance Token Balances
(define-map frost-balances principal uint)

;; CRYSTAL Yield-Bearing Token Balances
(define-map crystal-balances principal uint)

;; VAPOR Gas-Optimized Token Balances
(define-map vapor-balances principal uint)

;; Liquidity Pools
(define-map liquidity-pools
    { pool-id: uint }
    {
        token-a: principal,
        token-b: principal,
        reserve-a: uint,
        reserve-b: uint,
        temperature: uint,
        total-shares: uint,
        last-update: uint,
        phase: (string-ascii 10) ;; "cold", "warm", "hot"
    }
)

;; User liquidity positions
(define-map user-liquidity
    { user: principal, pool-id: uint }
    {
        shares: uint,
        frost-staked: uint,
        crystal-earned: uint
    }
)

;; Pool counter
(define-data-var pool-counter uint u0)

;; Governance voting power (temperature-weighted)
(define-map voting-power principal uint)

;; Read-only functions

(define-read-only (get-frost-balance (account principal))
    (default-to u0 (map-get? frost-balances account))
)

(define-read-only (get-crystal-balance (account principal))
    (default-to u0 (map-get? crystal-balances account))
)

(define-read-only (get-vapor-balance (account principal))
    (default-to u0 (map-get? vapor-balances account))
)

(define-read-only (get-pool-info (pool-id uint))
    (map-get? liquidity-pools { pool-id: pool-id })
)

(define-read-only (get-user-position (user principal) (pool-id uint))
    (map-get? user-liquidity { user: user, pool-id: pool-id })
)

(define-read-only (get-voting-power (user principal))
    (default-to u0 (map-get? voting-power user))
)

(define-read-only (calculate-temperature (reserve-a uint) (reserve-b uint) (volume-24h uint))
    (let
        (
            (total-liquidity (+ reserve-a reserve-b))
            (activity-ratio (if (> total-liquidity u0)
                (/ (* volume-24h u10000) total-liquidity)
                u0
            ))
        )
        (if (> activity-ratio u10000)
            u10000
            activity-ratio
        )
    )
)

(define-read-only (get-trading-fee (temperature uint))
    (if (<= temperature temp-cold)
        fee-cold
        (if (<= temperature temp-warm)
            fee-warm
            fee-hot
        )
    )
)

(define-read-only (get-phase-from-temp (temperature uint))
    (if (<= temperature temp-cold)
        "cold"
        (if (<= temperature temp-hot)
            "warm"
            "hot"
        )
    )
)

;; Private helper functions

(define-private (min (a uint) (b uint))
    (if (< a b) a b)
)

;; Simple square root approximation using Newton's method (fixed iterations)
(define-private (sqrti (n uint))
    (if (<= n u1)
        n
        (let
            (
                (guess1 (/ n u2))
                (guess2 (/ (+ guess1 (/ n guess1)) u2))
                (guess3 (/ (+ guess2 (/ n guess2)) u2))
                (guess4 (/ (+ guess3 (/ n guess3)) u2))
                (guess5 (/ (+ guess4 (/ n guess4)) u2))
            )
            guess5
        )
    )
)

;; Private functions

(define-private (mint-frost (recipient principal) (amount uint))
    (let
        (
            (current-balance (get-frost-balance recipient))
            (new-supply (+ (var-get total-frost-supply) amount))
        )
        (asserts! (<= new-supply frost-supply) err-invalid-amount)
        (map-set frost-balances recipient (+ current-balance amount))
        (var-set total-frost-supply new-supply)
        (ok amount)
    )
)

(define-private (mint-crystal (recipient principal) (amount uint))
    (let
        (
            (current-balance (get-crystal-balance recipient))
        )
        (map-set crystal-balances recipient (+ current-balance amount))
        (var-set total-crystal-supply (+ (var-get total-crystal-supply) amount))
        (ok amount)
    )
)

(define-private (mint-vapor (recipient principal) (amount uint))
    (let
        (
            (current-balance (get-vapor-balance recipient))
        )
        (map-set vapor-balances recipient (+ current-balance amount))
        (var-set total-vapor-supply (+ (var-get total-vapor-supply) amount))
        (ok amount)
    )
)

(define-private (burn-frost (account principal) (amount uint))
    (let
        (
            (current-balance (get-frost-balance account))
        )
        (asserts! (>= current-balance amount) err-insufficient-balance)
        (map-set frost-balances account (- current-balance amount))
        (var-set total-frost-supply (- (var-get total-frost-supply) amount))
        (ok amount)
    )
)

(define-private (update-voting-power (user principal) (cold-pool-shares uint))
    (let
        (
            (base-power (get-frost-balance user))
            ;; Cold pool LPs get 2x voting power
            (bonus-power (* cold-pool-shares u2))
            (total-power (+ base-power bonus-power))
        )
        (map-set voting-power user total-power)
        (ok total-power)
    )
)

;; Public functions

;; Initialize protocol with initial FROST distribution
(define-public (initialize (initial-amount uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-eq (var-get total-frost-supply) u0) err-unauthorized)
        (try! (mint-frost contract-owner initial-amount))
        (ok true)
    )
)

;; Create a new liquidity pool
(define-public (create-pool (token-a principal) (token-b principal))
    (let
        (
            (new-pool-id (+ (var-get pool-counter) u1))
        )
        (asserts! (not (var-get protocol-paused)) err-unauthorized)
        (map-set liquidity-pools
            { pool-id: new-pool-id }
            {
                token-a: token-a,
                token-b: token-b,
                reserve-a: u0,
                reserve-b: u0,
                temperature: initial-temp,
                total-shares: u0,
                last-update: block-height,
                phase: "warm"
            }
        )
        (var-set pool-counter new-pool-id)
        (ok new-pool-id)
    )
)

;; Add liquidity to a pool
(define-public (add-liquidity (pool-id uint) (amount-a uint) (amount-b uint) (min-shares uint))
    (let
        (
            (pool (unwrap! (get-pool-info pool-id) err-pool-not-found))
            (current-shares (get total-shares pool))
            (reserve-a (get reserve-a pool))
            (reserve-b (get reserve-b pool))
            (shares-to-mint 
                (if (is-eq current-shares u0)
                    ;; First liquidity provider
                    (sqrti (* amount-a amount-b))
                    ;; Subsequent providers
                    (min 
                        (/ (* amount-a current-shares) reserve-a)
                        (/ (* amount-b current-shares) reserve-b)
                    )
                )
            )
            (user-pos (default-to 
                { shares: u0, frost-staked: u0, crystal-earned: u0 }
                (get-user-position tx-sender pool-id)
            ))
        )
        (asserts! (not (var-get protocol-paused)) err-unauthorized)
        (asserts! (>= shares-to-mint min-shares) err-slippage-exceeded)
        (asserts! (and (> amount-a u0) (> amount-b u0)) err-invalid-amount)
        
        ;; Update pool reserves
        (map-set liquidity-pools
            { pool-id: pool-id }
            (merge pool {
                reserve-a: (+ reserve-a amount-a),
                reserve-b: (+ reserve-b amount-b),
                total-shares: (+ current-shares shares-to-mint),
                last-update: block-height
            })
        )
        
        ;; Update user position
        (map-set user-liquidity
            { user: tx-sender, pool-id: pool-id }
            {
                shares: (+ (get shares user-pos) shares-to-mint),
                frost-staked: (get frost-staked user-pos),
                crystal-earned: (get crystal-earned user-pos)
            }
        )
        
        ;; Mint CRYSTAL yield tokens (1% of liquidity added)
        (unwrap-panic (mint-crystal tx-sender (/ (+ amount-a amount-b) u100)))
        
        (ok shares-to-mint)
    )
)

;; Remove liquidity from a pool
(define-public (remove-liquidity (pool-id uint) (shares uint) (min-amount-a uint) (min-amount-b uint))
    (let
        (
            (pool (unwrap! (get-pool-info pool-id) err-pool-not-found))
            (user-pos (unwrap! (get-user-position tx-sender pool-id) err-unauthorized))
            (total-shares (get total-shares pool))
            (reserve-a (get reserve-a pool))
            (reserve-b (get reserve-b pool))
            (amount-a (/ (* shares reserve-a) total-shares))
            (amount-b (/ (* shares reserve-b) total-shares))
        )
        (asserts! (not (var-get protocol-paused)) err-unauthorized)
        (asserts! (>= (get shares user-pos) shares) err-insufficient-balance)
        (asserts! (and (>= amount-a min-amount-a) (>= amount-b min-amount-b)) err-slippage-exceeded)
        
        ;; Update pool
        (map-set liquidity-pools
            { pool-id: pool-id }
            (merge pool {
                reserve-a: (- reserve-a amount-a),
                reserve-b: (- reserve-b amount-b),
                total-shares: (- total-shares shares),
                last-update: block-height
            })
        )
        
        ;; Update user position
        (map-set user-liquidity
            { user: tx-sender, pool-id: pool-id }
            (merge user-pos {
                shares: (- (get shares user-pos) shares)
            })
        )
        
        (ok { amount-a: amount-a, amount-b: amount-b })
    )
)

;; Swap tokens using the AMM
(define-public (swap (pool-id uint) (amount-in uint) (token-in principal) (min-amount-out uint))
    (let
        (
            (pool (unwrap! (get-pool-info pool-id) err-pool-not-found))
            (temperature (get temperature pool))
            (fee (get-trading-fee temperature))
            (amount-in-with-fee (- amount-in (/ (* amount-in fee) u10000)))
            (is-token-a (is-eq token-in (get token-a pool)))
            (reserve-in (if is-token-a (get reserve-a pool) (get reserve-b pool)))
            (reserve-out (if is-token-a (get reserve-b pool) (get reserve-a pool)))
            ;; Constant product formula: x * y = k
            (amount-out (/ (* amount-in-with-fee reserve-out) (+ reserve-in amount-in-with-fee)))
        )
        (asserts! (not (var-get protocol-paused)) err-unauthorized)
        (asserts! (> amount-in u0) err-invalid-amount)
        (asserts! (>= amount-out min-amount-out) err-slippage-exceeded)
        
        ;; Update pool reserves
        (map-set liquidity-pools
            { pool-id: pool-id }
            (merge pool {
                reserve-a: (if is-token-a (+ reserve-in amount-in) (- reserve-out amount-out)),
                reserve-b: (if is-token-a (- reserve-out amount-out) (+ reserve-in amount-in)),
                last-update: block-height
            })
        )
        
        ;; Mint VAPOR gas tokens for traders (0.1% of trade)
        (unwrap-panic (mint-vapor tx-sender (/ amount-in u1000)))
        
        (ok amount-out)
    )
)

;; Update pool temperature based on activity
(define-public (update-pool-temperature (pool-id uint) (volume-24h uint))
    (let
        (
            (pool (unwrap! (get-pool-info pool-id) err-pool-not-found))
            (new-temp (calculate-temperature (get reserve-a pool) (get reserve-b pool) volume-24h))
            (new-phase (get-phase-from-temp new-temp))
        )
        (map-set liquidity-pools
            { pool-id: pool-id }
            (merge pool {
                temperature: new-temp,
                phase: new-phase,
                last-update: block-height
            })
        )
        (ok new-temp)
    )
)

;; Flash freeze - rapid liquidity deployment
(define-public (flash-freeze (pool-id uint) (frost-amount uint))
    (let
        (
            (pool (unwrap! (get-pool-info pool-id) err-pool-not-found))
            (user-balance (get-frost-balance tx-sender))
        )
        (asserts! (>= user-balance frost-amount) err-insufficient-balance)
        (asserts! (is-eq (get phase pool) "cold") err-unauthorized)
        
        ;; Stake FROST tokens for enhanced yield
        (try! (burn-frost tx-sender frost-amount))
        
        (let
            (
                (user-pos (default-to 
                    { shares: u0, frost-staked: u0, crystal-earned: u0 }
                    (get-user-position tx-sender pool-id)
                ))
            )
            (map-set user-liquidity
                { user: tx-sender, pool-id: pool-id }
                (merge user-pos {
                    frost-staked: (+ (get frost-staked user-pos) frost-amount)
                })
            )
            
            ;; Update voting power (cold pool bonus)
            (unwrap-panic (update-voting-power tx-sender (get shares user-pos)))
            
            ;; Mint 10% CRYSTAL as reward
            (unwrap-panic (mint-crystal tx-sender (/ frost-amount u10)))
            
            (ok true)
        )
    )
)

;; Sublimation - convert between token states
(define-public (sublimate-frost-to-vapor (amount uint))
    (let
        (
            (user-balance (get-frost-balance tx-sender))
        )
        (asserts! (>= user-balance amount) err-insufficient-balance)
        (try! (burn-frost tx-sender amount))
        ;; 1 FROST = 10 VAPOR
        (unwrap-panic (mint-vapor tx-sender (* amount u10)))
        (ok true)
    )
)

;; Convert CRYSTAL to FROST (redemption)
(define-public (crystallize-to-frost (amount uint))
    (let
        (
            (user-balance (get-crystal-balance tx-sender))
        )
        (asserts! (>= user-balance amount) err-insufficient-balance)
        
        ;; Burn CRYSTAL
        (map-set crystal-balances tx-sender (- user-balance amount))
        (var-set total-crystal-supply (- (var-get total-crystal-supply) amount))
        
        ;; Mint FROST (1:1 ratio)
        (try! (mint-frost tx-sender amount))
        (ok true)
    )
)

;; Admin functions

(define-public (toggle-pause)
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set protocol-paused (not (var-get protocol-paused)))
        (ok (var-get protocol-paused))
    )
)

;; Initialize contract with owner's initial FROST allocation
(begin
    (try! (mint-frost contract-owner u100000000))  ;; 100 FROST initial supply
)
