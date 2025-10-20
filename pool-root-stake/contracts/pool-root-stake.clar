;; PoolRootStake - Synthetic Asset Protocol
;; A simplified implementation for Stacks blockchain

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-insufficient-balance (err u101))
(define-constant err-invalid-amount (err u102))
(define-constant err-pool-not-found (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-insufficient-collateral (err u105))

;; Data Variables
(define-data-var total-pools uint u0)
(define-data-var minting-fee-bps uint u50) ;; 0.5% in basis points
(define-data-var performance-fee-bps uint u200) ;; 2% in basis points
(define-data-var min-collateral-ratio uint u150) ;; 150% minimum collateralization

;; Data Maps
(define-map pools
  { pool-id: uint }
  {
    name: (string-ascii 50),
    total-staked: uint,
    total-ytoken-minted: uint,
    yield-rate: uint, ;; basis points per year
    is-active: bool,
    created-at: uint
  }
)

(define-map user-stakes
  { user: principal, pool-id: uint }
  {
    staked-amount: uint,
    ytoken-balance: uint,
    last-claim-height: uint
  }
)

(define-map ytoken-balances
  { user: principal }
  { balance: uint }
)

(define-map governance-votes
  { proposal-id: uint, voter: principal }
  { vote-weight: uint, in-favor: bool }
)

;; Read-only functions
(define-read-only (get-pool (pool-id uint))
  (map-get? pools { pool-id: pool-id })
)

(define-read-only (get-user-stake (user principal) (pool-id uint))
  (map-get? user-stakes { user: user, pool-id: pool-id })
)

(define-read-only (get-ytoken-balance (user principal))
  (default-to { balance: u0 } (map-get? ytoken-balances { user: user }))
)

(define-read-only (get-collateral-ratio (user principal) (pool-id uint))
  (let
    (
      (stake (default-to { staked-amount: u0, ytoken-balance: u0, last-claim-height: u0 }
                          (map-get? user-stakes { user: user, pool-id: pool-id })))
    )
    (if (is-eq (get ytoken-balance stake) u0)
      u0
      (/ (* (get staked-amount stake) u100) (get ytoken-balance stake))
    )
  )
)

(define-read-only (calculate-minting-fee (amount uint))
  (/ (* amount (var-get minting-fee-bps)) u10000)
)

;; Public functions

;; Create a new liquidity pool
(define-public (create-pool (name (string-ascii 50)) (yield-rate uint))
  (let
    (
      (new-pool-id (+ (var-get total-pools) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-none (map-get? pools { pool-id: new-pool-id })) err-already-exists)
    
    (map-set pools
      { pool-id: new-pool-id }
      {
        name: name,
        total-staked: u0,
        total-ytoken-minted: u0,
        yield-rate: yield-rate,
        is-active: true,
        created-at: block-height
      }
    )
    (var-set total-pools new-pool-id)
    (ok new-pool-id)
  )
)

;; Stake assets to a pool and mint yTokens
(define-public (stake-and-mint (pool-id uint) (amount uint))
  (let
    (
      (pool (unwrap! (map-get? pools { pool-id: pool-id }) err-pool-not-found))
      (existing-stake (default-to { staked-amount: u0, ytoken-balance: u0, last-claim-height: block-height }
                                   (map-get? user-stakes { user: tx-sender, pool-id: pool-id })))
      (fee (calculate-minting-fee amount))
      (net-amount (- amount fee))
      (ytoken-amount (/ (* net-amount u100) (var-get min-collateral-ratio)))
    )
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (get is-active pool) err-pool-not-found)
    
    ;; Update user stake
    (map-set user-stakes
      { user: tx-sender, pool-id: pool-id }
      {
        staked-amount: (+ (get staked-amount existing-stake) net-amount),
        ytoken-balance: (+ (get ytoken-balance existing-stake) ytoken-amount),
        last-claim-height: block-height
      }
    )
    
    ;; Update pool totals
    (map-set pools
      { pool-id: pool-id }
      (merge pool {
        total-staked: (+ (get total-staked pool) net-amount),
        total-ytoken-minted: (+ (get total-ytoken-minted pool) ytoken-amount)
      })
    )
    
    ;; Update yToken balance
    (let
      (
        (current-balance (get balance (get-ytoken-balance tx-sender)))
      )
      (map-set ytoken-balances
        { user: tx-sender }
        { balance: (+ current-balance ytoken-amount) }
      )
    )
    
    (ok ytoken-amount)
  )
)

;; Burn yTokens and withdraw stake
(define-public (burn-and-withdraw (pool-id uint) (ytoken-amount uint))
  (let
    (
      (pool (unwrap! (map-get? pools { pool-id: pool-id }) err-pool-not-found))
      (stake (unwrap! (map-get? user-stakes { user: tx-sender, pool-id: pool-id }) err-insufficient-balance))
      (withdrawal-amount (/ (* ytoken-amount (get staked-amount stake)) (get ytoken-balance stake)))
    )
    (asserts! (>= (get ytoken-balance stake) ytoken-amount) err-insufficient-balance)
    (asserts! (> ytoken-amount u0) err-invalid-amount)
    
    ;; Update user stake
    (map-set user-stakes
      { user: tx-sender, pool-id: pool-id }
      {
        staked-amount: (- (get staked-amount stake) withdrawal-amount),
        ytoken-balance: (- (get ytoken-balance stake) ytoken-amount),
        last-claim-height: block-height
      }
    )
    
    ;; Update pool totals
    (map-set pools
      { pool-id: pool-id }
      (merge pool {
        total-staked: (- (get total-staked pool) withdrawal-amount),
        total-ytoken-minted: (- (get total-ytoken-minted pool) ytoken-amount)
      })
    )
    
    ;; Update yToken balance
    (let
      (
        (current-balance (get balance (get-ytoken-balance tx-sender)))
      )
      (map-set ytoken-balances
        { user: tx-sender }
        { balance: (- current-balance ytoken-amount) }
      )
    )
    
    (ok withdrawal-amount)
  )
)

;; Claim accumulated yield
(define-public (claim-yield (pool-id uint))
  (let
    (
      (pool (unwrap! (map-get? pools { pool-id: pool-id }) err-pool-not-found))
      (stake (unwrap! (map-get? user-stakes { user: tx-sender, pool-id: pool-id }) err-insufficient-balance))
      (blocks-elapsed (- block-height (get last-claim-height stake)))
      (yield-amount (/ (* (* (get staked-amount stake) (get yield-rate pool)) blocks-elapsed) u5256000)) ;; Approx blocks per year
      (fee (/ (* yield-amount (var-get performance-fee-bps)) u10000))
      (net-yield (- yield-amount fee))
    )
    ;; Update last claim height
    (map-set user-stakes
      { user: tx-sender, pool-id: pool-id }
      (merge stake { last-claim-height: block-height })
    )
    
    (ok net-yield)
  )
)

;; Admin function to update yield rate
(define-public (update-yield-rate (pool-id uint) (new-rate uint))
  (let
    (
      (pool (unwrap! (map-get? pools { pool-id: pool-id }) err-pool-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set pools
      { pool-id: pool-id }
      (merge pool { yield-rate: new-rate })
    )
    (ok true)
  )
)

;; Admin function to update fees
(define-public (update-fees (new-minting-fee uint) (new-performance-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set minting-fee-bps new-minting-fee)
    (var-set performance-fee-bps new-performance-fee)
    (ok true)
  )
)

;; Admin function to pause/unpause pool
(define-public (toggle-pool-status (pool-id uint))
  (let
    (
      (pool (unwrap! (map-get? pools { pool-id: pool-id }) err-pool-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set pools
      { pool-id: pool-id }
      (merge pool { is-active: (not (get is-active pool)) })
    )
    (ok true)
  )
)