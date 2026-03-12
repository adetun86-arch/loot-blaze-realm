;; LootBlazeRealm - Revolutionary Blockchain Gaming Ecosystem
;; Adaptive loot generation and cross-game asset evolution platform
;; Clarity 2 - Epoch 2.1

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INSUFFICIENT-BALANCE (err u103))
(define-constant ERR-INVALID-PRICE (err u104))
(define-constant ERR-ASSET-LOCKED (err u105))
(define-constant ERR-INVALID-STAKE (err u106))
(define-constant ERR-COOLDOWN-ACTIVE (err u107))

;; Data Variables
(define-data-var asset-id-nonce uint u0)
(define-data-var blaze-per-block uint u100)
(define-data-var evolution-threshold uint u1000)
(define-data-var marketplace-fee-percentage uint u250) ;; 2.5%

;; Asset Types
(define-constant ASSET-TYPE-WEAPON u1)
(define-constant ASSET-TYPE-ARMOR u2)
(define-constant ASSET-TYPE-COMPANION u3)

;; Rarity Tiers
(define-constant RARITY-COMMON u1)
(define-constant RARITY-RARE u2)
(define-constant RARITY-EPIC u3)
(define-constant RARITY-LEGENDARY u4)

;; NFT Asset Structure
(define-map assets
    { asset-id: uint }
    {
        owner: principal,
        asset-type: uint,
        rarity: uint,
        experience: uint,
        evolution-level: uint,
        base-power: uint,
        current-power: uint,
        creation-block: uint,
        last-activity-block: uint,
        is-staked: bool,
        is-listed: bool
    }
)

;; BLAZE Token Balances
(define-map blaze-balances principal uint)

;; Total BLAZE Supply
(define-data-var total-blaze-supply uint u0)

;; Staking Information
(define-map staking-info
    { asset-id: uint }
    {
        staker: principal,
        stake-start-block: uint,
        accumulated-rewards: uint
    }
)

;; Marketplace Listings
(define-map marketplace-listings
    { asset-id: uint }
    {
        seller: principal,
        price: uint,
        listed-at-block: uint
    }
)

;; Rental Contracts
(define-map rental-contracts
    { asset-id: uint }
    {
        owner: principal,
        renter: principal,
        rental-price-per-block: uint,
        rental-start-block: uint,
        rental-end-block: uint
    }
)

;; Gameplay Statistics
(define-map gameplay-stats
    { player: principal }
    {
        total-dungeons-completed: uint,
        total-pvp-wins: uint,
        total-resources-gathered: uint,
        total-experience-earned: uint
    }
)

;; Governance Proposals
(define-map proposals
    { proposal-id: uint }
    {
        proposer: principal,
        description: (string-ascii 256),
        votes-for: uint,
        votes-against: uint,
        executed: bool,
        proposal-block: uint
    }
)

(define-data-var proposal-nonce uint u0)

;; Read-only functions

(define-read-only (get-asset (asset-id uint))
    (map-get? assets { asset-id: asset-id })
)

(define-read-only (get-blaze-balance (account principal))
    (default-to u0 (map-get? blaze-balances account))
)

(define-read-only (get-total-blaze-supply)
    (var-get total-blaze-supply)
)

(define-read-only (get-staking-info (asset-id uint))
    (map-get? staking-info { asset-id: asset-id })
)

(define-read-only (get-marketplace-listing (asset-id uint))
    (map-get? marketplace-listings { asset-id: asset-id })
)

(define-read-only (get-gameplay-stats (player principal))
    (default-to 
        { total-dungeons-completed: u0, total-pvp-wins: u0, total-resources-gathered: u0, total-experience-earned: u0 }
        (map-get? gameplay-stats { player: player })
    )
)

(define-read-only (calculate-asset-power (asset-id uint))
    (let (
        (asset-data (unwrap! (get-asset asset-id) (err u0)))
    )
        (ok (+ (get base-power asset-data) (* (get evolution-level asset-data) u50)))
    )
)

(define-read-only (calculate-staking-rewards (asset-id uint))
    (match (get-staking-info asset-id)
        staking-data
            (let (
                (asset-data (unwrap! (get-asset asset-id) (err u0)))
                (blocks-staked (- block-height (get stake-start-block staking-data)))
                (rarity-multiplier (get rarity asset-data))
                (evolution-multiplier (+ u1 (get evolution-level asset-data)))
            )
                (ok (+ 
                    (get accumulated-rewards staking-data)
                    (* blocks-staked (var-get blaze-per-block) rarity-multiplier evolution-multiplier)
                ))
            )
        (err u0)
    )
)

;; Private functions

(define-private (mint-blaze (recipient principal) (amount uint))
    (begin
        (map-set blaze-balances recipient (+ (get-blaze-balance recipient) amount))
        (var-set total-blaze-supply (+ (var-get total-blaze-supply) amount))
        (ok true)
    )
)

(define-private (burn-blaze (account principal) (amount uint))
    (let (
        (current-balance (get-blaze-balance account))
    )
        (asserts! (>= current-balance amount) ERR-INSUFFICIENT-BALANCE)
        (map-set blaze-balances account (- current-balance amount))
        (var-set total-blaze-supply (- (var-get total-blaze-supply) amount))
        (ok true)
    )
)

(define-private (transfer-blaze (sender principal) (recipient principal) (amount uint))
    (let (
        (sender-balance (get-blaze-balance sender))
    )
        (asserts! (>= sender-balance amount) ERR-INSUFFICIENT-BALANCE)
        (map-set blaze-balances sender (- sender-balance amount))
        (map-set blaze-balances recipient (+ (get-blaze-balance recipient) amount))
        (ok true)
    )
)

;; Public functions

;; Mint new NFT asset
(define-public (mint-asset (asset-type uint) (rarity uint) (base-power uint))
    (let (
        (new-asset-id (+ (var-get asset-id-nonce) u1))
    )
        (asserts! (and (>= asset-type ASSET-TYPE-WEAPON) (<= asset-type ASSET-TYPE-COMPANION)) ERR-NOT-AUTHORIZED)
        (asserts! (and (>= rarity RARITY-COMMON) (<= rarity RARITY-LEGENDARY)) ERR-NOT-AUTHORIZED)
        
        (map-set assets
            { asset-id: new-asset-id }
            {
                owner: tx-sender,
                asset-type: asset-type,
                rarity: rarity,
                experience: u0,
                evolution-level: u1,
                base-power: base-power,
                current-power: base-power,
                creation-block: block-height,
                last-activity-block: block-height,
                is-staked: false,
                is-listed: false
            }
        )
        
        (var-set asset-id-nonce new-asset-id)
        (ok new-asset-id)
    )
)

;; Record gameplay activity and earn experience
(define-public (complete-dungeon (asset-id uint) (experience-gained uint))
    (let (
        (asset-data (unwrap! (get-asset asset-id) ERR-NOT-FOUND))
        (player-stats (get-gameplay-stats tx-sender))
    )
        (asserts! (is-eq (get owner asset-data) tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (not (get is-staked asset-data)) ERR-ASSET-LOCKED)
        
        ;; Update asset experience
        (map-set assets
            { asset-id: asset-id }
            (merge asset-data {
                experience: (+ (get experience asset-data) experience-gained),
                last-activity-block: block-height
            })
        )
        
        ;; Update player stats
        (map-set gameplay-stats
            { player: tx-sender }
            {
                total-dungeons-completed: (+ (get total-dungeons-completed player-stats) u1),
                total-pvp-wins: (get total-pvp-wins player-stats),
                total-resources-gathered: (get total-resources-gathered player-stats),
                total-experience-earned: (+ (get total-experience-earned player-stats) experience-gained)
            }
        )
        
        ;; Mint BLAZE rewards based on experience
        (mint-blaze tx-sender (/ experience-gained u10))
    )
)

;; Record PvP victory
(define-public (record-pvp-win (asset-id uint))
    (let (
        (asset-data (unwrap! (get-asset asset-id) ERR-NOT-FOUND))
        (player-stats (get-gameplay-stats tx-sender))
    )
        (asserts! (is-eq (get owner asset-data) tx-sender) ERR-NOT-AUTHORIZED)
        
        ;; Update player stats
        (map-set gameplay-stats
            { player: tx-sender }
            {
                total-dungeons-completed: (get total-dungeons-completed player-stats),
                total-pvp-wins: (+ (get total-pvp-wins player-stats) u1),
                total-resources-gathered: (get total-resources-gathered player-stats),
                total-experience-earned: (get total-experience-earned player-stats)
            }
        )
        
        ;; Award bonus BLAZE for PvP wins
        (mint-blaze tx-sender u500)
    )
)

;; Evolve asset to next level
(define-public (evolve-asset (asset-id uint))
    (let (
        (asset-data (unwrap! (get-asset asset-id) ERR-NOT-FOUND))
        (required-exp (var-get evolution-threshold))
    )
        (asserts! (is-eq (get owner asset-data) tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (>= (get experience asset-data) (* required-exp (get evolution-level asset-data))) ERR-INVALID-STAKE)
        
        (map-set assets
            { asset-id: asset-id }
            (merge asset-data {
                evolution-level: (+ (get evolution-level asset-data) u1),
                current-power: (+ (get current-power asset-data) u50),
                experience: u0
            })
        )
        
        (ok true)
    )
)

;; Stake asset for passive income
(define-public (stake-asset (asset-id uint))
    (let (
        (asset-data (unwrap! (get-asset asset-id) ERR-NOT-FOUND))
    )
        (asserts! (is-eq (get owner asset-data) tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (not (get is-staked asset-data)) ERR-ASSET-LOCKED)
        (asserts! (not (get is-listed asset-data)) ERR-ASSET-LOCKED)
        
        (map-set assets
            { asset-id: asset-id }
            (merge asset-data { is-staked: true })
        )
        
        (map-set staking-info
            { asset-id: asset-id }
            {
                staker: tx-sender,
                stake-start-block: block-height,
                accumulated-rewards: u0
            }
        )
        
        (ok true)
    )
)

;; Unstake asset and claim rewards
(define-public (unstake-asset (asset-id uint))
    (let (
        (asset-data (unwrap! (get-asset asset-id) ERR-NOT-FOUND))
        (staking-data (unwrap! (get-staking-info asset-id) ERR-NOT-FOUND))
        (rewards (unwrap! (calculate-staking-rewards asset-id) ERR-NOT-FOUND))
    )
        (asserts! (is-eq (get owner asset-data) tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (get is-staked asset-data) ERR-INVALID-STAKE)
        
        (map-set assets
            { asset-id: asset-id }
            (merge asset-data { is-staked: false })
        )
        
        (map-delete staking-info { asset-id: asset-id })
        
        (mint-blaze tx-sender rewards)
    )
)

;; List asset on marketplace
(define-public (list-asset (asset-id uint) (price uint))
    (let (
        (asset-data (unwrap! (get-asset asset-id) ERR-NOT-FOUND))
    )
        (asserts! (is-eq (get owner asset-data) tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (> price u0) ERR-INVALID-PRICE)
        (asserts! (not (get is-staked asset-data)) ERR-ASSET-LOCKED)
        (asserts! (not (get is-listed asset-data)) ERR-ALREADY-EXISTS)
        
        (map-set assets
            { asset-id: asset-id }
            (merge asset-data { is-listed: true })
        )
        
        (map-set marketplace-listings
            { asset-id: asset-id }
            {
                seller: tx-sender,
                price: price,
                listed-at-block: block-height
            }
        )
        
        (ok true)
    )
)

;; Purchase asset from marketplace
(define-public (purchase-asset (asset-id uint))
    (let (
        (asset-data (unwrap! (get-asset asset-id) ERR-NOT-FOUND))
        (listing-data (unwrap! (get-marketplace-listing asset-id) ERR-NOT-FOUND))
        (price (get price listing-data))
        (seller (get seller listing-data))
        (marketplace-fee (/ (* price (var-get marketplace-fee-percentage)) u10000))
    )
        (asserts! (get is-listed asset-data) ERR-NOT-FOUND)
        (asserts! (not (is-eq tx-sender seller)) ERR-NOT-AUTHORIZED)
        
        ;; Transfer BLAZE from buyer to seller (minus fee)
        (try! (transfer-blaze tx-sender seller (- price marketplace-fee)))
        
        ;; Burn marketplace fee
        (try! (burn-blaze tx-sender marketplace-fee))
        
        ;; Transfer asset ownership
        (map-set assets
            { asset-id: asset-id }
            (merge asset-data {
                owner: tx-sender,
                is-listed: false
            })
        )
        
        (map-delete marketplace-listings { asset-id: asset-id })
        
        (ok true)
    )
)

;; Cancel marketplace listing
(define-public (cancel-listing (asset-id uint))
    (let (
        (asset-data (unwrap! (get-asset asset-id) ERR-NOT-FOUND))
        (listing-data (unwrap! (get-marketplace-listing asset-id) ERR-NOT-FOUND))
    )
        (asserts! (is-eq (get seller listing-data) tx-sender) ERR-NOT-AUTHORIZED)
        
        (map-set assets
            { asset-id: asset-id }
            (merge asset-data { is-listed: false })
        )
        
        (map-delete marketplace-listings { asset-id: asset-id })
        
        (ok true)
    )
)

;; Transfer BLAZE tokens
(define-public (transfer-blaze-tokens (recipient principal) (amount uint))
    (transfer-blaze tx-sender recipient amount)
)

;; Create governance proposal
(define-public (create-proposal (description (string-ascii 256)))
    (let (
        (new-proposal-id (+ (var-get proposal-nonce) u1))
        (voter-balance (get-blaze-balance tx-sender))
    )
        (asserts! (>= voter-balance u1000) ERR-NOT-AUTHORIZED)
        
        (map-set proposals
            { proposal-id: new-proposal-id }
            {
                proposer: tx-sender,
                description: description,
                votes-for: u0,
                votes-against: u0,
                executed: false,
                proposal-block: block-height
            }
        )
        
        (var-set proposal-nonce new-proposal-id)
        (ok new-proposal-id)
    )
)

;; Vote on proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
    (let (
        (proposal-data (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR-NOT-FOUND))
        (voter-balance (get-blaze-balance tx-sender))
    )
        (asserts! (> voter-balance u0) ERR-NOT-AUTHORIZED)
        (asserts! (not (get executed proposal-data)) ERR-NOT-AUTHORIZED)
        
        (map-set proposals
            { proposal-id: proposal-id }
            (merge proposal-data {
                votes-for: (if vote-for (+ (get votes-for proposal-data) voter-balance) (get votes-for proposal-data)),
                votes-against: (if vote-for (get votes-against proposal-data) (+ (get votes-against proposal-data) voter-balance))
            })
        )
        
        (ok true)
    )
)

;; Admin: Update evolution threshold
(define-public (set-evolution-threshold (new-threshold uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (var-set evolution-threshold new-threshold)
        (ok true)
    )
)

;; Admin: Update BLAZE per block reward
(define-public (set-blaze-per-block (new-rate uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (var-set blaze-per-block new-rate)
        (ok true)
    )
)
