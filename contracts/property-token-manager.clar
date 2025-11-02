;; Property Token Manager Smart Contract
;; Manages fractional property ownership, rental income distribution, and voting

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-insufficient-shares (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-property-inactive (err u105))
(define-constant err-already-voted (err u106))
(define-constant err-proposal-closed (err u107))

;; Property Status
(define-constant status-active u1)
(define-constant status-inactive u2)
(define-constant status-sold u3)

;; Data Variables
(define-data-var property-nonce uint u0)
(define-data-var proposal-nonce uint u0)

;; Data Maps

;; Properties
(define-map properties
    { property-id: uint }
    {
        property-address: (string-ascii 200),
        total-shares: uint,
        share-price: uint,
        total-rental-income: uint,
        status: uint,
        created-at: uint,
        owner: principal
    }
)

;; Share Ownership
(define-map share-balances
    { property-id: uint, owner: principal }
    { shares: uint }
)

;; Rental Income Pool
(define-map rental-pools
    { property-id: uint }
    { available: uint, distributed: uint }
)

;; Income Claims
(define-map income-claims
    { property-id: uint, owner: principal }
    { claimed: uint }
)

;; Governance Proposals
(define-map proposals
    { proposal-id: uint }
    {
        property-id: uint,
        proposer: principal,
        description: (string-ascii 200),
        votes-for: uint,
        votes-against: uint,
        end-block: uint,
        executed: bool
    }
)

;; Proposal Votes
(define-map proposal-votes
    { proposal-id: uint, voter: principal }
    { voted: bool, vote-for: bool }
)

;; Read-only functions

(define-read-only (get-property (property-id uint))
    (map-get? properties { property-id: property-id })
)

(define-read-only (get-share-balance (property-id uint) (owner principal))
    (default-to u0
        (get shares (map-get? share-balances { property-id: property-id, owner: owner }))
    )
)

(define-read-only (get-rental-pool (property-id uint))
    (default-to { available: u0, distributed: u0 }
        (map-get? rental-pools { property-id: property-id })
    )
)

(define-read-only (get-claimable-income (property-id uint) (owner principal))
    (let
        (
            (shares (get-share-balance property-id owner))
            (property (unwrap! (get-property property-id) u0))
            (pool (get-rental-pool property-id))
            (total-shares (get total-shares property))
            (available (get available pool))
            (claimed (default-to u0 (get claimed (map-get? income-claims { property-id: property-id, owner: owner }))))
        )
        (if (is-eq total-shares u0)
            u0
            (- (/ (* available shares) total-shares) claimed)
        )
    )
)

(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals { proposal-id: proposal-id })
)

(define-read-only (has-voted (proposal-id uint) (voter principal))
    (default-to false
        (get voted (map-get? proposal-votes { proposal-id: proposal-id, voter: voter }))
    )
)

;; Public functions

;; Tokenize property
(define-public (tokenize-property
    (property-address (string-ascii 200))
    (total-shares uint)
    (share-price uint)
)
    (let
        (
            (property-id (+ (var-get property-nonce) u1))
            (current-height stacks-block-height)
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> total-shares u0) err-invalid-amount)
        (asserts! (> share-price u0) err-invalid-amount)
        (map-set properties
            { property-id: property-id }
            {
                property-address: property-address,
                total-shares: total-shares,
                share-price: share-price,
                total-rental-income: u0,
                status: status-active,
                created-at: current-height,
                owner: tx-sender
            }
        )
        (map-set share-balances
            { property-id: property-id, owner: tx-sender }
            { shares: total-shares }
        )
        (var-set property-nonce property-id)
        (ok property-id)
    )
)

;; Transfer shares
(define-public (transfer-shares (property-id uint) (recipient principal) (amount uint))
    (let
        (
            (sender-balance (get-share-balance property-id tx-sender))
            (recipient-balance (get-share-balance property-id recipient))
        )
        (asserts! (>= sender-balance amount) err-insufficient-shares)
        (asserts! (> amount u0) err-invalid-amount)
        (map-set share-balances
            { property-id: property-id, owner: tx-sender }
            { shares: (- sender-balance amount) }
        )
        (map-set share-balances
            { property-id: property-id, owner: recipient }
            { shares: (+ recipient-balance amount) }
        )
        (ok true)
    )
)

;; Distribute rental income
(define-public (distribute-rental-income (property-id uint) (amount uint))
    (let
        (
            (property (unwrap! (get-property property-id) err-not-found))
            (pool (get-rental-pool property-id))
        )
        (asserts! (is-eq tx-sender (get owner property)) err-unauthorized)
        (asserts! (> amount u0) err-invalid-amount)
        (map-set rental-pools
            { property-id: property-id }
            {
                available: (+ (get available pool) amount),
                distributed: (get distributed pool)
            }
        )
        (map-set properties
            { property-id: property-id }
            (merge property { total-rental-income: (+ (get total-rental-income property) amount) })
        )
        (ok true)
    )
)

;; Claim rental income
(define-public (claim-rental-income (property-id uint))
    (let
        (
            (claimable (get-claimable-income property-id tx-sender))
            (pool (get-rental-pool property-id))
            (current-claimed (default-to u0 (get claimed (map-get? income-claims { property-id: property-id, owner: tx-sender }))))
        )
        (asserts! (> claimable u0) err-invalid-amount)
        (map-set income-claims
            { property-id: property-id, owner: tx-sender }
            { claimed: (+ current-claimed claimable) }
        )
        (map-set rental-pools
            { property-id: property-id }
            {
                available: (- (get available pool) claimable),
                distributed: (+ (get distributed pool) claimable)
            }
        )
        (ok claimable)
    )
)

;; Create governance proposal
(define-public (create-proposal
    (property-id uint)
    (description (string-ascii 200))
    (voting-period uint)
)
    (let
        (
            (proposal-id (+ (var-get proposal-nonce) u1))
            (current-height stacks-block-height)
            (shares (get-share-balance property-id tx-sender))
        )
        (asserts! (> shares u0) err-unauthorized)
        (unwrap! (get-property property-id) err-not-found)
        (map-set proposals
            { proposal-id: proposal-id }
            {
                property-id: property-id,
                proposer: tx-sender,
                description: description,
                votes-for: u0,
                votes-against: u0,
                end-block: (+ current-height voting-period),
                executed: false
            }
        )
        (var-set proposal-nonce proposal-id)
        (ok proposal-id)
    )
)

;; Vote on proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
    (let
        (
            (proposal (unwrap! (get-proposal proposal-id) err-not-found))
            (property-id (get property-id proposal))
            (shares (get-share-balance property-id tx-sender))
            (current-height stacks-block-height)
        )
        (asserts! (> shares u0) err-unauthorized)
        (asserts! (not (has-voted proposal-id tx-sender)) err-already-voted)
        (asserts! (<= current-height (get end-block proposal)) err-proposal-closed)
        (map-set proposal-votes
            { proposal-id: proposal-id, voter: tx-sender }
            { voted: true, vote-for: vote-for }
        )
        (map-set proposals
            { proposal-id: proposal-id }
            (merge proposal {
                votes-for: (if vote-for (+ (get votes-for proposal) shares) (get votes-for proposal)),
                votes-against: (if vote-for (get votes-against proposal) (+ (get votes-against proposal) shares))
            })
        )
        (ok true)
    )
)

;; Execute proposal
(define-public (execute-proposal (proposal-id uint))
    (let
        (
            (proposal (unwrap! (get-proposal proposal-id) err-not-found))
            (current-height stacks-block-height)
        )
        (asserts! (> current-height (get end-block proposal)) err-proposal-closed)
        (asserts! (not (get executed proposal)) err-already-voted)
        (asserts! (> (get votes-for proposal) (get votes-against proposal)) err-unauthorized)
        (map-set proposals
            { proposal-id: proposal-id }
            (merge proposal { executed: true })
        )
        (ok true)
    )
)

