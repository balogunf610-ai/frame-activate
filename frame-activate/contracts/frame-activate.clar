;; FrameActivate - Dynamic NFT Gaming Ecosystem
;; A blockchain gaming platform for evolving NFT assets through narrative mining

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-token-not-found (err u102))
(define-constant err-already-activated (err u103))
(define-constant err-insufficient-contributions (err u104))
(define-constant err-invalid-activation-level (err u105))
(define-constant err-not-found (err u106))

;; Data Variables
(define-data-var last-token-id uint u0)
(define-data-var contribution-threshold uint u100)

;; NFT Definition
(define-non-fungible-token frame-nft uint)

;; Data Maps
(define-map token-metadata
    uint
    {
        uri: (string-ascii 256),
        activation-level: uint,
        total-contributions: uint,
        creator: principal,
        locked-layers: uint
    }
)

(define-map user-contributions
    { user: principal, token-id: uint }
    {
        contribution-points: uint,
        last-contribution: uint
    }
)

(define-map governance-tokens
    principal
    uint
)

(define-map narrative-milestones
    { token-id: uint, milestone: uint }
    {
        unlocked: bool,
        unlock-block: uint,
        contributor-count: uint
    }
)

(define-map community-quests
    uint
    {
        quest-name: (string-ascii 64),
        reward-points: uint,
        active: bool,
        completion-count: uint
    }
)

;; Private Functions
(define-private (mint-governance-tokens (recipient principal) (amount uint))
    (let ((current-balance (default-to u0 (map-get? governance-tokens recipient))))
        (map-set governance-tokens recipient (+ current-balance amount))
        true
    )
)

;; Public Functions

;; Mint new Frame NFT
(define-public (mint-frame (uri (string-ascii 256)) (locked-layers uint))
    (let ((token-id (+ (var-get last-token-id) u1)))
        (try! (nft-mint? frame-nft token-id tx-sender))
        (map-set token-metadata token-id {
            uri: uri,
            activation-level: u0,
            total-contributions: u0,
            creator: tx-sender,
            locked-layers: locked-layers
        })
        (var-set last-token-id token-id)
        (ok token-id)
    )
)

;; Transfer Frame NFT
(define-public (transfer-frame (token-id uint) (sender principal) (recipient principal))
    (begin
        (asserts! (is-eq tx-sender sender) err-not-token-owner)
        (nft-transfer? frame-nft token-id sender recipient)
    )
)

;; Contribute to narrative (Proof-of-Contribution)
(define-public (contribute-to-narrative (token-id uint) (contribution-points uint))
    (let (
        (token-data (unwrap! (map-get? token-metadata token-id) err-token-not-found))
        (user-contrib (default-to 
            { contribution-points: u0, last-contribution: u0 }
            (map-get? user-contributions { user: tx-sender, token-id: token-id })
        ))
    )
        ;; Update user contributions
        (map-set user-contributions 
            { user: tx-sender, token-id: token-id }
            {
                contribution-points: (+ (get contribution-points user-contrib) contribution-points),
                last-contribution: block-height
            }
        )
        
        ;; Update token total contributions
        (map-set token-metadata token-id
            (merge token-data { 
                total-contributions: (+ (get total-contributions token-data) contribution-points)
            })
        )
        
        ;; Mint governance tokens as reward
        (mint-governance-tokens tx-sender contribution-points)
        
        (ok true)
    )
)

;; Activate next layer of Frame NFT
(define-public (activate-layer (token-id uint))
    (let (
        (token-data (unwrap! (map-get? token-metadata token-id) err-token-not-found))
        (current-level (get activation-level token-data))
        (total-contrib (get total-contributions token-data))
        (threshold (var-get contribution-threshold))
    )
        ;; Check if enough contributions have been made
        (asserts! (>= total-contrib (* threshold (+ current-level u1))) err-insufficient-contributions)
        
        ;; Check if there are layers left to unlock
        (asserts! (< current-level (get locked-layers token-data)) err-invalid-activation-level)
        
        ;; Activate next layer
        (map-set token-metadata token-id
            (merge token-data { activation-level: (+ current-level u1) })
        )
        
        ;; Record milestone
        (map-set narrative-milestones
            { token-id: token-id, milestone: (+ current-level u1) }
            {
                unlocked: true,
                unlock-block: block-height,
                contributor-count: u0
            }
        )
        
        (ok (+ current-level u1))
    )
)

;; Create community quest
(define-public (create-quest (quest-id uint) (quest-name (string-ascii 64)) (reward-points uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set community-quests quest-id {
            quest-name: quest-name,
            reward-points: reward-points,
            active: true,
            completion-count: u0
        })
        (ok true)
    )
)

;; Complete community quest
(define-public (complete-quest (quest-id uint) (token-id uint))
    (let (
        (quest-data (unwrap! (map-get? community-quests quest-id) err-not-found))
    )
        (asserts! (get active quest-data) err-not-found)
        
        ;; Add contribution points from quest
        (try! (contribute-to-narrative token-id (get reward-points quest-data)))
        
        ;; Update quest completion count
        (map-set community-quests quest-id
            (merge quest-data { 
                completion-count: (+ (get completion-count quest-data) u1)
            })
        )
        
        (ok true)
    )
)

;; Update contribution threshold (governance)
(define-public (set-contribution-threshold (new-threshold uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set contribution-threshold new-threshold)
        (ok true)
    )
)

;; Read-only functions

(define-read-only (get-token-metadata (token-id uint))
    (map-get? token-metadata token-id)
)

(define-read-only (get-user-contributions (user principal) (token-id uint))
    (map-get? user-contributions { user: user, token-id: token-id })
)

(define-read-only (get-governance-balance (user principal))
    (default-to u0 (map-get? governance-tokens user))
)

(define-read-only (get-milestone-data (token-id uint) (milestone uint))
    (map-get? narrative-milestones { token-id: token-id, milestone: milestone })
)

(define-read-only (get-quest-data (quest-id uint))
    (map-get? community-quests quest-id)
)

(define-read-only (get-last-token-id)
    (ok (var-get last-token-id))
)

(define-read-only (get-token-owner (token-id uint))
    (ok (nft-get-owner? frame-nft token-id))
)

(define-read-only (get-contribution-threshold)
    (ok (var-get contribution-threshold))
)