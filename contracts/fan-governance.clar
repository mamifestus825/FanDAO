;; FanDAO Governance - Tokenized Fan Club DAO Governance Contract
;; Manages fan tokens, proposals, voting, and collective ownership

;; ===== CONSTANTS =====

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-member (err u101))
(define-constant err-already-member (err u102))
(define-constant err-proposal-not-found (err u103))
(define-constant err-proposal-ended (err u104))
(define-constant err-already-voted (err u105))
(define-constant err-insufficient-tokens (err u106))
(define-constant err-proposal-not-passed (err u107))
(define-constant err-proposal-already-executed (err u108))
(define-constant err-invalid-amount (err u109))
(define-constant err-insufficient-balance (err u110))
(define-constant err-invalid-recipient (err u111))
(define-constant err-transfer-failed (err u112))

;; Token and governance constants
(define-constant fan-token-name "Fan Token")
(define-constant fan-token-symbol "FTKN")
(define-constant fan-token-decimals u6)
(define-constant fan-token-total-supply u100000000000000) ;; 100M tokens with 6 decimals
(define-constant initial-member-tokens u1000000000) ;; 1000 FTKN for new members
(define-constant min-proposal-tokens u10000000) ;; 10 FTKN required to create proposals
(define-constant voting-duration u14400) ;; ~10 days in blocks
(define-constant quorum-threshold u25) ;; 25% participation required
(define-constant approval-threshold u60) ;; 60% approval required

;; ===== DATA VARIABLES =====

(define-data-var dao-initialized bool false)
(define-data-var total-members uint u0)
(define-data-var proposal-count uint u0)
(define-data-var total-tokens-issued uint u0)
(define-data-var treasury-balance uint u0)

;; ===== FUNGIBLE TOKEN DEFINITION =====

(define-fungible-token fan-token fan-token-total-supply)

;; ===== DATA MAPS =====

;; Fan club member registry
(define-map members 
    principal 
    {
        joined-at: uint,
        tier: (string-ascii 20),
        total-votes-cast: uint,
        is-active: bool,
        referrals: uint
    }
)

;; Governance proposals
(define-map proposals 
    uint 
    {
        proposer: principal,
        title: (string-ascii 100),
        description: (string-ascii 500),
        proposal-type: (string-ascii 50),
        amount-requested: uint,
        recipient: (optional principal),
        start-block: uint,
        end-block: uint,
        yes-votes: uint,
        no-votes: uint,
        executed: bool,
        created-at: uint
    }
)

;; Vote tracking
(define-map votes 
    { proposal-id: uint, voter: principal } 
    { 
        vote: bool, 
        vote-weight: uint, 
        voted-at: uint 
    }
)

;; Member tiers and benefits
(define-map tier-benefits 
    (string-ascii 20) 
    {
        min-tokens: uint,
        vote-multiplier: uint,
        proposal-power: bool,
        exclusive-access: bool
    }
)

;; Artist/creator information
(define-map artist-info 
    principal 
    {
        name: (string-ascii 50),
        verified: bool,
        treasury-share: uint,
        added-at: uint
    }
)

;; Token distribution tracking
(define-map token-allocations 
    (string-ascii 30) 
    {
        allocated: uint,
        distributed: uint,
        max-allocation: uint
    }
)

;; ===== PUBLIC FUNCTIONS =====

;; Initialize the DAO with founder and artist
(define-public (initialize-dao (artist-principal principal) (artist-name (string-ascii 50)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (not (var-get dao-initialized)) (err u113))
        
        ;; Set up tier system
        (map-set tier-benefits "Bronze" {
            min-tokens: u100000000,     ;; 100 FTKN
            vote-multiplier: u1,
            proposal-power: false,
            exclusive-access: false
        })
        
        (map-set tier-benefits "Silver" {
            min-tokens: u1000000000,    ;; 1000 FTKN
            vote-multiplier: u2,
            proposal-power: true,
            exclusive-access: true
        })
        
        (map-set tier-benefits "Gold" {
            min-tokens: u5000000000,    ;; 5000 FTKN
            vote-multiplier: u3,
            proposal-power: true,
            exclusive-access: true
        })
        
        (map-set tier-benefits "Diamond" {
            min-tokens: u10000000000,   ;; 10000 FTKN
            vote-multiplier: u5,
            proposal-power: true,
            exclusive-access: true
        })
        
        ;; Set up token allocations
        (map-set token-allocations "initial-members" {
            allocated: u0,
            distributed: u0,
            max-allocation: u40000000000000  ;; 40% of total supply
        })
        
        (map-set token-allocations "rewards" {
            allocated: u0,
            distributed: u0,
            max-allocation: u30000000000000  ;; 30% of total supply
        })
        
        (map-set token-allocations "artist" {
            allocated: u0,
            distributed: u0,
            max-allocation: u20000000000000  ;; 20% of total supply
        })
        
        (map-set token-allocations "treasury" {
            allocated: u0,
            distributed: u0,
            max-allocation: u10000000000000  ;; 10% of total supply
        })
        
        ;; Register artist
        (map-set artist-info artist-principal {
            name: artist-name,
            verified: true,
            treasury-share: u20,
            added-at: stacks-block-height
        })
        
        ;; Mint initial artist tokens
        (try! (ft-mint? fan-token u5000000000 artist-principal)) ;; 5000 FTKN
        (var-set total-tokens-issued u5000000000)
        
        ;; Register founder as first member
        (map-set members contract-owner {
            joined-at: stacks-block-height,
            tier: "Diamond",
            total-votes-cast: u0,
            is-active: true,
            referrals: u0
        })
        
        ;; Mint founder tokens
        (try! (ft-mint? fan-token u10000000000 contract-owner)) ;; 10000 FTKN
        (var-set total-tokens-issued (+ (var-get total-tokens-issued) u10000000000))
        (var-set total-members u1)
        (var-set dao-initialized true)
        
        (ok true)
    )
)

;; Join the fan club and receive initial tokens
(define-public (join-fan-club (referrer (optional principal)))
    (let 
        (
            (current-member (map-get? members tx-sender))
            (allocation (map-get? token-allocations "initial-members"))
        )
        (asserts! (is-none current-member) err-already-member)
        (asserts! (var-get dao-initialized) (err u114))
        
        (let 
            (
                (allocation-data (unwrap-panic allocation))
                (new-distributed (+ (get distributed allocation-data) initial-member-tokens))
            )
            (asserts! (<= new-distributed (get max-allocation allocation-data)) (err u115))
            
            ;; Register new member
            (map-set members tx-sender {
                joined-at: stacks-block-height,
                tier: "Bronze",
                total-votes-cast: u0,
                is-active: true,
                referrals: u0
            })
            
            ;; Mint initial tokens
            (try! (ft-mint? fan-token initial-member-tokens tx-sender))
            
            ;; Update allocation tracking
            (map-set token-allocations "initial-members" 
                (merge allocation-data { distributed: new-distributed }))
            
            ;; Update counters
            (var-set total-members (+ (var-get total-members) u1))
            (var-set total-tokens-issued (+ (var-get total-tokens-issued) initial-member-tokens))
            
            ;; Handle referrer bonus
            (match referrer
                referrer-principal
                (let 
                    (
                        (referrer-member (map-get? members referrer-principal))
                    )
                    (match referrer-member
                        referrer-data
                        (begin
                            (try! (ft-mint? fan-token u25000000 referrer-principal)) ;; 25 FTKN referral bonus
                            (map-set members referrer-principal 
                                (merge referrer-data { 
                                    referrals: (+ (get referrals referrer-data) u1) 
                                })
                            )
                            (var-set total-tokens-issued (+ (var-get total-tokens-issued) u25000000))
                        )
                        true
                    )
                )
                true
            )
            
            (ok true)
        )
    )
)

;; Create a governance proposal
(define-public (create-proposal 
    (title (string-ascii 100)) 
    (description (string-ascii 500))
    (proposal-type (string-ascii 50))
    (amount uint)
    (recipient (optional principal))
    )
    (let 
        (
            (proposal-id (+ (var-get proposal-count) u1))
            (member-info (map-get? members tx-sender))
            (user-balance (ft-get-balance fan-token tx-sender))
        )
        (asserts! (is-some member-info) err-not-member)
        (asserts! (get is-active (unwrap-panic member-info)) err-not-member)
        (asserts! (>= user-balance min-proposal-tokens) err-insufficient-tokens)
        
        ;; Create proposal
        (map-set proposals proposal-id {
            proposer: tx-sender,
            title: title,
            description: description,
            proposal-type: proposal-type,
            amount-requested: amount,
            recipient: recipient,
            start-block: stacks-block-height,
            end-block: (+ stacks-block-height voting-duration),
            yes-votes: u0,
            no-votes: u0,
            executed: false,
            created-at: stacks-block-height
        })
        
        (var-set proposal-count proposal-id)
        (ok proposal-id)
    )
)

;; Vote on a proposal
(define-public (vote-on-proposal (proposal-id uint) (support bool))
    (let 
        (
            (proposal (map-get? proposals proposal-id))
            (member-info (map-get? members tx-sender))
            (existing-vote (map-get? votes { proposal-id: proposal-id, voter: tx-sender }))
            (user-balance (ft-get-balance fan-token tx-sender))
        )
        (asserts! (is-some proposal) err-proposal-not-found)
        (asserts! (is-some member-info) err-not-member)
        (asserts! (get is-active (unwrap-panic member-info)) err-not-member)
        (asserts! (is-none existing-vote) err-already-voted)
        
        (let 
            (
                (proposal-data (unwrap-panic proposal))
                (member-data (unwrap-panic member-info))
                (member-tier (get tier member-data))
                (tier-info (unwrap-panic (map-get? tier-benefits member-tier)))
                (vote-weight (* user-balance (get vote-multiplier tier-info)))
            )
            (asserts! (<= stacks-block-height (get end-block proposal-data)) err-proposal-ended)
            
            ;; Record the vote
            (map-set votes 
                { proposal-id: proposal-id, voter: tx-sender } 
                { 
                    vote: support, 
                    vote-weight: vote-weight, 
                    voted-at: stacks-block-height 
                }
            )
            
            ;; Update proposal vote counts
            (if support
                (map-set proposals proposal-id 
                    (merge proposal-data { yes-votes: (+ (get yes-votes proposal-data) vote-weight) })
                )
                (map-set proposals proposal-id 
                    (merge proposal-data { no-votes: (+ (get no-votes proposal-data) vote-weight) })
                )
            )
            
            ;; Update member vote history
            (map-set members tx-sender 
                (merge member-data { 
                    total-votes-cast: (+ (get total-votes-cast member-data) u1) 
                })
            )
            
            (ok true)
        )
    )
)

;; Execute approved proposal
(define-public (execute-proposal (proposal-id uint))
    (let 
        (
            (proposal (map-get? proposals proposal-id))
        )
        (asserts! (is-some proposal) err-proposal-not-found)
        
        (let 
            (
                (proposal-data (unwrap-panic proposal))
                (total-votes (+ (get yes-votes proposal-data) (get no-votes proposal-data)))
                (total-token-supply (var-get total-tokens-issued))
            )
            (asserts! (> stacks-block-height (get end-block proposal-data)) (err u116))
            (asserts! (not (get executed proposal-data)) err-proposal-already-executed)
            
            ;; Check quorum (25% of total tokens must participate)
            (asserts! (>= (* total-votes u100) (* total-token-supply quorum-threshold)) (err u117))
            
            ;; Check approval (60% of votes must be yes)
            (asserts! (>= (* (get yes-votes proposal-data) u100) (* total-votes approval-threshold)) err-proposal-not-passed)
            
            ;; Mark as executed
            (map-set proposals proposal-id (merge proposal-data { executed: true }))
            
            ;; Execute proposal if it involves treasury funds (simplified)
            (if (> (get amount-requested proposal-data) u0)
                (begin
                    (asserts! (>= (var-get treasury-balance) (get amount-requested proposal-data)) err-insufficient-balance)
                    (var-set treasury-balance (- (var-get treasury-balance) (get amount-requested proposal-data)))
                )
                true
            )
            
            (ok true)
        )
    )
)

;; Mint reward tokens (restricted function)
(define-public (mint-reward-tokens (recipient principal) (amount uint))
    (let 
        (
            (allocation (map-get? token-allocations "rewards"))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only) ;; For now, only owner can mint rewards
        
        (let 
            (
                (allocation-data (unwrap-panic allocation))
                (new-distributed (+ (get distributed allocation-data) amount))
            )
            (asserts! (<= new-distributed (get max-allocation allocation-data)) (err u115))
            
            (try! (ft-mint? fan-token amount recipient))
            
            (map-set token-allocations "rewards" 
                (merge allocation-data { distributed: new-distributed }))
            
            (var-set total-tokens-issued (+ (var-get total-tokens-issued) amount))
            (ok true)
        )
    )
)

;; Transfer tokens between members
(define-public (transfer-tokens (amount uint) (recipient principal))
    (begin
        (asserts! (> amount u0) err-invalid-amount)
        (try! (ft-transfer? fan-token amount tx-sender recipient))
        (ok true)
    )
)

;; Fund treasury
(define-public (fund-treasury (amount uint))
    (begin
        (asserts! (> amount u0) err-invalid-amount)
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (var-set treasury-balance (+ (var-get treasury-balance) amount))
        (ok true)
    )
)

;; Update member tier based on token balance
(define-public (update-member-tier)
    (let 
        (
            (member-info (map-get? members tx-sender))
            (user-balance (ft-get-balance fan-token tx-sender))
        )
        (asserts! (is-some member-info) err-not-member)
        
        (let 
            (
                (member-data (unwrap-panic member-info))
                (new-tier 
                    (if (>= user-balance u10000000000) "Diamond"
                        (if (>= user-balance u5000000000) "Gold"
                            (if (>= user-balance u1000000000) "Silver" "Bronze")
                        )
                    )
                )
            )
            (map-set members tx-sender (merge member-data { tier: new-tier }))
            (ok new-tier)
        )
    )
)

;; ===== READ-ONLY FUNCTIONS =====

;; Get token info
(define-read-only (get-token-info)
    {
        name: fan-token-name,
        symbol: fan-token-symbol,
        decimals: fan-token-decimals,
        total-supply: fan-token-total-supply
    }
)

;; Get user token balance
(define-read-only (get-balance (user principal))
    (ft-get-balance fan-token user)
)

;; Get member information
(define-read-only (get-member-info (member principal))
    (map-get? members member)
)

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id)
)

;; Get vote information
(define-read-only (get-vote (proposal-id uint) (voter principal))
    (map-get? votes { proposal-id: proposal-id, voter: voter })
)

;; Get tier benefits
(define-read-only (get-tier-benefits (tier (string-ascii 20)))
    (map-get? tier-benefits tier)
)

;; Get DAO statistics
(define-read-only (get-dao-stats)
    {
        total-members: (var-get total-members),
        total-proposals: (var-get proposal-count),
        total-tokens-issued: (var-get total-tokens-issued),
        treasury-balance: (var-get treasury-balance),
        initialized: (var-get dao-initialized)
    }
)

;; Check if proposal passed
(define-read-only (proposal-passed? (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal-data
        (let 
            (
                (total-votes (+ (get yes-votes proposal-data) (get no-votes proposal-data)))
                (total-token-supply (var-get total-tokens-issued))
            )
            (and 
                (> stacks-block-height (get end-block proposal-data))
                (>= (* total-votes u100) (* total-token-supply quorum-threshold))
                (>= (* (get yes-votes proposal-data) u100) (* total-votes approval-threshold))
            )
        )
        false
    )
)

;; Get user's voting power
(define-read-only (get-voting-power (user principal))
    (let 
        (
            (member-info (map-get? members user))
            (user-balance (ft-get-balance fan-token user))
        )
        (match member-info
            member-data
            (let 
                (
                    (tier-info (unwrap-panic (map-get? tier-benefits (get tier member-data))))
                )
                (* user-balance (get vote-multiplier tier-info))
            )
            u0
        )
    )
)

;; Get allocation information
(define-read-only (get-allocation-info (allocation-type (string-ascii 30)))
    (map-get? token-allocations allocation-type)
)

