;; FanDAO Rewards - Fan Engagement and Rewards System
;; Manages activity tracking, content rewards, event participation, and loyalty tiers

;; ===== CONSTANTS =====

(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u200))
(define-constant err-not-member (err u201))
(define-constant err-activity-not-found (err u202))
(define-constant err-already-claimed (err u203))
(define-constant err-invalid-content (err u204))
(define-constant err-event-not-found (err u205))
(define-constant err-already-participated (err u206))
(define-constant err-invalid-reward (err u207))
(define-constant err-insufficient-rewards (err u208))
(define-constant err-content-already-submitted (err u209))
(define-constant err-invalid-activity-type (err u210))

;; Reward amounts (in micro-tokens, 6 decimal places)
(define-constant social-engagement-reward u5000000)     ;; 5 FTKN per social action
(define-constant content-creation-base-reward u50000000) ;; 50 FTKN base for content
(define-constant event-participation-reward u30000000)   ;; 30 FTKN for event attendance
(define-constant referral-reward u25000000)             ;; 25 FTKN for referrals
(define-constant loyalty-monthly-bonus u100000000)      ;; 100 FTKN monthly loyalty bonus
(define-constant daily-check-in-reward u2000000)        ;; 2 FTKN daily check-in

;; Activity multipliers
(define-constant bronze-multiplier u100)   ;; 1.0x
(define-constant silver-multiplier u150)   ;; 1.5x
(define-constant gold-multiplier u200)     ;; 2.0x
(define-constant diamond-multiplier u300)  ;; 3.0x

;; Time constants (in blocks)
(define-constant daily-blocks u144)        ;; ~1 day
(define-constant weekly-blocks u1008)      ;; ~1 week
(define-constant monthly-blocks u4320)     ;; ~30 days

;; ===== DATA VARIABLES =====

(define-data-var total-activities uint u0)
(define-data-var total-content-submissions uint u0)
(define-data-var total-events uint u0)
(define-data-var total-rewards-distributed uint u0)
(define-data-var rewards-pool uint u0)

;; ===== DATA MAPS =====

;; Fan activity tracking
(define-map fan-activities 
    uint 
    {
        fan: principal,
        activity-type: (string-ascii 30),
        description: (string-ascii 200),
        reward-amount: uint,
        timestamp: uint,
        claimed: bool,
        verified: bool
    }
)

;; Fan engagement statistics
(define-map fan-engagement 
    principal 
    {
        total-activities: uint,
        total-rewards-earned: uint,
        total-rewards-claimed: uint,
        last-activity: uint,
        daily-streak: uint,
        last-check-in: uint,
        loyalty-score: uint
    }
)

;; Content submissions and rewards
(define-map content-submissions 
    uint 
    {
        creator: principal,
        content-type: (string-ascii 50),
        title: (string-ascii 100),
        description: (string-ascii 300),
        content-url: (string-ascii 200),
        reward-amount: uint,
        likes: uint,
        shares: uint,
        submitted-at: uint,
        approved: bool,
        featured: bool
    }
)

;; Event participation tracking
(define-map events 
    uint 
    {
        name: (string-ascii 100),
        description: (string-ascii 300),
        event-type: (string-ascii 50),
        start-time: uint,
        end-time: uint,
        reward-per-participant: uint,
        max-participants: uint,
        current-participants: uint,
        created-by: principal,
        active: bool
    }
)

;; Event participation records
(define-map event-participations 
    { event-id: uint, participant: principal } 
    {
        joined-at: uint,
        attendance-verified: bool,
        reward-claimed: bool
    }
)

;; Activity type definitions and rewards
(define-map activity-types 
    (string-ascii 30) 
    {
        base-reward: uint,
        description: (string-ascii 100),
        requires-verification: bool,
        daily-limit: uint
    }
)

;; Daily activity limits tracking
(define-map daily-activity-count 
    { fan: principal, activity-type: (string-ascii 30), day: uint } 
    uint
)

;; Content interaction tracking
(define-map content-interactions 
    { content-id: uint, fan: principal } 
    {
        liked: bool,
        shared: bool,
        commented: bool,
        interaction-time: uint
    }
)

;; Loyalty tier progression
(define-map loyalty-milestones 
    principal 
    {
        bronze-achieved: uint,
        silver-achieved: uint,
        gold-achieved: uint,
        diamond-achieved: uint,
        last-tier-update: uint
    }
)

;; ===== PUBLIC FUNCTIONS =====

;; Initialize rewards system
(define-public (initialize-rewards)
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
        
        ;; Set up activity types
        (map-set activity-types "social-like" {
            base-reward: u3000000,
            description: "Like artist's social media post",
            requires-verification: false,
            daily-limit: u10
        })
        
        (map-set activity-types "social-share" {
            base-reward: u5000000,
            description: "Share artist's content on social media",
            requires-verification: true,
            daily-limit: u5
        })
        
        (map-set activity-types "social-comment" {
            base-reward: u4000000,
            description: "Comment on artist's posts",
            requires-verification: false,
            daily-limit: u8
        })
        
        (map-set activity-types "playlist-add" {
            base-reward: u8000000,
            description: "Add artist's song to playlist",
            requires-verification: true,
            daily-limit: u3
        })
        
        (map-set activity-types "stream-song" {
            base-reward: u2000000,
            description: "Stream artist's song",
            requires-verification: false,
            daily-limit: u20
        })
        
        (map-set activity-types "daily-check-in" {
            base-reward: daily-check-in-reward,
            description: "Daily fan club check-in",
            requires-verification: false,
            daily-limit: u1
        })
        
        (ok true)
    )
)

;; Track fan engagement activity
(define-public (track-activity (activity-type (string-ascii 30)) (description (string-ascii 200)))
    (let 
        (
            (activity-id (+ (var-get total-activities) u1))
            (activity-info (map-get? activity-types activity-type))
            (fan-stats (default-to 
                {
                    total-activities: u0,
                    total-rewards-earned: u0,
                    total-rewards-claimed: u0,
                    last-activity: u0,
                    daily-streak: u0,
                    last-check-in: u0,
                    loyalty-score: u0
                }
                (map-get? fan-engagement tx-sender)
            ))
            (current-day (/ stacks-block-height daily-blocks))
        )
        (asserts! (is-some activity-info) err-invalid-activity-type)
        
        (let 
            (
                (activity-data (unwrap-panic activity-info))
                (daily-count (default-to u0 
                    (map-get? daily-activity-count { 
                        fan: tx-sender, 
                        activity-type: activity-type, 
                        day: current-day 
                    })
                ))
                (base-reward (get base-reward activity-data))
            )
            ;; Check daily limit
            (asserts! (< daily-count (get daily-limit activity-data)) (err u211))
            
            ;; Calculate reward with tier multiplier (would need to call governance contract)
            (let 
                (
                    (final-reward base-reward) ;; Simplified - no tier multiplier for now
                )
                ;; Record activity
                (map-set fan-activities activity-id {
                    fan: tx-sender,
                    activity-type: activity-type,
                    description: description,
                    reward-amount: final-reward,
                    timestamp: stacks-block-height,
                    claimed: false,
                    verified: (not (get requires-verification activity-data))
                })
                
                ;; Update daily count
                (map-set daily-activity-count 
                    { fan: tx-sender, activity-type: activity-type, day: current-day }
                    (+ daily-count u1)
                )
                
                ;; Update fan engagement stats
                (map-set fan-engagement tx-sender 
                    (merge fan-stats {
                        total-activities: (+ (get total-activities fan-stats) u1),
                        total-rewards-earned: (+ (get total-rewards-earned fan-stats) final-reward),
                        last-activity: stacks-block-height,
                        loyalty-score: (+ (get loyalty-score fan-stats) u1)
                    })
                )
                
                ;; Update streak for daily check-in
                (if (is-eq activity-type "daily-check-in")
                    (let 
                        (
                            (last-checkin-day (/ (get last-check-in fan-stats) daily-blocks))
                            (yesterday (- current-day u1))
                        )
                        (map-set fan-engagement tx-sender 
                            (merge (unwrap-panic (map-get? fan-engagement tx-sender)) {
                                daily-streak: (if (is-eq last-checkin-day yesterday) 
                                    (+ (get daily-streak fan-stats) u1) u1),
                                last-check-in: stacks-block-height
                            })
                        )
                    )
                    true
                )
                
                (var-set total-activities activity-id)
                (ok activity-id)
            )
        )
    )
)

;; Submit content for rewards
(define-public (submit-content 
    (content-type (string-ascii 50))
    (title (string-ascii 100))
    (description (string-ascii 300))
    (content-url (string-ascii 200))
    )
    (let 
        (
            (content-id (+ (var-get total-content-submissions) u1))
            (base-reward (if (is-eq content-type "fan-art") u75000000
                (if (is-eq content-type "video") u100000000
                    (if (is-eq content-type "review") u50000000
                        content-creation-base-reward
                    )
                )
            ))
        )
        ;; Record content submission
        (map-set content-submissions content-id {
            creator: tx-sender,
            content-type: content-type,
            title: title,
            description: description,
            content-url: content-url,
            reward-amount: base-reward,
            likes: u0,
            shares: u0,
            submitted-at: stacks-block-height,
            approved: false,
            featured: false
        })
        
        (var-set total-content-submissions content-id)
        (ok content-id)
    )
)

;; Create fan event
(define-public (create-event 
    (name (string-ascii 100))
    (description (string-ascii 300))
    (event-type (string-ascii 50))
    (duration-blocks uint)
    (reward-per-participant uint)
    (max-participants uint)
    )
    (let 
        (
            (event-id (+ (var-get total-events) u1))
        )
        (map-set events event-id {
            name: name,
            description: description,
            event-type: event-type,
            start-time: stacks-block-height,
            end-time: (+ stacks-block-height duration-blocks),
            reward-per-participant: reward-per-participant,
            max-participants: max-participants,
            current-participants: u0,
            created-by: tx-sender,
            active: true
        })
        
        (var-set total-events event-id)
        (ok event-id)
    )
)

;; Participate in fan event
(define-public (participate-in-event (event-id uint))
    (let 
        (
            (event-info (map-get? events event-id))
            (existing-participation (map-get? event-participations 
                { event-id: event-id, participant: tx-sender }))
        )
        (asserts! (is-some event-info) err-event-not-found)
        (asserts! (is-none existing-participation) err-already-participated)
        
        (let 
            (
                (event-data (unwrap-panic event-info))
            )
            (asserts! (get active event-data) (err u212))
            (asserts! (<= stacks-block-height (get end-time event-data)) (err u213))
            (asserts! (< (get current-participants event-data) (get max-participants event-data)) (err u214))
            
            ;; Record participation
            (map-set event-participations 
                { event-id: event-id, participant: tx-sender }
                {
                    joined-at: stacks-block-height,
                    attendance-verified: false,
                    reward-claimed: false
                }
            )
            
            ;; Update event participant count
            (map-set events event-id 
                (merge event-data { 
                    current-participants: (+ (get current-participants event-data) u1) 
                })
            )
            
            (ok true)
        )
    )
)

;; Claim activity rewards
(define-public (claim-activity-reward (activity-id uint))
    (let 
        (
            (activity (map-get? fan-activities activity-id))
        )
        (asserts! (is-some activity) err-activity-not-found)
        
        (let 
            (
                (activity-data (unwrap-panic activity))
            )
            (asserts! (is-eq (get fan activity-data) tx-sender) err-unauthorized)
            (asserts! (get verified activity-data) (err u215))
            (asserts! (not (get claimed activity-data)) err-already-claimed)
            
            ;; Mark as claimed
            (map-set fan-activities activity-id 
                (merge activity-data { claimed: true }))
            
            ;; Update fan stats
            (let 
                (
                    (fan-stats (unwrap-panic (map-get? fan-engagement tx-sender)))
                    (reward-amount (get reward-amount activity-data))
                )
                (map-set fan-engagement tx-sender 
                    (merge fan-stats {
                        total-rewards-claimed: (+ (get total-rewards-claimed fan-stats) reward-amount)
                    })
                )
                
                (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) reward-amount))
                (ok reward-amount)
            )
        )
    )
)

;; Interact with content (like, share, comment)
(define-public (interact-with-content (content-id uint) (interaction-type (string-ascii 20)))
    (let 
        (
            (content (map-get? content-submissions content-id))
            (existing-interaction (map-get? content-interactions 
                { content-id: content-id, fan: tx-sender }))
        )
        (asserts! (is-some content) err-invalid-content)
        
        (let 
            (
                (content-data (unwrap-panic content))
                (interaction-data (default-to 
                    {
                        liked: false,
                        shared: false,
                        commented: false,
                        interaction-time: u0
                    }
                    existing-interaction
                ))
            )
            ;; Update content stats and interaction record
            (if (is-eq interaction-type "like")
                (if (not (get liked interaction-data))
                    (begin
                        (map-set content-submissions content-id 
                            (merge content-data { likes: (+ (get likes content-data) u1) }))
                        (map-set content-interactions 
                            { content-id: content-id, fan: tx-sender }
                            (merge interaction-data { 
                                liked: true, 
                                interaction-time: stacks-block-height 
                            })
                        )
                        (ok true)
                    )
                    (ok false)
                )
                (if (is-eq interaction-type "share")
                    (if (not (get shared interaction-data))
                        (begin
                            (map-set content-submissions content-id 
                                (merge content-data { shares: (+ (get shares content-data) u1) }))
                            (map-set content-interactions 
                                { content-id: content-id, fan: tx-sender }
                                (merge interaction-data { 
                                    shared: true, 
                                    interaction-time: stacks-block-height 
                                })
                            )
                            (ok true)
                        )
                        (ok false)
                    )
                    (ok false)
                )
            )
        )
    )
)

;; Verify activity (admin function)
(define-public (verify-activity (activity-id uint) (approved bool))
    (let 
        (
            (activity (map-get? fan-activities activity-id))
        )
        (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
        (asserts! (is-some activity) err-activity-not-found)
        
        (let 
            (
                (activity-data (unwrap-panic activity))
            )
            (map-set fan-activities activity-id 
                (merge activity-data { verified: approved }))
            (ok true)
        )
    )
)

;; Approve content submission (admin function)
(define-public (approve-content (content-id uint) (approved bool) (featured bool))
    (let 
        (
            (content (map-get? content-submissions content-id))
        )
        (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
        (asserts! (is-some content) err-invalid-content)
        
        (let 
            (
                (content-data (unwrap-panic content))
                (bonus-reward (if featured u50000000 u0)) ;; 50 FTKN bonus for featured content
            )
            (map-set content-submissions content-id 
                (merge content-data { 
                    approved: approved,
                    featured: featured,
                    reward-amount: (+ (get reward-amount content-data) bonus-reward)
                }))
            (ok true)
        )
    )
)

;; ===== READ-ONLY FUNCTIONS =====

;; Get fan engagement statistics
(define-read-only (get-fan-engagement (fan principal))
    (map-get? fan-engagement fan)
)

;; Get activity details
(define-read-only (get-activity (activity-id uint))
    (map-get? fan-activities activity-id)
)

;; Get content submission details
(define-read-only (get-content (content-id uint))
    (map-get? content-submissions content-id)
)

;; Get event information
(define-read-only (get-event (event-id uint))
    (map-get? events event-id)
)

;; Get event participation status
(define-read-only (get-event-participation (event-id uint) (participant principal))
    (map-get? event-participations { event-id: event-id, participant: participant })
)

;; Get activity type information
(define-read-only (get-activity-type (activity-type (string-ascii 30)))
    (map-get? activity-types activity-type)
)

;; Get content interaction status
(define-read-only (get-content-interaction (content-id uint) (fan principal))
    (map-get? content-interactions { content-id: content-id, fan: fan })
)

;; Get daily activity count
(define-read-only (get-daily-activity-count (fan principal) (activity-type (string-ascii 30)) (day uint))
    (default-to u0 (map-get? daily-activity-count { fan: fan, activity-type: activity-type, day: day }))
)

;; Get rewards system statistics
(define-read-only (get-rewards-stats)
    {
        total-activities: (var-get total-activities),
        total-content-submissions: (var-get total-content-submissions),
        total-events: (var-get total-events),
        total-rewards-distributed: (var-get total-rewards-distributed),
        rewards-pool: (var-get rewards-pool)
    }
)

;; Get fan's unclaimed rewards total
(define-read-only (get-unclaimed-rewards (fan principal))
    (let 
        (
            (engagement (map-get? fan-engagement fan))
        )
        (match engagement
            stats
            (- (get total-rewards-earned stats) (get total-rewards-claimed stats))
            u0
        )
    )
)

;; Check if fan can perform activity today
(define-read-only (can-perform-activity (fan principal) (activity-type (string-ascii 30)))
    (let 
        (
            (activity-info (map-get? activity-types activity-type))
            (current-day (/ stacks-block-height daily-blocks))
        )
        (match activity-info
            activity-data
            (let 
                (
                    (daily-count (get-daily-activity-count fan activity-type current-day))
                )
                (< daily-count (get daily-limit activity-data))
            )
            false
        )
    )
)

