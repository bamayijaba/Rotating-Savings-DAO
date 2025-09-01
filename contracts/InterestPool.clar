;; Dynamic Interest Pool for ROSCA members
;; Members earn interest on contributions during non-payout rounds

(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-INVALID-AMOUNT (err u201))
(define-constant ERR-POOL-INACTIVE (err u202))
(define-constant ERR-INSUFFICIENT-POOL (err u203))
(define-constant ERR-ALREADY-CLAIMED (err u204))
(define-constant ERR-NOT-MEMBER (err u205))
(define-constant ERR-INVALID-ROUND (err u206))
(define-constant ERR-ZERO-BALANCE (err u207))
(define-constant ERR-CALCULATION-ERROR (err u208))

;; Pool configuration
(define-data-var base-interest-rate uint u50) ;; 0.5% per round (50 basis points)
(define-data-var pool-active bool false)
(define-data-var total-pool-balance uint u0)
(define-data-var interest-multiplier uint u100) ;; Multiplier for dynamic rates
(define-data-var pool-owner principal tx-sender)

;; Track member interest earnings
(define-map member-interest-balance principal uint)
(define-map member-last-claim-round principal uint)
(define-map round-interest-pool uint uint)
(define-map member-round-contributions {member: principal, round: uint} uint)

;; Interest calculation tracking
(define-map cumulative-contributions principal uint)
(define-map member-interest-history {member: principal, round: uint} 
    {
        eligible-balance: uint,
        interest-earned: uint,
        claimed: bool,
        calculation-timestamp: uint
    }
)

;; Pool statistics
(define-map pool-round-stats uint 
    {
        total-contributions: uint,
        total-interest-paid: uint,
        active-members: uint,
        average-interest-rate: uint
    }
)

;; Read-only functions
(define-read-only (get-pool-info)
    {
        base-rate: (var-get base-interest-rate),
        pool-active: (var-get pool-active),
        total-balance: (var-get total-pool-balance),
        multiplier: (var-get interest-multiplier),
        current-block: stacks-block-height
    }
)

(define-read-only (get-member-interest-balance (member principal))
    (default-to u0 (map-get? member-interest-balance member))
)

(define-read-only (get-member-cumulative-contributions (member principal))
    (default-to u0 (map-get? cumulative-contributions member))
)

(define-read-only (get-round-pool-balance (round uint))
    (default-to u0 (map-get? round-interest-pool round))
)

(define-read-only (get-member-round-contribution (member principal) (round uint))
    (default-to u0 (map-get? member-round-contributions {member: member, round: round}))
)

(define-read-only (get-member-interest-history (member principal) (round uint))
    (map-get? member-interest-history {member: member, round: round})
)

(define-read-only (get-pool-round-stats (round uint))
    (map-get? pool-round-stats round)
)

;; Calculate dynamic interest rate based on pool health and member participation
(define-read-only (calculate-dynamic-interest-rate (member principal) (round uint))
    (let 
        (
            (base-rate (var-get base-interest-rate))
            (multiplier (var-get interest-multiplier))
            (member-contributions (get-member-cumulative-contributions member))
            (pool-balance (var-get total-pool-balance))
        )
        (if (and (> member-contributions u0) (> pool-balance u0))
            (let 
                (
                    (participation-bonus (/ (* member-contributions u10) pool-balance))
                    (pool-health-bonus (if (> pool-balance u10000000) u25 u0)) ;; Bonus if pool > 10 STX
                    (final-rate (+ base-rate participation-bonus pool-health-bonus))
                )
                (if (> final-rate u500) u500 final-rate) ;; Cap at 5% per round
            )
            base-rate
        )
    )
)

;; Calculate interest for a member for a specific round
(define-read-only (calculate-member-round-interest (member principal) (round uint))
    (let 
        (
            (member-balance (get-member-cumulative-contributions member))
            (interest-rate (calculate-dynamic-interest-rate member round))
            (round-contribution (get-member-round-contribution member round))
        )
        (if (> member-balance u0)
            (let 
                (
                    ;; Interest on cumulative balance minus current round payout
                    (eligible-balance (if (> member-balance round-contribution) 
                                        (- member-balance round-contribution) 
                                        u0))
                    (interest-amount (/ (* eligible-balance interest-rate) u10000))
                )
                {
                    eligible-balance: eligible-balance,
                    interest-rate: interest-rate,
                    interest-amount: interest-amount
                }
            )
            {
                eligible-balance: u0,
                interest-rate: u0,
                interest-amount: u0
            }
        )
    )
)

;; Initialize the interest pool
(define-public (initialize-pool (initial-rate uint) (multiplier uint))
    (begin
        (asserts! (is-eq tx-sender (var-get pool-owner)) ERR-NOT-AUTHORIZED)
        (asserts! (<= initial-rate u1000) ERR-INVALID-AMOUNT) ;; Max 10% per round
        (asserts! (>= multiplier u50) ERR-INVALID-AMOUNT) ;; Min 0.5x multiplier
        (var-set base-interest-rate initial-rate)
        (var-set interest-multiplier multiplier)
        (var-set pool-active true)
        (ok true)
    )
)

;; Add funds to the interest pool
(define-public (fund-pool (amount uint))
    (begin
        (asserts! (var-get pool-active) ERR-POOL-INACTIVE)
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (var-set total-pool-balance (+ (var-get total-pool-balance) amount))
        (ok amount)
    )
)

;; Record member contribution for interest calculations
(define-public (record-contribution (member principal) (round uint) (amount uint))
    (begin
        (asserts! (var-get pool-active) ERR-POOL-INACTIVE)
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        
        ;; Update member's round contribution
        (map-set member-round-contributions {member: member, round: round} amount)
        
        ;; Update cumulative contributions
        (let ((current-total (get-member-cumulative-contributions member)))
            (map-set cumulative-contributions member (+ current-total amount))
        )
        
        ;; Update round pool tracking
        (let ((current-round-pool (get-round-pool-balance round)))
            (map-set round-interest-pool round (+ current-round-pool amount))
        )
        
        (ok true)
    )
)

;; Process interest for a member for a specific round
(define-public (process-member-interest (member principal) (round uint))
    (let 
        (
            (interest-calc (calculate-member-round-interest member round))
            (interest-amount (get interest-amount interest-calc))
            (eligible-balance (get eligible-balance interest-calc))
            (interest-rate (get interest-rate interest-calc))
        )
        (asserts! (var-get pool-active) ERR-POOL-INACTIVE)
        (asserts! (> eligible-balance u0) ERR-ZERO-BALANCE)
        (asserts! (<= interest-amount (var-get total-pool-balance)) ERR-INSUFFICIENT-POOL)
        (asserts! 
            (is-none (map-get? member-interest-history {member: member, round: round}))
            ERR-ALREADY-CLAIMED
        )
        
        ;; Record interest history
        (map-set member-interest-history {member: member, round: round} {
            eligible-balance: eligible-balance,
            interest-earned: interest-amount,
            claimed: false,
            calculation-timestamp: stacks-block-height
        })
        
        ;; Update member interest balance
        (let ((current-interest (get-member-interest-balance member)))
            (map-set member-interest-balance member (+ current-interest interest-amount))
        )
        
        ;; Update total pool balance
        (var-set total-pool-balance (- (var-get total-pool-balance) interest-amount))
        
        (ok interest-amount)
    )
)

;; Claim accumulated interest
(define-public (claim-interest)
    (let 
        (
            (member-balance (get-member-interest-balance tx-sender))
        )
        (asserts! (var-get pool-active) ERR-POOL-INACTIVE)
        (asserts! (> member-balance u0) ERR-ZERO-BALANCE)
        
        ;; Transfer interest to member
        (try! (as-contract (stx-transfer? member-balance tx-sender tx-sender)))
        
        ;; Reset member interest balance
        (map-set member-interest-balance tx-sender u0)
        (map-set member-last-claim-round tx-sender stacks-block-height)
        
        (ok member-balance)
    )
)

;; Batch process interest for multiple members
(define-public (batch-process-interest (members (list 10 principal)) (round uint))
    (begin
        (asserts! (var-get pool-active) ERR-POOL-INACTIVE)
        (let ((results (map process-single-member-for-round 
                           (zip members (list round round round round round round round round round round)))))
            (ok (len (filter is-success results)))
        )
    )
)

;; Helper function for batch processing
(define-private (process-single-member-for-round (member-round-tuple {member: principal, round: uint}))
    (process-member-interest (get member member-round-tuple) (get round member-round-tuple))
)

(define-private (is-success (result (response uint uint)))
    (is-ok result)
)

;; Helper function to create member-round pairs
(define-private (zip (members (list 10 principal)) (rounds (list 10 uint)))
    (map create-member-round-pair members rounds)
)

(define-private (create-member-round-pair (member principal) (round uint))
    {member: member, round: round}
)

;; Update pool statistics for a round
(define-public (update-round-stats (round uint) (total-contributions uint) (active-members uint))
    (let 
        (
            (total-interest-paid (default-to u0 (map-get? round-interest-pool round)))
            (avg-rate (if (> total-contributions u0) 
                        (/ (* total-interest-paid u10000) total-contributions)
                        u0))
        )
        (map-set pool-round-stats round {
            total-contributions: total-contributions,
            total-interest-paid: total-interest-paid,
            active-members: active-members,
            average-interest-rate: avg-rate
        })
        (ok true)
    )
)

;; Emergency functions
(define-public (pause-pool)
    (begin
        (asserts! (is-eq tx-sender (var-get pool-owner)) ERR-NOT-AUTHORIZED)
        (var-set pool-active false)
        (ok true)
    )
)

(define-public (resume-pool)
    (begin
        (asserts! (is-eq tx-sender (var-get pool-owner)) ERR-NOT-AUTHORIZED)
        (var-set pool-active true)
        (ok true)
    )
)

(define-public (emergency-withdraw (amount uint))
    (begin
        (asserts! (is-eq tx-sender (var-get pool-owner)) ERR-NOT-AUTHORIZED)
        (asserts! (not (var-get pool-active)) ERR-POOL-INACTIVE)
        (try! (as-contract (stx-transfer? amount tx-sender (var-get pool-owner))))
        (var-set total-pool-balance (- (var-get total-pool-balance) amount))
        (ok amount)
    )
)

;; Update interest rate (owner only)
(define-public (update-interest-rate (new-rate uint))
    (begin
        (asserts! (is-eq tx-sender (var-get pool-owner)) ERR-NOT-AUTHORIZED)
        (asserts! (<= new-rate u1000) ERR-INVALID-AMOUNT) ;; Max 10%
        (var-set base-interest-rate new-rate)
        (ok new-rate)
    )
)
