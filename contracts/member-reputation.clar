;; Member Reputation & Trust Scoring System
;; Tracks member reliability and enables trust-based ROSCA features

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u300))
(define-constant ERR-INVALID-SCORE (err u301))
(define-constant ERR-MEMBER-NOT-FOUND (err u302))
(define-constant ERR-ALREADY-VOUCHED (err u303))
(define-constant ERR-CANNOT-VOUCH-SELF (err u304))
(define-constant ERR-INVALID-PERIOD (err u305))

;; Reputation scoring constants
(define-constant BASE-SCORE u500) ;; Starting score (50.0)
(define-constant MAX-SCORE u1000) ;; Maximum score (100.0)
(define-constant MIN-SCORE u100) ;; Minimum score (10.0)
(define-constant TIMELY-BONUS u25) ;; +2.5 for timely contributions
(define-constant LATE-PENALTY u15) ;; -1.5 for late contributions
(define-constant MISSED-PENALTY u50) ;; -5.0 for missed contributions
(define-constant VOUCHING-BONUS u10) ;; +1.0 for each vouch received

;; Member reputation data
(define-map member-reputation principal 
    {
        trust-score: uint, ;; Score out of 1000 (representing 100.0)
        total-rounds: uint,
        timely-contributions: uint,
        late-contributions: uint,
        missed-contributions: uint,
        vouches-received: uint,
        vouches-given: uint,
        last-activity: uint,
        reputation-tier: (string-ascii 10) ;; "bronze", "silver", "gold", "platinum"
    }
)

;; Vouching system - members endorse each other
(define-map member-vouches {voucher: principal, vouched: principal} 
    {
        timestamp: uint,
        active: bool
    }
)

;; Reputation history for tracking changes
(define-map reputation-history {member: principal, period: uint}
    {
        score-change: int,
        reason: (string-ascii 20),
        timestamp: uint,
        previous-score: uint,
        new-score: uint
    }
)

;; Trust-based benefits configuration
(define-map tier-benefits (string-ascii 10)
    {
        queue-priority: uint, ;; Higher number = earlier in queue
        contribution-discount: uint, ;; Percentage discount (0-20)
        vouch-weight: uint, ;; Weight of vouches from this tier
        max-vouches: uint ;; Maximum vouches this tier can give
    }
)

;; Read-only functions
(define-read-only (get-member-reputation (member principal))
    (map-get? member-reputation member)
)

(define-read-only (get-trust-score (member principal))
    (get trust-score (default-to 
        {trust-score: BASE-SCORE, total-rounds: u0, timely-contributions: u0, late-contributions: u0, 
         missed-contributions: u0, vouches-received: u0, vouches-given: u0, last-activity: u0, reputation-tier: "bronze"}
        (map-get? member-reputation member)))
)

(define-read-only (get-reputation-tier (member principal))
    (let ((score (get-trust-score member)))
        (if (>= score u900) "platinum"
            (if (>= score u750) "gold"
                (if (>= score u600) "silver" "bronze")))
    )
)

(define-read-only (get-tier-benefits (tier (string-ascii 10)))
    (map-get? tier-benefits tier)
)

(define-read-only (get-vouch-status (voucher principal) (vouched principal))
    (map-get? member-vouches {voucher: voucher, vouched: vouched})
)

(define-read-only (get-reputation-history (member principal) (period uint))
    (map-get? reputation-history {member: member, period: period})
)

;; Initialize member reputation when they join ROSCA
(define-public (initialize-member-reputation (member principal))
    (begin
        (asserts! (is-none (map-get? member-reputation member)) ERR-MEMBER-NOT-FOUND)
        (map-set member-reputation member {
            trust-score: BASE-SCORE,
            total-rounds: u0,
            timely-contributions: u0,
            late-contributions: u0,
            missed-contributions: u0,
            vouches-received: u0,
            vouches-given: u0,
            last-activity: stacks-block-height,
            reputation-tier: "bronze"
        })
        (ok true)
    )
)

;; Record contribution behavior and update reputation
(define-public (record-contribution-behavior (member principal) (behavior (string-ascii 10)))
    (let 
        (
            (current-rep (default-to 
                {trust-score: BASE-SCORE, total-rounds: u0, timely-contributions: u0, late-contributions: u0,
                 missed-contributions: u0, vouches-received: u0, vouches-given: u0, last-activity: u0, reputation-tier: "bronze"}
                (map-get? member-reputation member)))
            (score-change (if (is-eq behavior "timely") (to-int TIMELY-BONUS)
                            (if (is-eq behavior "late") (- (to-int LATE-PENALTY))
                                (if (is-eq behavior "missed") (- (to-int MISSED-PENALTY)) 0))))
            (new-score (+ (get trust-score current-rep) (to-uint (if (< score-change 0) 
                                                                    (if (< (to-int (get trust-score current-rep)) (- score-change)) 
                                                                        (- (to-int MIN-SCORE) (to-int (get trust-score current-rep)))
                                                                        score-change)
                                                                    score-change))))
            (capped-score (if (> new-score MAX-SCORE) MAX-SCORE (if (< new-score MIN-SCORE) MIN-SCORE new-score)))
            (new-tier (if (>= capped-score u900) "platinum"
                        (if (>= capped-score u750) "gold"
                            (if (>= capped-score u600) "silver" "bronze"))))
        )
        
        ;; Update reputation record
        (map-set member-reputation member {
            trust-score: capped-score,
            total-rounds: (+ (get total-rounds current-rep) u1),
            timely-contributions: (+ (get timely-contributions current-rep) (if (is-eq behavior "timely") u1 u0)),
            late-contributions: (+ (get late-contributions current-rep) (if (is-eq behavior "late") u1 u0)),
            missed-contributions: (+ (get missed-contributions current-rep) (if (is-eq behavior "missed") u1 u0)),
            vouches-received: (get vouches-received current-rep),
            vouches-given: (get vouches-given current-rep),
            last-activity: stacks-block-height,
            reputation-tier: new-tier
        })
        
        ;; Record reputation history
        (map-set reputation-history {member: member, period: stacks-block-height} {
            score-change: score-change,
            reason: behavior,
            timestamp: stacks-block-height,
            previous-score: (get trust-score current-rep),
            new-score: capped-score
        })
        
        (ok capped-score)
    )
)

;; Vouch for another member
(define-public (vouch-for-member (vouched-member principal))
    (let 
        (
            (voucher-rep (unwrap! (map-get? member-reputation tx-sender) ERR-MEMBER-NOT-FOUND))
            (vouched-rep (unwrap! (map-get? member-reputation vouched-member) ERR-MEMBER-NOT-FOUND))
            (voucher-tier (get reputation-tier voucher-rep))
            (voucher-benefits (default-to 
                {queue-priority: u1, contribution-discount: u0, vouch-weight: u1, max-vouches: u3}
                (map-get? tier-benefits voucher-tier)))
            (vouch-weight (get vouch-weight voucher-benefits))
        )
        (asserts! (not (is-eq tx-sender vouched-member)) ERR-CANNOT-VOUCH-SELF)
        (asserts! (is-none (map-get? member-vouches {voucher: tx-sender, vouched: vouched-member})) ERR-ALREADY-VOUCHED)
        
        ;; Record the vouch
        (map-set member-vouches {voucher: tx-sender, vouched: vouched-member} {
            timestamp: stacks-block-height,
            active: true
        })
        
        ;; Update voucher's given count
        (map-set member-reputation tx-sender 
            (merge voucher-rep {vouches-given: (+ (get vouches-given voucher-rep) u1)})
        )
        
        ;; Update vouched member's received count and score
        (let ((vouching-bonus (* VOUCHING-BONUS vouch-weight))
              (new-vouched-score (+ (get trust-score vouched-rep) vouching-bonus))
              (capped-vouched-score (if (> new-vouched-score MAX-SCORE) MAX-SCORE new-vouched-score)))
            
            (map-set member-reputation vouched-member 
                (merge vouched-rep {
                    trust-score: capped-vouched-score,
                    vouches-received: (+ (get vouches-received vouched-rep) u1),
                    reputation-tier: (if (>= capped-vouched-score u900) "platinum"
                                       (if (>= capped-vouched-score u750) "gold"
                                           (if (>= capped-vouched-score u600) "silver" "bronze")))
                })
            )
            
            ;; Record reputation history for vouched member
            (map-set reputation-history {member: vouched-member, period: stacks-block-height} {
                score-change: (to-int vouching-bonus),
                reason: "vouched",
                timestamp: stacks-block-height,
                previous-score: (get trust-score vouched-rep),
                new-score: capped-vouched-score
            })
        )
        
        (ok true)
    )
)

;; Calculate priority score for queue positioning
(define-read-only (calculate-queue-priority (member principal))
    (let 
        (
            (rep-data (default-to 
                {trust-score: BASE-SCORE, total-rounds: u0, timely-contributions: u0, late-contributions: u0,
                 missed-contributions: u0, vouches-received: u0, vouches-given: u0, last-activity: u0, reputation-tier: "bronze"}
                (map-get? member-reputation member)))
            (tier (get reputation-tier rep-data))
            (tier-data (default-to 
                {queue-priority: u1, contribution-discount: u0, vouch-weight: u1, max-vouches: u3}
                (map-get? tier-benefits tier)))
            (tier-bonus (get queue-priority tier-data))
        )
        (* (get trust-score rep-data) tier-bonus)
    )
)

;; Get contribution discount for high-reputation members
(define-read-only (get-member-contribution-discount (member principal))
    (let 
        (
            (tier (get-reputation-tier member))
            (benefits (default-to 
                {queue-priority: u1, contribution-discount: u0, vouch-weight: u1, max-vouches: u3}
                (map-get? tier-benefits tier)))
        )
        (get contribution-discount benefits)
    )
)

;; Initialize tier benefits system
(define-public (setup-tier-benefits)
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        
        ;; Bronze tier (default)
        (map-set tier-benefits "bronze" {
            queue-priority: u1,
            contribution-discount: u0,
            vouch-weight: u1,
            max-vouches: u3
        })
        
        ;; Silver tier
        (map-set tier-benefits "silver" {
            queue-priority: u2,
            contribution-discount: u5, ;; 5% discount
            vouch-weight: u2,
            max-vouches: u5
        })
        
        ;; Gold tier
        (map-set tier-benefits "gold" {
            queue-priority: u3,
            contribution-discount: u10, ;; 10% discount
            vouch-weight: u3,
            max-vouches: u7
        })
        
        ;; Platinum tier
        (map-set tier-benefits "platinum" {
            queue-priority: u5,
            contribution-discount: u15, ;; 15% discount
            vouch-weight: u5,
            max-vouches: u10
        })
        
        (ok true)
    )
)

;; Admin function to manually adjust reputation (for exceptional cases)
(define-public (admin-adjust-reputation (member principal) (score-adjustment int) (reason (string-ascii 20)))
    (let 
        (
            (current-rep (unwrap! (map-get? member-reputation member) ERR-MEMBER-NOT-FOUND))
            (new-score (+ (get trust-score current-rep) (to-uint (if (< score-adjustment 0)
                                                                    (if (< (to-int (get trust-score current-rep)) (- score-adjustment))
                                                                        (- (to-int MIN-SCORE) (to-int (get trust-score current-rep)))
                                                                        score-adjustment)
                                                                    score-adjustment))))
            (capped-score (if (> new-score MAX-SCORE) MAX-SCORE (if (< new-score MIN-SCORE) MIN-SCORE new-score)))
            (new-tier (if (>= capped-score u900) "platinum"
                        (if (>= capped-score u750) "gold"
                            (if (>= capped-score u600) "silver" "bronze"))))
        )
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        
        (map-set member-reputation member 
            (merge current-rep {
                trust-score: capped-score,
                reputation-tier: new-tier
            })
        )
        
        (map-set reputation-history {member: member, period: stacks-block-height} {
            score-change: score-adjustment,
            reason: reason,
            timestamp: stacks-block-height,
            previous-score: (get trust-score current-rep),
            new-score: capped-score
        })
        
        (ok capped-score)
    )
)
