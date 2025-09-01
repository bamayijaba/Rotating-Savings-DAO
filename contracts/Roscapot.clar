(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-AUTHORIZED (err u101))
(define-constant ERR-INVALID-AMOUNT (err u102))
(define-constant ERR-ROUND-ACTIVE (err u103))
(define-constant ERR-ROUND-NOT-ACTIVE (err u104))
(define-constant ERR-ALREADY-MEMBER (err u105))
(define-constant ERR-NOT-MEMBER (err u106))
(define-constant ERR-ALREADY-CONTRIBUTED (err u107))
(define-constant ERR-INSUFFICIENT-FUNDS (err u108))
(define-constant ERR-ROUND-NOT-READY (err u109))
(define-constant ERR-INVALID-ROUND (err u110))
(define-constant ERR-PAYOUT-FAILED (err u111))
(define-constant ERR-MAX-MEMBERS (err u112))

(define-data-var round-duration uint u144)
(define-data-var contribution-amount uint u1000000)
(define-data-var max-members uint u10)
(define-data-var current-round uint u0)
(define-data-var round-start-height uint u0)
(define-data-var contract-active bool false)
(define-data-var total-members uint u0)

(define-map members principal 
    {
        member-id: uint,
        joined-round: uint,
        total-contributions: uint,
        received-payout: bool,
        active: bool
    }
)

(define-map round-contributions 
    {round: uint, member: principal} 
    {
        amount: uint,
        block-height: uint,
        contributed: bool
    }
)

(define-map round-info uint 
    {
        total-pot: uint,
        recipient: (optional principal),
        completed: bool,
        start-height: uint,
        end-height: uint
    }
)

(define-map member-queue uint principal)

(define-read-only (get-contract-info)
    {
        round-duration: (var-get round-duration),
        contribution-amount: (var-get contribution-amount),
        max-members: (var-get max-members),
        current-round: (var-get current-round),
        round-start-height: (var-get round-start-height),
        contract-active: (var-get contract-active),
        total-members: (var-get total-members),
        current-block: stacks-block-height
    }
)

(define-read-only (get-member-info (member principal))
    (map-get? members member)
)

(define-read-only (get-round-info (round uint))
    (map-get? round-info round)
)

(define-read-only (get-member-contribution (round uint) (member principal))
    (map-get? round-contributions {round: round, member: member})
)

(define-read-only (is-round-active)
    (and 
        (var-get contract-active)
        (>= stacks-block-height (var-get round-start-height))
        (< stacks-block-height (+ (var-get round-start-height) (var-get round-duration)))
    )
)

(define-read-only (get-current-round-recipient)
    (let ((current-round-val (var-get current-round)))
        (if (> current-round-val u0)
            (map-get? member-queue (- current-round-val u1))
            none
        )
    )
)

(define-public (initialize-contract (duration uint) (amount uint) (members-limit uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
        (asserts! (not (var-get contract-active)) ERR-ROUND-ACTIVE)
        (var-set round-duration duration)
        (var-set contribution-amount amount)
        (var-set max-members members-limit)
        (var-set contract-active true)
        (ok true)
    )
)

(define-public (join-rosca)
    (let 
        (
            (member-count (var-get total-members))
            (max-limit (var-get max-members))
        )
        (asserts! (var-get contract-active) ERR-ROUND-NOT-ACTIVE)
        (asserts! (< member-count max-limit) ERR-MAX-MEMBERS)
        (asserts! (is-none (map-get? members tx-sender)) ERR-ALREADY-MEMBER)
        
        (map-set members tx-sender {
            member-id: member-count,
            joined-round: (var-get current-round),
            total-contributions: u0,
            received-payout: false,
            active: true
        })
        
        (map-set member-queue member-count tx-sender)
        (var-set total-members (+ member-count u1))
        
        (if (is-eq member-count u0)
            (begin
                (var-set round-start-height stacks-block-height)
                (var-set current-round u1)
                (map-set round-info u1 {
                    total-pot: u0,
                    recipient: (some tx-sender),
                    completed: false,
                    start-height: stacks-block-height,
                    end-height: (+ stacks-block-height (var-get round-duration))
                })
            )
            true
        )
        
        (ok true)
    )
)

(define-public (contribute)
    (let 
        (
            (current-round-val (var-get current-round))
            (amount (var-get contribution-amount))
            (member-data (unwrap! (map-get? members tx-sender) ERR-NOT-MEMBER))
        )
        (asserts! (var-get contract-active) ERR-ROUND-NOT-ACTIVE)
        (asserts! (is-round-active) ERR-ROUND-NOT-ACTIVE)
        (asserts! (get active member-data) ERR-NOT-MEMBER)
        (asserts! 
            (is-none (map-get? round-contributions {round: current-round-val, member: tx-sender}))
            ERR-ALREADY-CONTRIBUTED
        )
        
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        
        (map-set round-contributions {round: current-round-val, member: tx-sender} {
            amount: amount,
            block-height: stacks-block-height,
            contributed: true
        })
        
        (map-set members tx-sender 
            (merge member-data {total-contributions: (+ (get total-contributions member-data) amount)})
        )
        
        (let ((round-data (unwrap! (map-get? round-info current-round-val) ERR-INVALID-ROUND)))
            (map-set round-info current-round-val 
                (merge round-data {total-pot: (+ (get total-pot round-data) amount)})
            )
        )
        
        (ok true)
    )
)

(define-public (complete-round)
    (let 
        (
            (current-round-val (var-get current-round))
            (round-data (unwrap! (map-get? round-info current-round-val) ERR-INVALID-ROUND))
            (recipient (unwrap! (get recipient round-data) ERR-INVALID-ROUND))
            (total-pot (get total-pot round-data))
        )
        (asserts! (var-get contract-active) ERR-ROUND-NOT-ACTIVE)
        (asserts! (not (is-round-active)) ERR-ROUND-ACTIVE)
        (asserts! (not (get completed round-data)) ERR-ROUND-NOT-READY)
        
        (try! (as-contract (stx-transfer? total-pot tx-sender recipient)))
        
        (map-set round-info current-round-val 
            (merge round-data {completed: true})
        )
        
        (let ((recipient-data (unwrap! (map-get? members recipient) ERR-NOT-MEMBER)))
            (map-set members recipient 
                (merge recipient-data {received-payout: true})
            )
        )
        
        (if (< current-round-val (var-get total-members))
            (begin
                (var-set current-round (+ current-round-val u1))
                (var-set round-start-height stacks-block-height)
                (let ((next-recipient (map-get? member-queue current-round-val)))
                    (map-set round-info (+ current-round-val u1) {
                        total-pot: u0,
                        recipient: next-recipient,
                        completed: false,
                        start-height: stacks-block-height,
                        end-height: (+ stacks-block-height (var-get round-duration))
                    })
                )
            )
            (var-set contract-active false)
        )
        
        (ok true)
    )
)

(define-public (emergency-stop)
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
        (var-set contract-active false)
        (ok true)
    )
)

(define-public (withdraw-emergency (amount uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
        (asserts! (not (var-get contract-active)) ERR-ROUND-ACTIVE)
        (try! (as-contract (stx-transfer? amount tx-sender CONTRACT-OWNER)))
        (ok true)
    )
)

(define-read-only (get-contract-balance)
    (stx-get-balance (as-contract tx-sender))
)

(define-read-only (get-round-end-height)
    (+ (var-get round-start-height) (var-get round-duration))
)

(define-read-only (blocks-until-round-end)
    (let ((end-height (get-round-end-height)))
        (if (>= stacks-block-height end-height)
            u0
            (- end-height stacks-block-height)
        )
    )
)

(define-read-only (get-all-members)
    (let ((member-count (var-get total-members)))
        (map get-member-by-id (list u0 u1 u2 u3 u4 u5 u6 u7 u8 u9))
    )
)

(define-read-only (get-member-by-id (id uint))
    (map-get? member-queue id)
)
