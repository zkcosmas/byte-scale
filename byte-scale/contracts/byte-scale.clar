;; ByteScale Governance Smart Contract
;; A simplified quantum-weighted decentralized governance platform

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-insufficient-stake (err u103))
(define-constant err-already-voted (err u104))
(define-constant err-proposal-ended (err u105))
(define-constant err-invalid-tier (err u106))

;; Data Variables
(define-data-var proposal-counter uint u0)
(define-data-var decay-rate uint u5) ;; 5% decay per period
(define-data-var min-stake-amount uint u1000)

;; Governance Tiers
(define-constant TIER-PULSE u1)
(define-constant TIER-WAVE u2)
(define-constant TIER-TIDE u3)

;; Data Maps

;; Member stake with decay tracking
(define-map member-stakes
    principal
    {
        stake-amount: uint,
        last-activity: uint,
        reputation-score: uint,
        contribution-points: uint
    }
)

;; Proposals
(define-map proposals
    uint
    {
        proposer: principal,
        title: (string-ascii 256),
        tier: uint,
        start-block: uint,
        end-block: uint,
        yes-votes: uint,
        no-votes: uint,
        total-stake-voted: uint,
        executed: bool
    }
)

;; Vote tracking
(define-map votes
    {proposal-id: uint, voter: principal}
    {
        vote-weight: uint,
        vote-yes: bool,
        block-height: uint
    }
)

;; Future stake predictions
(define-map future-stakes
    {proposal-id: uint, member: principal}
    {
        stake-amount: uint,
        predicted-outcome: bool
    }
)

;; Read-only functions

(define-read-only (get-member-stake (member principal))
    (ok (default-to 
        {stake-amount: u0, last-activity: u0, reputation-score: u0, contribution-points: u0}
        (map-get? member-stakes member)))
)

(define-read-only (get-proposal (proposal-id uint))
    (ok (map-get? proposals proposal-id))
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
    (ok (map-get? votes {proposal-id: proposal-id, voter: voter}))
)

(define-read-only (calculate-voting-power (member principal))
    (let
        (
            (stake-data (unwrap! (map-get? member-stakes member) (ok u0)))
            (base-stake (get stake-amount stake-data))
            (reputation (get reputation-score stake-data))
            (contribution (get contribution-points stake-data))
            (blocks-since-activity (- block-height (get last-activity stake-data)))
            (decay-amount (/ (* blocks-since-activity (var-get decay-rate)) u100))
            (total-power (+ base-stake (/ reputation u10) (/ contribution u5)))
            (final-power (if (> decay-amount total-power) u0 (- total-power decay-amount)))
        )
        (ok final-power)
    )
)

;; Public functions

;; Initialize or update member stake
(define-public (stake-tokens (amount uint))
    (let
        (
            (existing-stake (default-to 
                {stake-amount: u0, last-activity: u0, reputation-score: u0, contribution-points: u0}
                (map-get? member-stakes tx-sender)))
        )
        (asserts! (>= amount (var-get min-stake-amount)) err-insufficient-stake)
        (map-set member-stakes tx-sender
            {
                stake-amount: (+ (get stake-amount existing-stake) amount),
                last-activity: block-height,
                reputation-score: (get reputation-score existing-stake),
                contribution-points: (get contribution-points existing-stake)
            }
        )
        (ok true)
    )
)

;; Create a new proposal
(define-public (create-proposal (title (string-ascii 256)) (tier uint) (duration uint))
    (let
        (
            (proposal-id (+ (var-get proposal-counter) u1))
            (member-data (unwrap! (map-get? member-stakes tx-sender) err-unauthorized))
        )
        (asserts! (>= (get stake-amount member-data) (var-get min-stake-amount)) err-insufficient-stake)
        (asserts! (and (>= tier TIER-PULSE) (<= tier TIER-TIDE)) err-invalid-tier)
        
        (map-set proposals proposal-id
            {
                proposer: tx-sender,
                title: title,
                tier: tier,
                start-block: block-height,
                end-block: (+ block-height duration),
                yes-votes: u0,
                no-votes: u0,
                total-stake-voted: u0,
                executed: false
            }
        )
        (var-set proposal-counter proposal-id)
        
        ;; Update proposer's last activity
        (map-set member-stakes tx-sender
            (merge member-data {last-activity: block-height})
        )
        
        (ok proposal-id)
    )
)

;; Cast a vote on a proposal
(define-public (vote (proposal-id uint) (vote-yes bool))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
            (voter-power (unwrap! (calculate-voting-power tx-sender) err-unauthorized))
            (member-data (unwrap! (map-get? member-stakes tx-sender) err-unauthorized))
        )
        (asserts! (is-none (map-get? votes {proposal-id: proposal-id, voter: tx-sender})) err-already-voted)
        (asserts! (< block-height (get end-block proposal)) err-proposal-ended)
        (asserts! (> voter-power u0) err-insufficient-stake)
        
        ;; Record vote
        (map-set votes {proposal-id: proposal-id, voter: tx-sender}
            {
                vote-weight: voter-power,
                vote-yes: vote-yes,
                block-height: block-height
            }
        )
        
        ;; Update proposal vote counts
        (map-set proposals proposal-id
            (merge proposal {
                yes-votes: (if vote-yes (+ (get yes-votes proposal) voter-power) (get yes-votes proposal)),
                no-votes: (if vote-yes (get no-votes proposal) (+ (get no-votes proposal) voter-power)),
                total-stake-voted: (+ (get total-stake-voted proposal) voter-power)
            })
        )
        
        ;; Update voter's last activity and reputation
        (map-set member-stakes tx-sender
            (merge member-data {
                last-activity: block-height,
                reputation-score: (+ (get reputation-score member-data) u10)
            })
        )
        
        (ok true)
    )
)

;; Contribute to earn contribution points
(define-public (record-contribution (points uint))
    (let
        (
            (member-data (unwrap! (map-get? member-stakes tx-sender) err-unauthorized))
        )
        (map-set member-stakes tx-sender
            (merge member-data {
                contribution-points: (+ (get contribution-points member-data) points),
                last-activity: block-height
            })
        )
        (ok true)
    )
)

;; Place a future stake on proposal outcome
(define-public (place-future-stake (proposal-id uint) (amount uint) (predicted-outcome bool))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
            (member-data (unwrap! (map-get? member-stakes tx-sender) err-unauthorized))
        )
        (asserts! (>= (get stake-amount member-data) amount) err-insufficient-stake)
        (asserts! (< block-height (get end-block proposal)) err-proposal-ended)
        
        (map-set future-stakes {proposal-id: proposal-id, member: tx-sender}
            {
                stake-amount: amount,
                predicted-outcome: predicted-outcome
            }
        )
        
        (ok true)
    )
)

;; Admin function to update decay rate
(define-public (set-decay-rate (new-rate uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set decay-rate new-rate)
        (ok true)
    )
)

;; Admin function to update minimum stake
(define-public (set-min-stake (new-min uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set min-stake-amount new-min)
        (ok true)
    )
)
