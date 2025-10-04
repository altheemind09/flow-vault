;; FlowVault - Decentralized Notification Infrastructure
;; A multi-chain event aggregation and intelligent filtering platform

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-insufficient-stake (err u101))
(define-constant err-node-not-found (err u102))
(define-constant err-developer-not-found (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-already-registered (err u105))
(define-constant err-insufficient-balance (err u106))
(define-constant err-notification-failed (err u107))
(define-constant err-unauthorized (err u108))

;; Minimum stake requirements
(define-constant min-node-stake u1000000) ;; 1 STX in microSTX
(define-constant min-developer-stake u5000000) ;; 5 STX in microSTX

;; Data Variables
(define-data-var protocol-fee-percentage uint u2) ;; 2% protocol fee
(define-data-var total-notifications-delivered uint u0)
(define-data-var treasury-balance uint u0)

;; Data Maps

;; Node Operators
(define-map node-operators
    principal
    {
        stake-amount: uint,
        reputation-score: uint,
        notifications-delivered: uint,
        rewards-earned: uint,
        is-active: bool,
        registration-block: uint
    }
)

;; Developer Stakes
(define-map developer-stakes
    principal
    {
        stake-amount: uint,
        reputation-score: uint,
        total-notifications-sent: uint,
        is-active: bool,
        registration-block: uint
    }
)

;; Subscription Tiers
(define-map subscription-tiers
    uint
    {
        tier-name: (string-ascii 50),
        price-per-notification: uint,
        max-notifications-per-day: uint,
        priority-level: uint
    }
)

;; User Subscriptions
(define-map user-subscriptions
    principal
    {
        tier-id: uint,
        developer: principal,
        is-active: bool,
        expiry-block: uint
    }
)

;; Notification Records (for Proof of Notification)
(define-map notification-records
    {notification-id: uint, node-operator: principal}
    {
        developer: principal,
        timestamp: uint,
        delivery-proof: (buff 32),
        reward-amount: uint,
        verified: bool
    }
)

;; Notification counter
(define-data-var notification-counter uint u0)

;; Read-only functions

(define-read-only (get-node-operator (operator principal))
    (map-get? node-operators operator)
)

(define-read-only (get-developer-stake (developer principal))
    (map-get? developer-stakes developer)
)

(define-read-only (get-subscription-tier (tier-id uint))
    (map-get? subscription-tiers tier-id)
)

(define-read-only (get-user-subscription (user principal))
    (map-get? user-subscriptions user)
)

(define-read-only (get-notification-record (notification-id uint) (operator principal))
    (map-get? notification-records {notification-id: notification-id, node-operator: operator})
)

(define-read-only (get-total-notifications-delivered)
    (var-get total-notifications-delivered)
)

(define-read-only (get-treasury-balance)
    (var-get treasury-balance)
)

(define-read-only (get-protocol-fee-percentage)
    (var-get protocol-fee-percentage)
)

;; Private functions

(define-private (calculate-reputation-bonus (reputation uint))
    (if (>= reputation u100)
        u120 ;; 20% bonus for high reputation
        (if (>= reputation u50)
            u110 ;; 10% bonus for medium reputation
            u100 ;; No bonus
        )
    )
)

(define-private (calculate-protocol-fee (amount uint))
    (/ (* amount (var-get protocol-fee-percentage)) u100)
)

;; Public functions

;; Node Operator Registration
(define-public (register-node-operator (stake-amount uint))
    (let
        (
            (operator tx-sender)
        )
        (asserts! (>= stake-amount min-node-stake) err-insufficient-stake)
        (asserts! (is-none (map-get? node-operators operator)) err-already-registered)
        
        ;; Transfer stake to contract
        (try! (stx-transfer? stake-amount operator (as-contract tx-sender)))
        
        ;; Register node operator
        (ok (map-set node-operators operator
            {
                stake-amount: stake-amount,
                reputation-score: u0,
                notifications-delivered: u0,
                rewards-earned: u0,
                is-active: true,
                registration-block: block-height
            }
        ))
    )
)

;; Developer Registration
(define-public (register-developer (stake-amount uint))
    (let
        (
            (developer tx-sender)
        )
        (asserts! (>= stake-amount min-developer-stake) err-insufficient-stake)
        (asserts! (is-none (map-get? developer-stakes developer)) err-already-registered)
        
        ;; Transfer stake to contract
        (try! (stx-transfer? stake-amount developer (as-contract tx-sender)))
        
        ;; Register developer
        (ok (map-set developer-stakes developer
            {
                stake-amount: stake-amount,
                reputation-score: u100, ;; Start with base reputation
                total-notifications-sent: u0,
                is-active: true,
                registration-block: block-height
            }
        ))
    )
)

;; Submit Notification (by developer)
(define-public (submit-notification (node-operator principal) (notification-data (buff 32)) (reward-amount uint))
    (let
        (
            (developer tx-sender)
            (notification-id (+ (var-get notification-counter) u1))
            (developer-info (unwrap! (map-get? developer-stakes developer) err-developer-not-found))
            (node-info (unwrap! (map-get? node-operators node-operator) err-node-not-found))
            (protocol-fee (calculate-protocol-fee reward-amount))
            (total-cost (+ reward-amount protocol-fee))
        )
        (asserts! (get is-active developer-info) err-unauthorized)
        (asserts! (get is-active node-info) err-unauthorized)
        (asserts! (> reward-amount u0) err-invalid-amount)
        
        ;; Transfer payment from developer
        (try! (stx-transfer? total-cost developer (as-contract tx-sender)))
        
        ;; Update treasury
        (var-set treasury-balance (+ (var-get treasury-balance) protocol-fee))
        
        ;; Create notification record
        (map-set notification-records 
            {notification-id: notification-id, node-operator: node-operator}
            {
                developer: developer,
                timestamp: block-height,
                delivery-proof: notification-data,
                reward-amount: reward-amount,
                verified: false
            }
        )
        
        ;; Update developer stats
        (map-set developer-stakes developer
            (merge developer-info {total-notifications-sent: (+ (get total-notifications-sent developer-info) u1)})
        )
        
        ;; Increment notification counter
        (var-set notification-counter notification-id)
        
        (ok notification-id)
    )
)

;; Verify Notification Delivery (Proof of Notification)
(define-public (verify-notification-delivery (notification-id uint) (node-operator principal))
    (let
        (
            (notification (unwrap! (map-get? notification-records {notification-id: notification-id, node-operator: node-operator}) err-notification-failed))
            (node-info (unwrap! (map-get? node-operators node-operator) err-node-not-found))
            (reputation-bonus (calculate-reputation-bonus (get reputation-score node-info)))
            (base-reward (get reward-amount notification))
            (final-reward (/ (* base-reward reputation-bonus) u100))
        )
        (asserts! (not (get verified notification)) err-notification-failed)
        (asserts! (is-eq tx-sender (get developer notification)) err-unauthorized)
        
        ;; Transfer reward to node operator
        (try! (as-contract (stx-transfer? final-reward tx-sender node-operator)))
        
        ;; Update notification record
        (map-set notification-records 
            {notification-id: notification-id, node-operator: node-operator}
            (merge notification {verified: true})
        )
        
        ;; Update node operator stats
        (map-set node-operators node-operator
            (merge node-info {
                notifications-delivered: (+ (get notifications-delivered node-info) u1),
                rewards-earned: (+ (get rewards-earned node-info) final-reward),
                reputation-score: (+ (get reputation-score node-info) u1)
            })
        )
        
        ;; Update global counter
        (var-set total-notifications-delivered (+ (var-get total-notifications-delivered) u1))
        
        (ok final-reward)
    )
)

;; Increase Node Operator Stake
(define-public (increase-node-stake (additional-amount uint))
    (let
        (
            (operator tx-sender)
            (node-info (unwrap! (map-get? node-operators operator) err-node-not-found))
        )
        (asserts! (> additional-amount u0) err-invalid-amount)
        
        ;; Transfer additional stake
        (try! (stx-transfer? additional-amount operator (as-contract tx-sender)))
        
        ;; Update stake amount
        (ok (map-set node-operators operator
            (merge node-info {stake-amount: (+ (get stake-amount node-info) additional-amount)})
        ))
    )
)

;; Withdraw Node Operator Stake
(define-public (withdraw-node-stake (amount uint))
    (let
        (
            (operator tx-sender)
            (node-info (unwrap! (map-get? node-operators operator) err-node-not-found))
            (remaining-stake (- (get stake-amount node-info) amount))
        )
        (asserts! (>= remaining-stake min-node-stake) err-insufficient-stake)
        
        ;; Transfer stake back to operator
        (try! (as-contract (stx-transfer? amount tx-sender operator)))
        
        ;; Update stake amount
        (ok (map-set node-operators operator
            (merge node-info {stake-amount: remaining-stake})
        ))
    )
)

;; Initialize Subscription Tiers (owner only)
(define-public (initialize-tiers)
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        ;; Basic Tier
        (map-set subscription-tiers u1
            {
                tier-name: "Basic",
                price-per-notification: u1000,
                max-notifications-per-day: u100,
                priority-level: u1
            }
        )
        
        ;; Pro Tier
        (map-set subscription-tiers u2
            {
                tier-name: "Pro",
                price-per-notification: u2000,
                max-notifications-per-day: u500,
                priority-level: u2
            }
        )
        
        ;; Enterprise Tier
        (map-set subscription-tiers u3
            {
                tier-name: "Enterprise",
                price-per-notification: u5000,
                max-notifications-per-day: u10000,
                priority-level: u3
            }
        )
        
        (ok true)
    )
)

;; Update Protocol Fee (owner only)
(define-public (update-protocol-fee (new-fee-percentage uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-fee-percentage u10) err-invalid-amount) ;; Max 10%
        (ok (var-set protocol-fee-percentage new-fee-percentage))
    )
)

;; Withdraw Treasury (owner only)
(define-public (withdraw-treasury (amount uint) (recipient principal))
    (let
        (
            (current-balance (var-get treasury-balance))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= amount current-balance) err-insufficient-balance)
        
        ;; Transfer from contract to recipient
        (try! (as-contract (stx-transfer? amount tx-sender recipient)))
        
        ;; Update treasury balance
        (var-set treasury-balance (- current-balance amount))
        
        (ok true)
    )
)
