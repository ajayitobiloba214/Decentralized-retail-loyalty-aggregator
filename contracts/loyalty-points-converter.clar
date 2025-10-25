;; Loyalty Points Converter
;; Aggregates loyalty programs, converts between currencies, manages redemptions,
;; coordinates merchant payouts, and tracks transactions

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-program-inactive (err u105))
(define-constant err-invalid-rate (err u106))
(define-constant err-already-registered (err u107))
(define-constant err-redemption-failed (err u108))

;; Data Variables
(define-data-var program-nonce uint u0)
(define-data-var transaction-nonce uint u0)
(define-data-var base-conversion-rate uint u1000) ;; Base rate multiplier (1000 = 1.0)

;; Data Maps

;; Loyalty Programs Registry
(define-map loyalty-programs
    { program-id: uint }
    {
        merchant: principal,
        program-name: (string-ascii 100),
        conversion-rate: uint, ;; Rate relative to base (1000 = 1.0)
        total-points-issued: uint,
        total-points-redeemed: uint,
        is-active: bool,
        registered-at: uint
    }
)

;; User Balances per Program
(define-map user-program-balances
    { user: principal, program-id: uint }
    {
        points: uint,
        last-updated: uint
    }
)

;; User Aggregated Balance (in base currency)
(define-map user-aggregated-balance
    { user: principal }
    {
        total-base-points: uint,
        programs-count: uint,
        last-activity: uint
    }
)

;; Merchant Profiles
(define-map merchants
    { merchant: principal }
    {
        name: (string-ascii 100),
        programs-count: uint,
        total-redemptions: uint,
        pending-payout: uint,
        registered-at: uint
    }
)

;; Redemption Transactions
(define-map redemptions
    { transaction-id: uint }
    {
        user: principal,
        merchant: principal,
        program-id: uint,
        points-redeemed: uint,
        base-points-used: uint,
        timestamp: uint
    }
)

;; Conversion Transactions
(define-map conversions
    { transaction-id: uint }
    {
        user: principal,
        from-program-id: uint,
        to-program-id: uint,
        from-points: uint,
        to-points: uint,
        timestamp: uint
    }
)

;; Program Linking (users to programs)
(define-map user-program-links
    { user: principal, program-id: uint }
    {
        linked: bool,
        linked-at: uint
    }
)

;; Merchant Payout Records
(define-map merchant-payouts
    { merchant: principal, payout-id: uint }
    {
        amount: uint,
        paid: bool,
        timestamp: uint
    }
)

;; Private Functions

(define-private (calculate-base-points (points uint) (conversion-rate uint))
    (/ (* points conversion-rate) (var-get base-conversion-rate))
)

(define-private (calculate-program-points (base-points uint) (conversion-rate uint))
    (/ (* base-points (var-get base-conversion-rate)) conversion-rate)
)

;; Public Functions

;; Register as Merchant
(define-public (register-merchant (name (string-ascii 100)))
    (begin
        (asserts! (is-none (map-get? merchants { merchant: tx-sender })) err-already-registered)
        (ok (map-set merchants
            { merchant: tx-sender }
            {
                name: name,
                programs-count: u0,
                total-redemptions: u0,
                pending-payout: u0,
                registered-at: block-height
            }
        ))
    )
)

;; Create Loyalty Program
(define-public (create-loyalty-program 
    (program-name (string-ascii 100))
    (conversion-rate uint))
    (let
        (
            (program-id (var-get program-nonce))
            (merchant-data (unwrap! (map-get? merchants { merchant: tx-sender }) err-unauthorized))
        )
        (asserts! (> conversion-rate u0) err-invalid-rate)
        
        (map-set loyalty-programs
            { program-id: program-id }
            {
                merchant: tx-sender,
                program-name: program-name,
                conversion-rate: conversion-rate,
                total-points-issued: u0,
                total-points-redeemed: u0,
                is-active: true,
                registered-at: block-height
            }
        )
        
        (map-set merchants
            { merchant: tx-sender }
            (merge merchant-data { programs-count: (+ (get programs-count merchant-data) u1) })
        )
        
        (var-set program-nonce (+ program-id u1))
        (ok program-id)
    )
)

;; Link User to Program
(define-public (link-program (program-id uint))
    (let
        (
            (program (unwrap! (map-get? loyalty-programs { program-id: program-id }) err-not-found))
            (user-agg-balance (default-to 
                { total-base-points: u0, programs-count: u0, last-activity: u0 }
                (map-get? user-aggregated-balance { user: tx-sender })))
        )
        (asserts! (get is-active program) err-program-inactive)
        
        (map-set user-program-links
            { user: tx-sender, program-id: program-id }
            {
                linked: true,
                linked-at: block-height
            }
        )
        
        (map-set user-program-balances
            { user: tx-sender, program-id: program-id }
            {
                points: u0,
                last-updated: block-height
            }
        )
        
        (map-set user-aggregated-balance
            { user: tx-sender }
            (merge user-agg-balance { 
                programs-count: (+ (get programs-count user-agg-balance) u1),
                last-activity: block-height
            })
        )
        (ok true)
    )
)

;; Add Points to User (by merchant)
(define-public (add-points (user principal) (program-id uint) (points uint))
    (let
        (
            (program (unwrap! (map-get? loyalty-programs { program-id: program-id }) err-not-found))
            (user-balance (default-to 
                { points: u0, last-updated: u0 }
                (map-get? user-program-balances { user: user, program-id: program-id })))
            (user-agg-balance (default-to 
                { total-base-points: u0, programs-count: u0, last-activity: u0 }
                (map-get? user-aggregated-balance { user: user })))
            (base-points (calculate-base-points points (get conversion-rate program)))
        )
        (asserts! (is-eq tx-sender (get merchant program)) err-unauthorized)
        (asserts! (get is-active program) err-program-inactive)
        (asserts! (> points u0) err-invalid-amount)
        
        ;; Update program balance
        (map-set user-program-balances
            { user: user, program-id: program-id }
            {
                points: (+ (get points user-balance) points),
                last-updated: block-height
            }
        )
        
        ;; Update aggregated balance
        (map-set user-aggregated-balance
            { user: user }
            {
                total-base-points: (+ (get total-base-points user-agg-balance) base-points),
                programs-count: (get programs-count user-agg-balance),
                last-activity: block-height
            }
        )
        
        ;; Update program stats
        (map-set loyalty-programs
            { program-id: program-id }
            (merge program { total-points-issued: (+ (get total-points-issued program) points) })
        )
        (ok true)
    )
)

;; Convert Points Between Programs
(define-public (convert-points 
    (from-program-id uint)
    (to-program-id uint)
    (from-points uint))
    (let
        (
            (from-program (unwrap! (map-get? loyalty-programs { program-id: from-program-id }) err-not-found))
            (to-program (unwrap! (map-get? loyalty-programs { program-id: to-program-id }) err-not-found))
            (from-balance (unwrap! (map-get? user-program-balances 
                { user: tx-sender, program-id: from-program-id }) err-not-found))
            (to-balance (default-to 
                { points: u0, last-updated: u0 }
                (map-get? user-program-balances { user: tx-sender, program-id: to-program-id })))
            (base-points (calculate-base-points from-points (get conversion-rate from-program)))
            (to-points (calculate-program-points base-points (get conversion-rate to-program)))
            (transaction-id (var-get transaction-nonce))
        )
        (asserts! (>= (get points from-balance) from-points) err-insufficient-balance)
        (asserts! (get is-active from-program) err-program-inactive)
        (asserts! (get is-active to-program) err-program-inactive)
        
        ;; Deduct from source program
        (map-set user-program-balances
            { user: tx-sender, program-id: from-program-id }
            {
                points: (- (get points from-balance) from-points),
                last-updated: block-height
            }
        )
        
        ;; Add to destination program
        (map-set user-program-balances
            { user: tx-sender, program-id: to-program-id }
            {
                points: (+ (get points to-balance) to-points),
                last-updated: block-height
            }
        )
        
        ;; Record conversion
        (map-set conversions
            { transaction-id: transaction-id }
            {
                user: tx-sender,
                from-program-id: from-program-id,
                to-program-id: to-program-id,
                from-points: from-points,
                to-points: to-points,
                timestamp: block-height
            }
        )
        
        (var-set transaction-nonce (+ transaction-id u1))
        (ok to-points)
    )
)

;; Redeem Points at Merchant
(define-public (redeem-points (program-id uint) (points uint))
    (let
        (
            (program (unwrap! (map-get? loyalty-programs { program-id: program-id }) err-not-found))
            (user-balance (unwrap! (map-get? user-program-balances 
                { user: tx-sender, program-id: program-id }) err-not-found))
            (user-agg-balance (unwrap! (map-get? user-aggregated-balance { user: tx-sender }) err-not-found))
            (merchant-data (unwrap! (map-get? merchants { merchant: (get merchant program) }) err-not-found))
            (base-points (calculate-base-points points (get conversion-rate program)))
            (transaction-id (var-get transaction-nonce))
        )
        (asserts! (>= (get points user-balance) points) err-insufficient-balance)
        (asserts! (get is-active program) err-program-inactive)
        (asserts! (> points u0) err-invalid-amount)
        
        ;; Deduct points
        (map-set user-program-balances
            { user: tx-sender, program-id: program-id }
            {
                points: (- (get points user-balance) points),
                last-updated: block-height
            }
        )
        
        ;; Update aggregated balance
        (map-set user-aggregated-balance
            { user: tx-sender }
            (merge user-agg-balance {
                total-base-points: (- (get total-base-points user-agg-balance) base-points),
                last-activity: block-height
            })
        )
        
        ;; Update program stats
        (map-set loyalty-programs
            { program-id: program-id }
            (merge program { total-points-redeemed: (+ (get total-points-redeemed program) points) })
        )
        
        ;; Update merchant stats
        (map-set merchants
            { merchant: (get merchant program) }
            (merge merchant-data { 
                total-redemptions: (+ (get total-redemptions merchant-data) u1),
                pending-payout: (+ (get pending-payout merchant-data) points)
            })
        )
        
        ;; Record redemption
        (map-set redemptions
            { transaction-id: transaction-id }
            {
                user: tx-sender,
                merchant: (get merchant program),
                program-id: program-id,
                points-redeemed: points,
                base-points-used: base-points,
                timestamp: block-height
            }
        )
        
        (var-set transaction-nonce (+ transaction-id u1))
        (ok transaction-id)
    )
)

;; Update Conversion Rate (merchant only)
(define-public (update-conversion-rate (program-id uint) (new-rate uint))
    (let
        (
            (program (unwrap! (map-get? loyalty-programs { program-id: program-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get merchant program)) err-unauthorized)
        (asserts! (> new-rate u0) err-invalid-rate)
        
        (ok (map-set loyalty-programs
            { program-id: program-id }
            (merge program { conversion-rate: new-rate })
        ))
    )
)

;; Deactivate Program (merchant only)
(define-public (deactivate-program (program-id uint))
    (let
        (
            (program (unwrap! (map-get? loyalty-programs { program-id: program-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get merchant program)) err-unauthorized)
        
        (ok (map-set loyalty-programs
            { program-id: program-id }
            (merge program { is-active: false })
        ))
    )
)

;; Read-only Functions

(define-read-only (get-program (program-id uint))
    (map-get? loyalty-programs { program-id: program-id })
)

(define-read-only (get-user-program-balance (user principal) (program-id uint))
    (map-get? user-program-balances { user: user, program-id: program-id })
)

(define-read-only (get-user-aggregated-balance (user principal))
    (map-get? user-aggregated-balance { user: user })
)

(define-read-only (get-merchant (merchant principal))
    (map-get? merchants { merchant: merchant })
)

(define-read-only (get-redemption (transaction-id uint))
    (map-get? redemptions { transaction-id: transaction-id })
)

(define-read-only (get-conversion (transaction-id uint))
    (map-get? conversions { transaction-id: transaction-id })
)

(define-read-only (is-program-linked (user principal) (program-id uint))
    (map-get? user-program-links { user: user, program-id: program-id })
)

(define-read-only (calculate-conversion (from-program-id uint) (to-program-id uint) (from-points uint))
    (match (map-get? loyalty-programs { program-id: from-program-id })
        from-program
            (match (map-get? loyalty-programs { program-id: to-program-id })
                to-program
                    (let
                        (
                            (base-points (calculate-base-points from-points (get conversion-rate from-program)))
                            (to-points (calculate-program-points base-points (get conversion-rate to-program)))
                        )
                        (ok to-points)
                    )
                err-not-found
            )
        err-not-found
    )
)

