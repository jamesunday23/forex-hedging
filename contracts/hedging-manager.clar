
;; title: hedging-manager
;; version: 1.0.0
;; summary: Foreign Exchange Rate Hedging Platform for Small Businesses
;; description: Automated hedging contracts with rate monitoring and settlement processing

;; Error constants
(define-constant ERR-UNAUTHORIZED (err u1))
(define-constant ERR-INVALID-AMOUNT (err u2))
(define-constant ERR-CONTRACT-NOT-FOUND (err u3))
(define-constant ERR-CONTRACT-EXPIRED (err u4))
(define-constant ERR-INVALID-RATE (err u5))
(define-constant ERR-INSUFFICIENT-COLLATERAL (err u6))
(define-constant ERR-ALREADY-SETTLED (err u7))
(define-constant ERR-SETTLEMENT-TOO-EARLY (err u8))

;; Data variables
(define-data-var contract-id-counter uint u1)
(define-data-var oracle-address principal tx-sender)

;; Data maps
(define-map hedging-contracts 
    uint 
    {
        business: principal,
        currency-pair: (string-ascii 6),
        hedge-amount: uint,
        target-rate: uint,
        strike-rate: uint,
        expiry-block: uint,
        collateral: uint,
        is-settled: bool,
        created-at: uint,
        settlement-rate: (optional uint)
    }
)

(define-map currency-rates
    (string-ascii 6)
    {
        rate: uint,
        last-updated: uint,
        volatility: uint
    }
)

(define-map business-profiles
    principal
    {
        risk-score: uint,
        total-contracts: uint,
        active-exposure: uint
    }
)

;; Public functions

;; Create a new hedging contract
(define-public (create-hedge-contract 
    (currency-pair (string-ascii 6)) 
    (hedge-amount uint) 
    (target-rate uint) 
    (duration-blocks uint)
    (collateral uint))
    (let (
        (contract-id (var-get contract-id-counter))
        (current-rate (default-to u0 (get rate (map-get? currency-rates currency-pair))))
        (strike-rate (+ target-rate (/ (* target-rate u5) u100))) ;; 5% above target
        (expiry-block (+ stacks-block-height duration-blocks))
        (min-collateral (/ (* hedge-amount u20) u100)) ;; 20% minimum collateral
    )
        (asserts! (> hedge-amount u0) ERR-INVALID-AMOUNT)
        (asserts! (>= collateral min-collateral) ERR-INSUFFICIENT-COLLATERAL)
        (asserts! (> target-rate u0) ERR-INVALID-RATE)
        (asserts! (> duration-blocks u0) ERR-INVALID-AMOUNT)
        
        ;; Store the hedging contract
        (map-set hedging-contracts contract-id {
            business: tx-sender,
            currency-pair: currency-pair,
            hedge-amount: hedge-amount,
            target-rate: target-rate,
            strike-rate: strike-rate,
            expiry-block: expiry-block,
            collateral: collateral,
            is-settled: false,
            created-at: stacks-block-height,
            settlement-rate: none
        })
        
        ;; Update business profile
        (map-set business-profiles tx-sender {
            risk-score: (default-to u100 (get risk-score (map-get? business-profiles tx-sender))),
            total-contracts: (+ (default-to u0 (get total-contracts (map-get? business-profiles tx-sender))) u1),
            active-exposure: (+ (default-to u0 (get active-exposure (map-get? business-profiles tx-sender))) hedge-amount)
        })
        
        ;; Increment counter
        (var-set contract-id-counter (+ contract-id u1))
        
        (ok contract-id)
    )
)

;; Update exchange rate (oracle function)
(define-public (update-exchange-rate 
    (currency-pair (string-ascii 6)) 
    (new-rate uint) 
    (volatility uint))
    (begin
        (asserts! (is-eq tx-sender (var-get oracle-address)) ERR-UNAUTHORIZED)
        (asserts! (> new-rate u0) ERR-INVALID-RATE)
        
        (map-set currency-rates currency-pair {
            rate: new-rate,
            last-updated: stacks-block-height,
            volatility: volatility
        })
        
        (ok true)
    )
)

;; Settle a hedging contract
(define-public (settle-contract (contract-id uint))
    (let (
        (contract-info (unwrap! (map-get? hedging-contracts contract-id) ERR-CONTRACT-NOT-FOUND))
        (current-rate (default-to u0 (get rate (map-get? currency-rates (get currency-pair contract-info)))))
        (business (get business contract-info))
        (hedge-amount (get hedge-amount contract-info))
        (strike-rate (get strike-rate contract-info))
        (collateral (get collateral contract-info))
    )
        (asserts! (not (get is-settled contract-info)) ERR-ALREADY-SETTLED)
        (asserts! (>= stacks-block-height (get expiry-block contract-info)) ERR-SETTLEMENT-TOO-EARLY)
        (asserts! (> current-rate u0) ERR-INVALID-RATE)
        
        ;; Calculate settlement
        (let (
            (rate-difference (if (> current-rate strike-rate) 
                                (- current-rate strike-rate) 
                                u0))
            (payout (if (> rate-difference u0)
                       (/ (* hedge-amount rate-difference) strike-rate)
                       u0))
            (final-payout (if (> payout collateral) collateral payout))
        )
            ;; Update contract as settled
            (map-set hedging-contracts contract-id 
                (merge contract-info {
                    is-settled: true,
                    settlement-rate: (some current-rate)
                })
            )
            
            ;; Update business profile - reduce active exposure
            (map-set business-profiles business {
                risk-score: (default-to u100 (get risk-score (map-get? business-profiles business))),
                total-contracts: (default-to u1 (get total-contracts (map-get? business-profiles business))),
                active-exposure: (- (default-to hedge-amount (get active-exposure (map-get? business-profiles business))) hedge-amount)
            })
            
            (ok { payout: final-payout, rate: current-rate })
        )
    )
)

;; Update oracle address (admin function)
(define-public (set-oracle-address (new-oracle principal))
    (begin
        (asserts! (is-eq tx-sender (var-get oracle-address)) ERR-UNAUTHORIZED)
        (var-set oracle-address new-oracle)
        (ok true)
    )
)

;; Read-only functions

;; Get contract details
(define-read-only (get-contract (contract-id uint))
    (map-get? hedging-contracts contract-id)
)

;; Get current exchange rate
(define-read-only (get-exchange-rate (currency-pair (string-ascii 6)))
    (map-get? currency-rates currency-pair)
)

;; Get business profile
(define-read-only (get-business-profile (business principal))
    (map-get? business-profiles business)
)

;; Calculate hedge premium based on volatility and duration
(define-read-only (calculate-premium 
    (currency-pair (string-ascii 6)) 
    (hedge-amount uint) 
    (duration-blocks uint))
    (let (
        (rate-info (default-to { rate: u0, last-updated: u0, volatility: u50 } 
                               (map-get? currency-rates currency-pair)))
        (base-premium (/ (* hedge-amount u2) u100)) ;; 2% base premium
        (volatility-adjustment (/ (* base-premium (get volatility rate-info)) u100))
        (duration-adjustment (/ (* base-premium duration-blocks) u144)) ;; Adjust for duration (144 blocks/day)
    )
        (+ base-premium volatility-adjustment duration-adjustment)
    )
)

;; Check if contract is eligible for settlement
(define-read-only (is-settlement-eligible (contract-id uint))
    (match (map-get? hedging-contracts contract-id)
        contract-info
            (and 
                (not (get is-settled contract-info))
                (>= stacks-block-height (get expiry-block contract-info))
            )
        false
    )
)

;; Get total active exposure for platform
(define-read-only (get-platform-exposure)
    (fold + 
        (list u0) ;; This would need to be implemented with a proper data structure in production
        u0
    )
)
