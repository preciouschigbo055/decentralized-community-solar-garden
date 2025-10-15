;; Energy Credit Distributor Smart Contract
;; Manages energy production tracking, credit calculation, and automated distribution to community members

;; ===================================
;; CONSTANTS AND ERROR CODES
;; ===================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u2000))
(define-constant ERR-INVALID-AMOUNT (err u2001))
(define-constant ERR-ALREADY-EXISTS (err u2002))
(define-constant ERR-NOT-FOUND (err u2003))
(define-constant ERR-INSUFFICIENT-CREDITS (err u2004))
(define-constant ERR-INVALID-PERIOD (err u2005))
(define-constant ERR-TRADING-SUSPENDED (err u2006))
(define-constant ERR-INVALID-RATE (err u2007))
(define-constant ERR-CREDIT-EXPIRED (err u2008))

;; Credit types
(define-constant CREDIT-TYPE-PRODUCTION u1)
(define-constant CREDIT-TYPE-CONSERVATION u2)
(define-constant CREDIT-TYPE-COMMUNITY-BONUS u3)
(define-constant CREDIT-TYPE-REFERRAL u4)

;; ===================================
;; DATA VARIABLES
;; ===================================

(define-data-var next-production-record-id uint u1)
(define-data-var next-credit-transaction-id uint u1)
(define-data-var next-trading-order-id uint u1)
(define-data-var total-energy-produced uint u0)
(define-data-var total-credits-issued uint u0)
(define-data-var credit-exchange-rate uint u1000) ;; 1 kWh = 1000 credits
(define-data-var trading-enabled bool true)
(define-data-var credit-expiry-period uint u52560) ;; ~1 year in blocks

;; ===================================
;; DATA MAPS
;; ===================================

;; Energy Production Records
(define-map energy-production-records uint {
    record-id: uint,
    installation-id: uint,
    energy-produced: uint, ;; in kWh
    production-period: uint,
    recorded-at: uint,
    verified-by: (list 5 principal),
    verification-status: (string-ascii 20), ;; "pending", "verified", "disputed"
    weather-conditions: (string-ascii 50),
    system-efficiency: uint,
    recorded-by: principal,
    oracle-data-hash: (optional (buff 32))
})

;; Energy Credit Balances
(define-map energy-credit-balances { owner: principal, credit-type: uint } {
    total-credits: uint,
    earned-this-period: uint,
    last-earned: uint,
    credits-used: uint,
    credits-traded: uint,
    expiry-date: uint,
    locked-credits: uint, ;; Credits locked in trades or governance
    bonus-multiplier: uint
})

;; Credit Distribution History
(define-map credit-distributions uint {
    transaction-id: uint,
    installation-id: uint,
    production-record-id: uint,
    total-credits-distributed: uint,
    distribution-date: uint,
    beneficiary-count: uint,
    distribution-method: (string-ascii 30), ;; "proportional", "equal", "merit-based"
    bonus-credits-included: uint,
    distribution-completed: bool
})

;; Individual Credit Allocations
(define-map credit-allocations { transaction-id: uint, beneficiary: principal } {
    credits-allocated: uint,
    ownership-percentage: uint,
    bonus-credits: uint,
    allocation-reason: (string-ascii 100),
    claimed: bool,
    claim-date: (optional uint)
})

;; Credit Trading Orders
(define-map credit-trading-orders uint {
    order-id: uint,
    trader: principal,
    order-type: (string-ascii 10), ;; "buy", "sell"
    credit-type: uint,
    quantity: uint,
    price-per-credit: uint,
    status: (string-ascii 20), ;; "active", "filled", "cancelled", "expired"
    created-at: uint,
    expires-at: uint,
    filled-quantity: uint,
    counterparty: (optional principal)
})

;; Grid Integration Records
(define-map grid-transactions uint {
    transaction-id: uint,
    installation-id: uint,
    transaction-type: (string-ascii 20), ;; "sell-to-grid", "buy-from-grid"
    energy-amount: uint,
    transaction-rate: uint, ;; price per kWh
    transaction-date: uint,
    grid-provider: (string-ascii 50),
    settlement-status: (string-ascii 20),
    revenue-generated: uint,
    community-share: uint
})

;; Oracle Data Sources
(define-map oracle-sources principal {
    source-name: (string-ascii 50),
    reliability-score: uint,
    data-points-provided: uint,
    verification-count: uint,
    last-update: uint,
    authorized-installations: (list 50 uint),
    compensation-earned: uint,
    trust-rating: uint
})

;; Energy Conservation Tracking
(define-map conservation-records { member: principal, period: uint } {
    baseline-usage: uint,
    actual-usage: uint,
    conservation-achieved: uint,
    conservation-percentage: uint,
    conservation-credits-earned: uint,
    conservation-method: (string-ascii 100),
    verified: bool,
    verification-date: (optional uint)
})

;; Credit Market Statistics
(define-map market-statistics { period: uint } {
    total-volume-traded: uint,
    average-price: uint,
    highest-price: uint,
    lowest-price: uint,
    active-orders: uint,
    completed-trades: uint,
    market-makers: uint,
    liquidity-index: uint
})

;; Community Credit Pools
(define-map community-pools { pool-id: uint } {
    pool-name: (string-ascii 50),
    total-credits: uint,
    contributors: uint,
    distribution-criteria: (string-ascii 100),
    pool-manager: principal,
    created-at: uint,
    last-distribution: (optional uint),
    distribution-frequency: uint
})

;; ===================================
;; AUTHORIZATION FUNCTIONS
;; ===================================

(define-private (is-contract-owner (user principal))
    (is-eq user CONTRACT-OWNER))

(define-private (is-authorized-oracle (user principal))
    (is-some (map-get? oracle-sources user)))

(define-private (has-installation-access (user principal) (installation-id uint))
    ;; This would integrate with the solar-garden-manager contract
    ;; For now, simplified check
    true)

;; ===================================
;; ENERGY PRODUCTION TRACKING FUNCTIONS
;; ===================================

(define-public (record-energy-production
    (installation-id uint)
    (energy-produced uint)
    (weather-conditions (string-ascii 50))
    (system-efficiency uint)
    (oracle-data-hash (optional (buff 32))))
    (let ((record-id (var-get next-production-record-id)))
        (asserts! (> energy-produced u0) ERR-INVALID-AMOUNT)
        (asserts! (or (is-authorized-oracle tx-sender) 
                      (has-installation-access tx-sender installation-id)) ERR-NOT-AUTHORIZED)
        (asserts! (<= system-efficiency u100) ERR-INVALID-AMOUNT)
        
        ;; Create production record
        (map-set energy-production-records record-id {
            record-id: record-id,
            installation-id: installation-id,
            energy-produced: energy-produced,
            production-period: block-height,
            recorded-at: block-height,
            verified-by: (list),
            verification-status: "pending",
            weather-conditions: weather-conditions,
            system-efficiency: system-efficiency,
            recorded-by: tx-sender,
            oracle-data-hash: oracle-data-hash
        })
        
        ;; Update total energy produced
        (var-set total-energy-produced (+ (var-get total-energy-produced) energy-produced))
        
        ;; Automatically calculate and distribute credits
        (try! (calculate-and-distribute-credits record-id))
        
        (var-set next-production-record-id (+ record-id u1))
        (ok record-id)))

(define-public (verify-production-record (record-id uint))
    (let ((record (unwrap! (map-get? energy-production-records record-id) ERR-NOT-FOUND)))
        (asserts! (is-authorized-oracle tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get verification-status record) "pending") ERR-INVALID-AMOUNT)
        
        ;; Add verifier to list
        (let ((current-verifiers (get verified-by record)))
            (asserts! (< (len current-verifiers) u5) ERR-INVALID-AMOUNT)
            
            (map-set energy-production-records record-id
                (merge record {
                    verified-by: (unwrap-panic (as-max-len? (append current-verifiers tx-sender) u5)),
                    verification-status: (if (>= (+ (len current-verifiers) u1) u3) "verified" "pending")
                })))
        (ok true)))

;; ===================================
;; CREDIT CALCULATION AND DISTRIBUTION
;; ===================================

(define-private (calculate-and-distribute-credits (production-record-id uint))
    (let (
        (record (unwrap! (map-get? energy-production-records production-record-id) ERR-NOT-FOUND))
        (transaction-id (var-get next-credit-transaction-id))
        (installation-id (get installation-id record))
        (energy-produced (get energy-produced record))
        (total-credits (/ (* energy-produced (var-get credit-exchange-rate)) u1000))
    )
        ;; Create credit distribution record
        (map-set credit-distributions transaction-id {
            transaction-id: transaction-id,
            installation-id: installation-id,
            production-record-id: production-record-id,
            total-credits-distributed: total-credits,
            distribution-date: block-height,
            beneficiary-count: u0,
            distribution-method: "proportional",
            bonus-credits-included: u0,
            distribution-completed: false
        })
        
        ;; This would integrate with solar-garden-manager to get ownership shares
        ;; For now, simplified implementation
        (unwrap! (distribute-credits-to-owners transaction-id installation-id total-credits) ERR-INVALID-AMOUNT)
        
        ;; Update total credits issued
        (var-set total-credits-issued (+ (var-get total-credits-issued) total-credits))
        
        (var-set next-credit-transaction-id (+ transaction-id u1))
        (ok transaction-id)))

(define-private (distribute-credits-to-owners (transaction-id uint) (installation-id uint) (total-credits uint))
    ;; Simplified distribution - in reality, this would query ownership shares from solar-garden-manager
    ;; For demonstration, distribute credits to tx-sender (would be multiple owners)
    
    (let ((owner-credits total-credits)) ;; Simplified: all credits to one owner
        ;; Update owner's credit balance
        (update-credit-balance tx-sender CREDIT-TYPE-PRODUCTION owner-credits)
        
        ;; Record individual allocation
        (map-set credit-allocations { transaction-id: transaction-id, beneficiary: tx-sender } {
            credits-allocated: owner-credits,
            ownership-percentage: u100, ;; Simplified
            bonus-credits: u0,
            allocation-reason: "Energy production ownership share",
            claimed: true,
            claim-date: (some block-height)
        })
        
        ;; Mark distribution as completed
        (map-set credit-distributions transaction-id
            (merge (unwrap-panic (map-get? credit-distributions transaction-id)) {
                beneficiary-count: u1,
                distribution-completed: true
            }))
        
        (ok true)))

(define-private (update-credit-balance (owner principal) (credit-type uint) (credits uint))
    (let ((current-balance (map-get? energy-credit-balances { owner: owner, credit-type: credit-type })))
        (match current-balance
            balance (map-set energy-credit-balances { owner: owner, credit-type: credit-type }
                (merge balance {
                    total-credits: (+ (get total-credits balance) credits),
                    earned-this-period: (+ (get earned-this-period balance) credits),
                    last-earned: block-height,
                    expiry-date: (+ block-height (var-get credit-expiry-period))
                }))
            ;; Create new balance record
            (map-set energy-credit-balances { owner: owner, credit-type: credit-type } {
                total-credits: credits,
                earned-this-period: credits,
                last-earned: block-height,
                credits-used: u0,
                credits-traded: u0,
                expiry-date: (+ block-height (var-get credit-expiry-period)),
                locked-credits: u0,
                bonus-multiplier: u100
            }))))

;; ===================================
;; CREDIT TRADING FUNCTIONS
;; ===================================

(define-public (create-credit-trade-order
    (order-type (string-ascii 10))
    (credit-type uint)
    (quantity uint)
    (price-per-credit uint)
    (duration-blocks uint))
    (let ((order-id (var-get next-trading-order-id)))
        (asserts! (var-get trading-enabled) ERR-TRADING-SUSPENDED)
        (asserts! (> quantity u0) ERR-INVALID-AMOUNT)
        (asserts! (> price-per-credit u0) ERR-INVALID-RATE)
        (asserts! (> duration-blocks u0) ERR-INVALID-PERIOD)
        
        ;; For sell orders, ensure user has sufficient credits
        (if (is-eq order-type "sell")
            (let ((user-balance (get-user-credit-balance tx-sender credit-type)))
                (asserts! (>= user-balance quantity) ERR-INSUFFICIENT-CREDITS)
                ;; Lock the credits being sold
                (try! (lock-credits tx-sender credit-type quantity)))
            true)
        
        ;; Create trading order
        (map-set credit-trading-orders order-id {
            order-id: order-id,
            trader: tx-sender,
            order-type: order-type,
            credit-type: credit-type,
            quantity: quantity,
            price-per-credit: price-per-credit,
            status: "active",
            created-at: block-height,
            expires-at: (+ block-height duration-blocks),
            filled-quantity: u0,
            counterparty: none
        })
        
        (var-set next-trading-order-id (+ order-id u1))
        (ok order-id)))

(define-public (fill-credit-trade-order (order-id uint) (quantity-to-fill uint))
    (let ((order (unwrap! (map-get? credit-trading-orders order-id) ERR-NOT-FOUND)))
        (asserts! (var-get trading-enabled) ERR-TRADING-SUSPENDED)
        (asserts! (is-eq (get status order) "active") ERR-INVALID-AMOUNT)
        (asserts! (<= block-height (get expires-at order)) ERR-CREDIT-EXPIRED)
        (asserts! (not (is-eq tx-sender (get trader order))) ERR-NOT-AUTHORIZED)
        (asserts! (<= quantity-to-fill (- (get quantity order) (get filled-quantity order))) ERR-INVALID-AMOUNT)
        
        (let (
            (is-buy-order (is-eq (get order-type order) "buy"))
            (seller (if is-buy-order tx-sender (get trader order)))
            (buyer (if is-buy-order (get trader order) tx-sender))
            (total-cost (* quantity-to-fill (get price-per-credit order)))
        )
            ;; Execute the trade
            (try! (execute-credit-transfer seller buyer (get credit-type order) quantity-to-fill))
            
            ;; Update order status
            (let ((new-filled-quantity (+ (get filled-quantity order) quantity-to-fill)))
                (map-set credit-trading-orders order-id
                    (merge order {
                        filled-quantity: new-filled-quantity,
                        status: (if (is-eq new-filled-quantity (get quantity order)) "filled" "active"),
                        counterparty: (some tx-sender)
                    })))
            
            ;; Update market statistics
            (update-market-statistics quantity-to-fill (get price-per-credit order))
            
            (ok true))))

;; ===================================
;; GRID INTEGRATION FUNCTIONS
;; ===================================

(define-public (record-grid-transaction
    (installation-id uint)
    (transaction-type (string-ascii 20))
    (energy-amount uint)
    (transaction-rate uint)
    (grid-provider (string-ascii 50)))
    (let ((transaction-id (var-get next-credit-transaction-id)))
        (asserts! (has-installation-access tx-sender installation-id) ERR-NOT-AUTHORIZED)
        (asserts! (> energy-amount u0) ERR-INVALID-AMOUNT)
        (asserts! (> transaction-rate u0) ERR-INVALID-RATE)
        
        (let ((revenue (/ (* energy-amount transaction-rate) u1000)))
            ;; Record grid transaction
            (map-set grid-transactions transaction-id {
                transaction-id: transaction-id,
                installation-id: installation-id,
                transaction-type: transaction-type,
                energy-amount: energy-amount,
                transaction-rate: transaction-rate,
                transaction-date: block-height,
                grid-provider: grid-provider,
                settlement-status: "pending",
                revenue-generated: revenue,
                community-share: (/ (* revenue u90) u100) ;; 90% to community, 10% platform fee
            })
            
            ;; If selling to grid, create community bonus credits
            (if (is-eq transaction-type "sell-to-grid")
                (unwrap! (issue-community-bonus-credits installation-id energy-amount) ERR-INVALID-AMOUNT)
                u0)
            
            (var-set next-credit-transaction-id (+ transaction-id u1))
            (ok transaction-id))))

(define-private (issue-community-bonus-credits (installation-id uint) (energy-amount uint))
    (let ((bonus-credits (/ (* energy-amount u10) u100))) ;; 10% bonus credits for grid sales
        ;; This would distribute bonus credits to community members
        ;; Simplified implementation
        (update-credit-balance tx-sender CREDIT-TYPE-COMMUNITY-BONUS bonus-credits)
        (ok bonus-credits)))

;; ===================================
;; CONSERVATION TRACKING FUNCTIONS
;; ===================================

(define-public (record-conservation-achievement
    (period uint)
    (baseline-usage uint)
    (actual-usage uint)
    (conservation-method (string-ascii 100)))
    (begin
        (asserts! (> baseline-usage actual-usage) ERR-INVALID-AMOUNT)
        
        (let (
            (conservation-achieved (- baseline-usage actual-usage))
            (conservation-percentage (/ (* conservation-achieved u100) baseline-usage))
            (conservation-credits (/ (* conservation-achieved (var-get credit-exchange-rate)) u1000))
        )
            ;; Record conservation achievement
            (map-set conservation-records { member: tx-sender, period: period } {
                baseline-usage: baseline-usage,
                actual-usage: actual-usage,
                conservation-achieved: conservation-achieved,
                conservation-percentage: conservation-percentage,
                conservation-credits-earned: conservation-credits,
                conservation-method: conservation-method,
                verified: false,
                verification-date: none
            })
            
            ;; Award conservation credits
            (update-credit-balance tx-sender CREDIT-TYPE-CONSERVATION conservation-credits)
            
            (ok conservation-credits))))

;; ===================================
;; ORACLE MANAGEMENT FUNCTIONS
;; ===================================

(define-public (register-oracle-source
    (source-name (string-ascii 50))
    (authorized-installations (list 50 uint)))
    (begin
        (asserts! (is-none (map-get? oracle-sources tx-sender)) ERR-ALREADY-EXISTS)
        
        (map-set oracle-sources tx-sender {
            source-name: source-name,
            reliability-score: u100,
            data-points-provided: u0,
            verification-count: u0,
            last-update: block-height,
            authorized-installations: authorized-installations,
            compensation-earned: u0,
            trust-rating: u100
        })
        (ok true)))

(define-public (update-oracle-reliability (oracle principal) (new-score uint))
    (let ((oracle-data (unwrap! (map-get? oracle-sources oracle) ERR-NOT-FOUND)))
        (asserts! (is-contract-owner tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (<= new-score u100) ERR-INVALID-AMOUNT)
        
        (map-set oracle-sources oracle
            (merge oracle-data { reliability-score: new-score }))
        (ok true)))

;; ===================================
;; HELPER FUNCTIONS
;; ===================================

(define-private (execute-credit-transfer (from principal) (to principal) (credit-type uint) (amount uint))
    ;; Transfer credits from seller to buyer
    (let (
        (from-balance (unwrap! (map-get? energy-credit-balances { owner: from, credit-type: credit-type }) ERR-INSUFFICIENT-CREDITS))
        (to-balance (map-get? energy-credit-balances { owner: to, credit-type: credit-type }))
    )
        (asserts! (>= (- (get total-credits from-balance) (get locked-credits from-balance)) amount) ERR-INSUFFICIENT-CREDITS)
        
        ;; Update sender balance
        (map-set energy-credit-balances { owner: from, credit-type: credit-type }
            (merge from-balance {
                total-credits: (- (get total-credits from-balance) amount),
                credits-traded: (+ (get credits-traded from-balance) amount),
                locked-credits: (- (get locked-credits from-balance) amount)
            }))
        
        ;; Update receiver balance
        (match to-balance
            balance (map-set energy-credit-balances { owner: to, credit-type: credit-type }
                (merge balance {
                    total-credits: (+ (get total-credits balance) amount)
                }))
            ;; Create new balance for receiver
            (map-set energy-credit-balances { owner: to, credit-type: credit-type } {
                total-credits: amount,
                earned-this-period: u0,
                last-earned: u0,
                credits-used: u0,
                credits-traded: u0,
                expiry-date: (+ block-height (var-get credit-expiry-period)),
                locked-credits: u0,
                bonus-multiplier: u100
            }))
        
        (ok true)))

(define-private (lock-credits (owner principal) (credit-type uint) (amount uint))
    (let ((balance (unwrap! (map-get? energy-credit-balances { owner: owner, credit-type: credit-type }) ERR-INSUFFICIENT-CREDITS)))
        (asserts! (>= (- (get total-credits balance) (get locked-credits balance)) amount) ERR-INSUFFICIENT-CREDITS)
        
        (map-set energy-credit-balances { owner: owner, credit-type: credit-type }
            (merge balance {
                locked-credits: (+ (get locked-credits balance) amount)
            }))
        (ok true)))

(define-private (update-market-statistics (volume uint) (price uint))
    (let (
        (current-period (/ block-height u144)) ;; Daily periods
        (current-stats (map-get? market-statistics { period: current-period }))
    )
        (match current-stats
            stats (map-set market-statistics { period: current-period }
                (merge stats {
                    total-volume-traded: (+ (get total-volume-traded stats) volume),
                    average-price: (/ (+ (* (get average-price stats) (get completed-trades stats)) price) 
                                     (+ (get completed-trades stats) u1)),
                    highest-price: (if (> price (get highest-price stats)) price (get highest-price stats)),
                    lowest-price: (if (< price (get lowest-price stats)) price (get lowest-price stats)),
                    completed-trades: (+ (get completed-trades stats) u1)
                }))
            ;; Create new stats record
            (map-set market-statistics { period: current-period } {
                total-volume-traded: volume,
                average-price: price,
                highest-price: price,
                lowest-price: price,
                active-orders: u0,
                completed-trades: u1,
                market-makers: u0,
                liquidity-index: u100
            }))))

;; ===================================
;; READ-ONLY FUNCTIONS
;; ===================================

(define-read-only (get-energy-production-record (record-id uint))
    (map-get? energy-production-records record-id))

(define-read-only (get-user-credit-balance (owner principal) (credit-type uint))
    (default-to u0 
        (get total-credits (map-get? energy-credit-balances { owner: owner, credit-type: credit-type }))))

(define-read-only (get-credit-distribution (transaction-id uint))
    (map-get? credit-distributions transaction-id))

(define-read-only (get-trading-order (order-id uint))
    (map-get? credit-trading-orders order-id))

(define-read-only (get-grid-transaction (transaction-id uint))
    (map-get? grid-transactions transaction-id))

(define-read-only (get-oracle-source (oracle principal))
    (map-get? oracle-sources oracle))

(define-read-only (get-conservation-record (member principal) (period uint))
    (map-get? conservation-records { member: member, period: period }))

(define-read-only (get-market-statistics (period uint))
    (map-get? market-statistics { period: period }))

(define-read-only (get-total-energy-produced)
    (var-get total-energy-produced))

(define-read-only (get-total-credits-issued)
    (var-get total-credits-issued))

(define-read-only (get-credit-exchange-rate)
    (var-get credit-exchange-rate))

(define-read-only (is-trading-enabled)
    (var-get trading-enabled))

;; ===================================
;; ADMINISTRATIVE FUNCTIONS
;; ===================================

(define-public (update-credit-exchange-rate (new-rate uint))
    (begin
        (asserts! (is-contract-owner tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (> new-rate u0) ERR-INVALID-RATE)
        (var-set credit-exchange-rate new-rate)
        (ok true)))

(define-public (toggle-trading (enabled bool))
    (begin
        (asserts! (is-contract-owner tx-sender) ERR-NOT-AUTHORIZED)
        (var-set trading-enabled enabled)
        (ok true)))

(define-public (update-credit-expiry-period (new-period uint))
    (begin
        (asserts! (is-contract-owner tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (> new-period u0) ERR-INVALID-PERIOD)
        (var-set credit-expiry-period new-period)
        (ok true)))