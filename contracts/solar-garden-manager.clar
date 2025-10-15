;; Solar Garden Manager Smart Contract
;; Manages community solar installations, ownership shares, investments, and maintenance coordination

;; ===================================
;; CONSTANTS AND ERROR CODES
;; ===================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u1000))
(define-constant ERR-INVALID-AMOUNT (err u1001))
(define-constant ERR-ALREADY-EXISTS (err u1002))
(define-constant ERR-NOT-FOUND (err u1003))
(define-constant ERR-INSUFFICIENT-FUNDS (err u1004))
(define-constant ERR-INVALID-SHARE (err u1005))
(define-constant ERR-MAINTENANCE-NOT-DUE (err u1006))
(define-constant ERR-INVALID-STATUS (err u1007))
(define-constant ERR-UNAUTHORIZED-MAINTAINER (err u1008))

;; ===================================
;; DATA VARIABLES
;; ===================================

(define-data-var next-solar-installation-id uint u1)
(define-data-var next-investment-round-id uint u1)
(define-data-var next-maintenance-task-id uint u1)
(define-data-var total-community-investment uint u0)
(define-data-var platform-fee-percentage uint u250) ;; 2.5%

;; ===================================
;; DATA MAPS
;; ===================================

;; Solar Installation Registry
(define-map solar-installations uint {
    installation-id: uint,
    location-name: (string-ascii 100),
    capacity-watts: uint,
    installation-date: uint,
    installation-cost: uint,
    current-status: (string-ascii 20), ;; "active", "maintenance", "offline", "decommissioned"
    total-ownership-shares: uint,
    maintenance-provider: (optional principal),
    annual-production-target: uint,
    actual-annual-production: uint,
    efficiency-rating: uint,
    warranty-expiry: uint,
    insurance-policy: (string-ascii 50),
    created-by: principal,
    created-at: uint
})

;; Community Investment Tracking
(define-map investment-rounds uint {
    round-id: uint,
    installation-id: uint,
    target-amount: uint,
    raised-amount: uint,
    investor-count: uint,
    round-status: (string-ascii 20), ;; "active", "completed", "cancelled", "refunded"
    start-date: uint,
    end-date: uint,
    minimum-investment: uint,
    maximum-investment: uint,
    incentive-percentage: uint, ;; Additional incentive for early investors
    created-by: principal
})

;; Individual Investment Records
(define-map community-investments { investor: principal, round-id: uint } {
    investment-amount: uint,
    ownership-shares: uint,
    investment-date: uint,
    incentive-bonus: uint,
    status: (string-ascii 20) ;; "active", "transferred", "refunded"
})

;; Ownership Share Registry
(define-map ownership-shares { owner: principal, installation-id: uint } {
    total-shares: uint,
    purchase-price: uint,
    acquisition-date: uint,
    last-dividend-claim: uint,
    transfer-restrictions: bool,
    voting-weight: uint
})

;; Maintenance Task Management
(define-map maintenance-tasks uint {
    task-id: uint,
    installation-id: uint,
    task-type: (string-ascii 50), ;; "routine", "repair", "inspection", "upgrade"
    description: (string-ascii 200),
    scheduled-date: uint,
    completion-date: (optional uint),
    assigned-provider: principal,
    estimated-cost: uint,
    actual-cost: (optional uint),
    status: (string-ascii 20), ;; "scheduled", "in-progress", "completed", "cancelled"
    priority-level: uint, ;; 1-5, 5 being highest priority
    community-approved: bool,
    approval-votes: uint,
    created-at: uint
})

;; Service Provider Registry
(define-map service-providers principal {
    provider-name: (string-ascii 100),
    specializations: (list 10 (string-ascii 50)),
    certification-level: (string-ascii 30),
    hourly-rate: uint,
    availability-status: (string-ascii 20),
    community-rating: uint,
    completed-tasks: uint,
    total-earned: uint,
    contact-info: (string-ascii 100),
    registration-date: uint,
    verified-status: bool
})

;; Performance Analytics
(define-map installation-performance { installation-id: uint, period: uint } {
    energy-produced: uint, ;; in kWh
    energy-target: uint,
    efficiency-percentage: uint,
    downtime-hours: uint,
    maintenance-cost: uint,
    revenue-generated: uint,
    carbon-offset: uint,
    period-start: uint,
    period-end: uint
})

;; Community Member Profiles
(define-map community-members principal {
    member-since: uint,
    total-invested: uint,
    total-ownership-shares: uint,
    installations-invested: (list 20 uint),
    governance-participation: uint,
    maintenance-volunteer-hours: uint,
    referral-count: uint,
    sustainability-score: uint,
    preferred-communication: (string-ascii 20),
    privacy-settings: uint
})

;; Investment Statistics
(define-map investment-statistics { installation-id: uint } {
    total-raised: uint,
    investor-count: uint,
    average-investment: uint,
    completion-percentage: uint,
    time-to-completion: (optional uint),
    return-on-investment: uint,
    dividend-payments-made: uint,
    last-dividend-date: (optional uint)
})

;; ===================================
;; AUTHORIZATION FUNCTIONS
;; ===================================

(define-private (is-contract-owner (user principal))
    (is-eq user CONTRACT-OWNER))

(define-private (is-installation-owner (user principal) (installation-id uint))
    (match (map-get? solar-installations installation-id)
        installation (is-eq user (get created-by installation))
        false))

(define-private (has-ownership-share (user principal) (installation-id uint))
    (is-some (map-get? ownership-shares { owner: user, installation-id: installation-id })))

(define-private (is-authorized-maintainer (user principal))
    (is-some (map-get? service-providers user)))

;; ===================================
;; SOLAR INSTALLATION FUNCTIONS
;; ===================================

(define-public (create-solar-installation 
    (location-name (string-ascii 100))
    (capacity-watts uint)
    (installation-cost uint)
    (annual-production-target uint)
    (warranty-expiry uint)
    (insurance-policy (string-ascii 50)))
    (let ((installation-id (var-get next-solar-installation-id)))
        (asserts! (> capacity-watts u0) ERR-INVALID-AMOUNT)
        (asserts! (> installation-cost u0) ERR-INVALID-AMOUNT)
        
        ;; Create solar installation record
        (map-set solar-installations installation-id {
            installation-id: installation-id,
            location-name: location-name,
            capacity-watts: capacity-watts,
            installation-date: block-height,
            installation-cost: installation-cost,
            current-status: "active",
            total-ownership-shares: u0,
            maintenance-provider: none,
            annual-production-target: annual-production-target,
            actual-annual-production: u0,
            efficiency-rating: u100,
            warranty-expiry: warranty-expiry,
            insurance-policy: insurance-policy,
            created-by: tx-sender,
            created-at: block-height
        })
        
        ;; Initialize investment statistics
        (map-set investment-statistics { installation-id: installation-id } {
            total-raised: u0,
            investor-count: u0,
            average-investment: u0,
            completion-percentage: u0,
            time-to-completion: none,
            return-on-investment: u0,
            dividend-payments-made: u0,
            last-dividend-date: none
        })
        
        (var-set next-solar-installation-id (+ installation-id u1))
        (ok installation-id)))

(define-public (update-installation-status (installation-id uint) (new-status (string-ascii 20)))
    (let ((installation (unwrap! (map-get? solar-installations installation-id) ERR-NOT-FOUND)))
        (asserts! (or (is-installation-owner tx-sender installation-id) 
                      (is-contract-owner tx-sender)) ERR-NOT-AUTHORIZED)
        
        (map-set solar-installations installation-id
            (merge installation { current-status: new-status }))
        (ok true)))

(define-public (update-production-data (installation-id uint) (actual-production uint))
    (let ((installation (unwrap! (map-get? solar-installations installation-id) ERR-NOT-FOUND)))
        (asserts! (or (is-installation-owner tx-sender installation-id) 
                      (is-authorized-maintainer tx-sender)) ERR-NOT-AUTHORIZED)
        
        (map-set solar-installations installation-id
            (merge installation { 
                actual-annual-production: actual-production,
                efficiency-rating: (/ (* actual-production u100) (get annual-production-target installation))
            }))
        (ok true)))

;; ===================================
;; INVESTMENT MANAGEMENT FUNCTIONS
;; ===================================

(define-public (create-investment-round
    (installation-id uint)
    (target-amount uint)
    (duration-blocks uint)
    (minimum-investment uint)
    (maximum-investment uint)
    (incentive-percentage uint))
    (let ((round-id (var-get next-investment-round-id)))
        (asserts! (is-some (map-get? solar-installations installation-id)) ERR-NOT-FOUND)
        (asserts! (> target-amount u0) ERR-INVALID-AMOUNT)
        (asserts! (> duration-blocks u0) ERR-INVALID-AMOUNT)
        
        ;; Create investment round
        (map-set investment-rounds round-id {
            round-id: round-id,
            installation-id: installation-id,
            target-amount: target-amount,
            raised-amount: u0,
            investor-count: u0,
            round-status: "active",
            start-date: block-height,
            end-date: (+ block-height duration-blocks),
            minimum-investment: minimum-investment,
            maximum-investment: maximum-investment,
            incentive-percentage: incentive-percentage,
            created-by: tx-sender
        })
        
        (var-set next-investment-round-id (+ round-id u1))
        (ok round-id)))

(define-public (invest-in-solar-garden (round-id uint) (investment-amount uint))
    (let (
        (round (unwrap! (map-get? investment-rounds round-id) ERR-NOT-FOUND))
        (installation-id (get installation-id round))
        (current-investment (default-to u0 
            (get investment-amount (map-get? community-investments { investor: tx-sender, round-id: round-id }))))
    )
        (asserts! (is-eq (get round-status round) "active") ERR-INVALID-STATUS)
        (asserts! (<= block-height (get end-date round)) ERR-INVALID-STATUS)
        (asserts! (>= investment-amount (get minimum-investment round)) ERR-INVALID-AMOUNT)
        (asserts! (<= (+ current-investment investment-amount) (get maximum-investment round)) ERR-INVALID-AMOUNT)
        (asserts! (<= (+ (get raised-amount round) investment-amount) (get target-amount round)) ERR-INVALID-AMOUNT)
        
        ;; Calculate ownership shares (simplified: 1 share per STX invested)
        (let ((new-ownership-shares investment-amount)
              (incentive-bonus (/ (* investment-amount (get incentive-percentage round)) u10000)))
            
            ;; Record investment
            (map-set community-investments { investor: tx-sender, round-id: round-id } {
                investment-amount: (+ current-investment investment-amount),
                ownership-shares: (+ (default-to u0 
                    (get ownership-shares (map-get? community-investments { investor: tx-sender, round-id: round-id })))
                    new-ownership-shares),
                investment-date: block-height,
                incentive-bonus: (+ (default-to u0 
                    (get incentive-bonus (map-get? community-investments { investor: tx-sender, round-id: round-id })))
                    incentive-bonus),
                status: "active"
            })
            
            ;; Update ownership shares
            (let ((current-shares (default-to u0 
                    (get total-shares (map-get? ownership-shares { owner: tx-sender, installation-id: installation-id })))))
                (map-set ownership-shares { owner: tx-sender, installation-id: installation-id } {
                    total-shares: (+ current-shares new-ownership-shares),
                    purchase-price: (+ (default-to u0 
                        (get purchase-price (map-get? ownership-shares { owner: tx-sender, installation-id: installation-id })))
                        investment-amount),
                    acquisition-date: block-height,
                    last-dividend-claim: u0,
                    transfer-restrictions: false,
                    voting-weight: (+ current-shares new-ownership-shares)
                }))
            
            ;; Update investment round
            (map-set investment-rounds round-id
                (merge round {
                    raised-amount: (+ (get raised-amount round) investment-amount),
                    investor-count: (if (is-eq current-investment u0)
                        (+ (get investor-count round) u1)
                        (get investor-count round))
                }))
            
            ;; Update community member profile
            (update-community-member-stats tx-sender investment-amount installation-id)
            
            ;; Update total community investment
            (var-set total-community-investment (+ (var-get total-community-investment) investment-amount))
            
            (ok new-ownership-shares))))

;; ===================================
;; MAINTENANCE COORDINATION FUNCTIONS
;; ===================================

(define-public (schedule-maintenance-task
    (installation-id uint)
    (task-type (string-ascii 50))
    (description (string-ascii 200))
    (scheduled-date uint)
    (assigned-provider principal)
    (estimated-cost uint)
    (priority-level uint))
    (let ((task-id (var-get next-maintenance-task-id)))
        (asserts! (is-some (map-get? solar-installations installation-id)) ERR-NOT-FOUND)
        (asserts! (is-some (map-get? service-providers assigned-provider)) ERR-UNAUTHORIZED-MAINTAINER)
        (asserts! (or (has-ownership-share tx-sender installation-id) 
                      (is-installation-owner tx-sender installation-id)) ERR-NOT-AUTHORIZED)
        (asserts! (and (<= priority-level u5) (>= priority-level u1)) ERR-INVALID-AMOUNT)
        
        ;; Create maintenance task
        (map-set maintenance-tasks task-id {
            task-id: task-id,
            installation-id: installation-id,
            task-type: task-type,
            description: description,
            scheduled-date: scheduled-date,
            completion-date: none,
            assigned-provider: assigned-provider,
            estimated-cost: estimated-cost,
            actual-cost: none,
            status: "scheduled",
            priority-level: priority-level,
            community-approved: false,
            approval-votes: u0,
            created-at: block-height
        })
        
        (var-set next-maintenance-task-id (+ task-id u1))
        (ok task-id)))

(define-public (approve-maintenance-task (task-id uint))
    (let ((task (unwrap! (map-get? maintenance-tasks task-id) ERR-NOT-FOUND)))
        (asserts! (has-ownership-share tx-sender (get installation-id task)) ERR-NOT-AUTHORIZED)
        
        ;; Update approval votes (simplified voting mechanism)
        (map-set maintenance-tasks task-id
            (merge task { 
                approval-votes: (+ (get approval-votes task) u1),
                community-approved: (>= (+ (get approval-votes task) u1) u3) ;; Requires 3+ votes
            }))
        (ok true)))

(define-public (complete-maintenance-task (task-id uint) (actual-cost uint))
    (let ((task (unwrap! (map-get? maintenance-tasks task-id) ERR-NOT-FOUND)))
        (asserts! (is-eq tx-sender (get assigned-provider task)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status task) "scheduled") ERR-INVALID-STATUS)
        
        ;; Update task completion
        (map-set maintenance-tasks task-id
            (merge task {
                completion-date: (some block-height),
                actual-cost: (some actual-cost),
                status: "completed"
            }))
        
        ;; Update service provider stats
        (update-service-provider-stats (get assigned-provider task) actual-cost)
        (ok true)))

;; ===================================
;; SERVICE PROVIDER FUNCTIONS
;; ===================================

(define-public (register-service-provider
    (provider-name (string-ascii 100))
    (specializations (list 10 (string-ascii 50)))
    (certification-level (string-ascii 30))
    (hourly-rate uint)
    (contact-info (string-ascii 100)))
    (begin
        (asserts! (> hourly-rate u0) ERR-INVALID-AMOUNT)
        (asserts! (is-none (map-get? service-providers tx-sender)) ERR-ALREADY-EXISTS)
        
        (map-set service-providers tx-sender {
            provider-name: provider-name,
            specializations: specializations,
            certification-level: certification-level,
            hourly-rate: hourly-rate,
            availability-status: "available",
            community-rating: u0,
            completed-tasks: u0,
            total-earned: u0,
            contact-info: contact-info,
            registration-date: block-height,
            verified-status: false
        })
        (ok true)))

(define-public (verify-service-provider (provider principal))
    (let ((provider-data (unwrap! (map-get? service-providers provider) ERR-NOT-FOUND)))
        (asserts! (is-contract-owner tx-sender) ERR-NOT-AUTHORIZED)
        
        (map-set service-providers provider
            (merge provider-data { verified-status: true }))
        (ok true)))

;; ===================================
;; PERFORMANCE ANALYTICS FUNCTIONS
;; ===================================

(define-public (record-performance-data
    (installation-id uint)
    (period uint)
    (energy-produced uint)
    (downtime-hours uint)
    (maintenance-cost uint)
    (revenue-generated uint)
    (carbon-offset uint))
    (let ((installation (unwrap! (map-get? solar-installations installation-id) ERR-NOT-FOUND)))
        (asserts! (or (is-installation-owner tx-sender installation-id) 
                      (is-authorized-maintainer tx-sender)) ERR-NOT-AUTHORIZED)
        
        (map-set installation-performance { installation-id: installation-id, period: period } {
            energy-produced: energy-produced,
            energy-target: (get annual-production-target installation),
            efficiency-percentage: (/ (* energy-produced u100) (get annual-production-target installation)),
            downtime-hours: downtime-hours,
            maintenance-cost: maintenance-cost,
            revenue-generated: revenue-generated,
            carbon-offset: carbon-offset,
            period-start: (- period u8760), ;; Assuming hourly periods, roughly 1 year
            period-end: period
        })
        (ok true)))

;; ===================================
;; HELPER FUNCTIONS
;; ===================================

(define-private (update-community-member-stats (member principal) (investment-amount uint) (installation-id uint))
    (let ((current-stats (map-get? community-members member)))
        (match current-stats
            stats (map-set community-members member
                (merge stats {
                    total-invested: (+ (get total-invested stats) investment-amount),
                    installations-invested: (unwrap-panic (as-max-len? 
                        (append (get installations-invested stats) installation-id) u20))
                }))
            ;; Create new member profile
            (map-set community-members member {
                member-since: block-height,
                total-invested: investment-amount,
                total-ownership-shares: u0,
                installations-invested: (list installation-id),
                governance-participation: u0,
                maintenance-volunteer-hours: u0,
                referral-count: u0,
                sustainability-score: u100,
                preferred-communication: "email",
                privacy-settings: u1
            }))))

(define-private (update-service-provider-stats (provider principal) (earnings uint))
    (let ((provider-data (unwrap-panic (map-get? service-providers provider))))
        (map-set service-providers provider
            (merge provider-data {
                completed-tasks: (+ (get completed-tasks provider-data) u1),
                total-earned: (+ (get total-earned provider-data) earnings)
            }))))

;; ===================================
;; READ-ONLY FUNCTIONS
;; ===================================

(define-read-only (get-solar-installation (installation-id uint))
    (map-get? solar-installations installation-id))

(define-read-only (get-investment-round (round-id uint))
    (map-get? investment-rounds round-id))

(define-read-only (get-community-investment (investor principal) (round-id uint))
    (map-get? community-investments { investor: investor, round-id: round-id }))

(define-read-only (get-ownership-shares (owner principal) (installation-id uint))
    (map-get? ownership-shares { owner: owner, installation-id: installation-id }))

(define-read-only (get-maintenance-task (task-id uint))
    (map-get? maintenance-tasks task-id))

(define-read-only (get-service-provider (provider principal))
    (map-get? service-providers provider))

(define-read-only (get-installation-performance (installation-id uint) (period uint))
    (map-get? installation-performance { installation-id: installation-id, period: period }))

(define-read-only (get-community-member (member principal))
    (map-get? community-members member))

(define-read-only (get-investment-statistics (installation-id uint))
    (map-get? investment-statistics { installation-id: installation-id }))

(define-read-only (get-total-community-investment)
    (var-get total-community-investment))

(define-read-only (get-platform-fee-percentage)
    (var-get platform-fee-percentage))

;; ===================================
;; ADMINISTRATIVE FUNCTIONS
;; ===================================

(define-public (update-platform-fee (new-fee-percentage uint))
    (begin
        (asserts! (is-contract-owner tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (<= new-fee-percentage u1000) ERR-INVALID-AMOUNT) ;; Max 10%
        (var-set platform-fee-percentage new-fee-percentage)
        (ok true)))