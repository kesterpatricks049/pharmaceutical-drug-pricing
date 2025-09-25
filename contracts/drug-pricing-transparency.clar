;; Drug Pricing Transparency Smart Contract
;; Transparent pharmaceutical pricing with cost breakdown and insurance coverage verification

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-not-authorized (err u401))
(define-constant err-drug-not-found (err u402))
(define-constant err-invalid-data (err u403))
(define-constant err-manufacturer-not-verified (err u404))
(define-constant err-insurance-not-verified (err u405))
(define-constant err-coverage-denied (err u406))
(define-constant err-price-too-high (err u407))
(define-constant err-invalid-amount (err u408))
(define-constant err-already-exists (err u409))

;; Data Variables
(define-data-var drug-counter uint u0)
(define-data-var manufacturer-counter uint u0)
(define-data-var insurance-counter uint u0)
(define-data-var platform-admin principal contract-owner)
(define-data-var price-increase-threshold uint u2000) ;; 20% increase threshold

;; Drug Categories
(define-constant PRESCRIPTION u1)
(define-constant OVER-COUNTER u2)
(define-constant GENERIC u3)
(define-constant BRAND-NAME u4)
(define-constant SPECIALTY u5)

;; Data Maps
(define-map drugs
    uint
    {
        drug-id: uint,
        name: (string-ascii 100),
        generic-name: (string-ascii 100),
        manufacturer: principal,
        category: uint,
        ndc-number: (string-ascii 20),
        current-price: uint, ;; in cents
        cost-breakdown: {
            rd-cost: uint,
            manufacturing-cost: uint,
            marketing-cost: uint,
            distribution-cost: uint,
            regulatory-cost: uint,
            profit-margin: uint
        },
        registration-date: uint,
        last-price-update: uint,
        is-active: bool
    }
)

(define-map manufacturers
    principal
    {
        manufacturer-id: uint,
        name: (string-ascii 100),
        license-number: (string-ascii 50),
        registration-date: uint,
        is-verified: bool,
        compliance-score: uint,
        total-drugs: uint
    }
)

(define-map insurance-providers
    principal
    {
        provider-id: uint,
        name: (string-ascii 100),
        provider-type: (string-ascii 30),
        coverage-network: (string-ascii 50),
        is-verified: bool,
        registration-date: uint
    }
)

(define-map drug-coverage
    { drug-id: uint, provider: principal }
    {
        is-covered: bool,
        copay-amount: uint,
        deductible: uint,
        coverage-percentage: uint,
        prior-auth-required: bool,
        formulary-tier: uint
    }
)

(define-map price-history
    { drug-id: uint, timestamp: uint }
    {
        old-price: uint,
        new-price: uint,
        price-change-percentage: uint,
        reason: (string-ascii 100),
        updated-by: principal
    }
)

(define-map patient-assistance
    { drug-id: uint, patient: principal }
    {
        assistance-type: (string-ascii 50),
        discount-percentage: uint,
        max-assistance: uint,
        eligibility-verified: bool,
        expiry-date: uint
    }
)

(define-map compliance-reports
    uint
    {
        report-id: uint,
        manufacturer: principal,
        reporting-period: (string-ascii 20),
        total-drugs: uint,
        price-increases: uint,
        compliance-violations: uint,
        report-date: uint
    }
)

;; Authorization Functions
(define-private (is-platform-admin)
    (is-eq tx-sender (var-get platform-admin))
)

(define-private (is-verified-manufacturer)
    (match (map-get? manufacturers tx-sender)
        manufacturer-data (get is-verified manufacturer-data)
        false
    )
)

(define-private (is-verified-insurance)
    (match (map-get? insurance-providers tx-sender)
        provider-data (get is-verified provider-data)
        false
    )
)

;; Utility Functions
(define-private (calculate-price-change-percentage (old-price uint) (new-price uint))
    (if (> old-price u0)
        (/ (* (if (>= new-price old-price)
                  (- new-price old-price)
                  (- old-price new-price)
              ) u10000) old-price)
        u0
    )
)

(define-private (is-significant-price-increase (old-price uint) (new-price uint))
    (if (> old-price u0)
        (>= (/ (* (- new-price old-price) u10000) old-price) (var-get price-increase-threshold))
        false
    )
)

(define-private (calculate-total-cost (breakdown {rd-cost: uint, manufacturing-cost: uint, marketing-cost: uint, distribution-cost: uint, regulatory-cost: uint, profit-margin: uint}))
    (+ (+ (+ (get rd-cost breakdown) (get manufacturing-cost breakdown)) 
          (+ (get marketing-cost breakdown) (get distribution-cost breakdown)))
       (+ (get regulatory-cost breakdown) (get profit-margin breakdown)))
)

;; Public Functions

;; Register a pharmaceutical manufacturer
(define-public (register-manufacturer
    (name (string-ascii 100))
    (license-number (string-ascii 50))
)
    (let (
        (manufacturer-id (+ (var-get manufacturer-counter) u1))
    )
        (asserts! (is-none (map-get? manufacturers tx-sender)) err-already-exists)
        
        (map-set manufacturers tx-sender {
            manufacturer-id: manufacturer-id,
            name: name,
            license-number: license-number,
            registration-date: stacks-block-height,
            is-verified: false,
            compliance-score: u100,
            total-drugs: u0
        })
        
        (var-set manufacturer-counter manufacturer-id)
        (ok manufacturer-id)
    )
)

;; Register a drug with pricing information
(define-public (register-drug
    (name (string-ascii 100))
    (generic-name (string-ascii 100))
    (category uint)
    (ndc-number (string-ascii 20))
    (price uint)
    (rd-cost uint)
    (manufacturing-cost uint)
    (marketing-cost uint)
    (distribution-cost uint)
    (regulatory-cost uint)
    (profit-margin uint)
)
    (let (
        (drug-id (+ (var-get drug-counter) u1))
        (cost-breakdown {
            rd-cost: rd-cost,
            manufacturing-cost: manufacturing-cost,
            marketing-cost: marketing-cost,
            distribution-cost: distribution-cost,
            regulatory-cost: regulatory-cost,
            profit-margin: profit-margin
        })
        (manufacturer-data (unwrap! (map-get? manufacturers tx-sender) err-manufacturer-not-verified))
    )
        (asserts! (get is-verified manufacturer-data) err-manufacturer-not-verified)
        (asserts! (> price u0) err-invalid-amount)
        (asserts! (<= category u5) err-invalid-data)
        
        (map-set drugs drug-id {
            drug-id: drug-id,
            name: name,
            generic-name: generic-name,
            manufacturer: tx-sender,
            category: category,
            ndc-number: ndc-number,
            current-price: price,
            cost-breakdown: cost-breakdown,
            registration-date: stacks-block-height,
            last-price-update: stacks-block-height,
            is-active: true
        })
        
        ;; Update manufacturer drug count
        (map-set manufacturers tx-sender
            (merge manufacturer-data {
                total-drugs: (+ (get total-drugs manufacturer-data) u1)
            })
        )
        
        (var-set drug-counter drug-id)
        (ok drug-id)
    )
)

;; Update drug pricing
(define-public (update-drug-price
    (drug-id uint)
    (new-price uint)
    (reason (string-ascii 100))
)
    (let (
        (drug-data (unwrap! (map-get? drugs drug-id) err-drug-not-found))
        (old-price (get current-price drug-data))
        (price-change (calculate-price-change-percentage old-price new-price))
    )
        (asserts! (is-eq (get manufacturer drug-data) tx-sender) err-not-authorized)
        (asserts! (> new-price u0) err-invalid-amount)
        
        ;; Record price history
        (map-set price-history { drug-id: drug-id, timestamp: stacks-block-height } {
            old-price: old-price,
            new-price: new-price,
            price-change-percentage: price-change,
            reason: reason,
            updated-by: tx-sender
        })
        
        ;; Update drug price
        (map-set drugs drug-id
            (merge drug-data {
                current-price: new-price,
                last-price-update: stacks-block-height
            })
        )
        
        ;; Check for significant price increases
        (begin
            (if (is-significant-price-increase old-price new-price)
                (begin (print {event: "significant-price-increase", drug-id: drug-id, increase: price-change}) true)
                true
            )
        )
        
        (ok new-price)
    )
)

;; Register insurance provider
(define-public (register-insurance-provider
    (name (string-ascii 100))
    (provider-type (string-ascii 30))
    (coverage-network (string-ascii 50))
)
    (let (
        (provider-id (+ (var-get insurance-counter) u1))
    )
        (asserts! (is-none (map-get? insurance-providers tx-sender)) err-already-exists)
        
        (map-set insurance-providers tx-sender {
            provider-id: provider-id,
            name: name,
            provider-type: provider-type,
            coverage-network: coverage-network,
            is-verified: false,
            registration-date: stacks-block-height
        })
        
        (var-set insurance-counter provider-id)
        (ok provider-id)
    )
)

;; Set drug coverage information
(define-public (set-drug-coverage
    (drug-id uint)
    (is-covered bool)
    (copay-amount uint)
    (deductible uint)
    (coverage-percentage uint)
    (prior-auth-required bool)
    (formulary-tier uint)
)
    (let (
        (drug-data (unwrap! (map-get? drugs drug-id) err-drug-not-found))
        (provider-data (unwrap! (map-get? insurance-providers tx-sender) err-insurance-not-verified))
    )
        (asserts! (get is-verified provider-data) err-insurance-not-verified)
        (asserts! (<= coverage-percentage u100) err-invalid-data)
        (asserts! (<= formulary-tier u4) err-invalid-data)
        
        (map-set drug-coverage { drug-id: drug-id, provider: tx-sender } {
            is-covered: is-covered,
            copay-amount: copay-amount,
            deductible: deductible,
            coverage-percentage: coverage-percentage,
            prior-auth-required: prior-auth-required,
            formulary-tier: formulary-tier
        })
        
        (ok true)
    )
)

;; Verify insurance coverage for a patient
(define-public (verify-coverage (drug-id uint) (provider principal))
    (let (
        (coverage-data (map-get? drug-coverage { drug-id: drug-id, provider: provider }))
        (drug-data (unwrap! (map-get? drugs drug-id) err-drug-not-found))
    )
        (match coverage-data
            coverage
            (if (get is-covered coverage)
                (ok {
                    covered: true,
                    copay: (get copay-amount coverage),
                    deductible: (get deductible coverage),
                    coverage-percent: (get coverage-percentage coverage),
                    out-of-pocket: (/ (* (get current-price drug-data) 
                                        (- u100 (get coverage-percentage coverage))) u100),
                    prior-auth: (get prior-auth-required coverage)
                })
                (ok { covered: false, copay: u0, deductible: u0, coverage-percent: u0, out-of-pocket: (get current-price drug-data), prior-auth: false })
            )
            (ok { covered: false, copay: u0, deductible: u0, coverage-percent: u0, out-of-pocket: (get current-price drug-data), prior-auth: false })
        )
    )
)

;; Admin function to verify manufacturers
(define-public (verify-manufacturer (manufacturer principal))
    (let (
        (manufacturer-data (unwrap! (map-get? manufacturers manufacturer) err-manufacturer-not-verified))
    )
        (asserts! (is-platform-admin) err-not-authorized)
        
        (map-set manufacturers manufacturer
            (merge manufacturer-data { is-verified: true })
        )
        
        (ok true)
    )
)

;; Admin function to verify insurance providers
(define-public (verify-insurance-provider (provider principal))
    (let (
        (provider-data (unwrap! (map-get? insurance-providers provider) err-insurance-not-verified))
    )
        (asserts! (is-platform-admin) err-not-authorized)
        
        (map-set insurance-providers provider
            (merge provider-data { is-verified: true })
        )
        
        (ok true)
    )
)

;; Read-only Functions

;; Get drug information
(define-read-only (get-drug-info (drug-id uint))
    (map-get? drugs drug-id)
)

;; Get drug cost breakdown
(define-read-only (get-cost-breakdown (drug-id uint))
    (match (map-get? drugs drug-id)
        drug-data (some (get cost-breakdown drug-data))
        none
    )
)

;; Get insurance coverage
(define-read-only (get-coverage-info (drug-id uint) (provider principal))
    (map-get? drug-coverage { drug-id: drug-id, provider: provider })
)

;; Get price history
(define-read-only (get-price-history (drug-id uint) (timestamp uint))
    (map-get? price-history { drug-id: drug-id, timestamp: timestamp })
)

;; Get manufacturer information
(define-read-only (get-manufacturer-info (manufacturer principal))
    (map-get? manufacturers manufacturer)
)

;; Get insurance provider information
(define-read-only (get-insurance-provider-info (provider principal))
    (map-get? insurance-providers provider)
)

;; Calculate patient cost with insurance
(define-read-only (calculate-patient-cost (drug-id uint) (provider principal))
    (match (map-get? drugs drug-id)
        drug-data
        (match (map-get? drug-coverage { drug-id: drug-id, provider: provider })
            coverage-data
            (if (get is-covered coverage-data)
                (some {
                    base-price: (get current-price drug-data),
                    copay: (get copay-amount coverage-data),
                    insurance-covered: (/ (* (get current-price drug-data) (get coverage-percentage coverage-data)) u100),
                    patient-pays: (+ (get copay-amount coverage-data) 
                                   (/ (* (get current-price drug-data) (- u100 (get coverage-percentage coverage-data))) u100))
                })
                none
            )
            none
        )
        none
    )
)

;; Get platform statistics
(define-read-only (get-platform-stats)
    {
        total-drugs: (var-get drug-counter),
        total-manufacturers: (var-get manufacturer-counter),
        total-insurance-providers: (var-get insurance-counter),
        platform-admin: (var-get platform-admin)
    }
)

;; title: drug-pricing-transparency
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

