;; SOAR - Supply-chain Optimization for Atmospheric Responsibility
;; Clarity Version 2 | Epoch 2.1
;; A blockchain platform for carbon footprint tracking, credit allocation,
;; and predictive emissions modeling across supply chains.

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-THRESHOLD-NOT-MET (err u104))
(define-constant ERR-INSUFFICIENT-CREDITS (err u105))

;; Emissions threshold in kg CO2e - triggers auto-offset purchase
(define-constant EMISSIONS-THRESHOLD u1000)

;; ============================================================
;; DATA MAPS & VARS
;; ============================================================

;; Registry of suppliers on the platform
(define-map suppliers
  { supplier-id: principal }
  {
    name: (string-ascii 64),
    carbon-score: uint,          ;; 0-100, lower is better
    total-emissions: uint,       ;; cumulative kg CO2e
    total-credits: uint,         ;; verified carbon credits held
    active: bool
  }
)

;; Carbon tracking record per product SKU
(define-map sku-carbon-records
  { sku-id: (string-ascii 32), supplier-id: principal }
  {
    emissions-kg: uint,          ;; kg CO2e per unit
    last-updated: uint,          ;; block height of last update
    transport-mode: (string-ascii 16), ;; e.g. "air", "sea", "rail", "road"
    grid-intensity: uint         ;; gCO2/kWh of energy grid used
  }
)

;; Carbon credit marketplace listings
(define-map credit-listings
  { listing-id: uint }
  {
    seller: principal,
    credits-amount: uint,        ;; number of credits (1 credit = 1 tonne CO2e)
    price-per-credit: uint,      ;; in microSTX
    active: bool
  }
)

;; ESG report records per supplier per period
(define-map esg-reports
  { supplier-id: principal, period: uint }
  {
    total-emissions: uint,
    total-offsets: uint,
    net-carbon: int,             ;; can be negative (carbon negative)
    report-hash: (buff 32),      ;; hash of full off-chain report
    verified: bool
  }
)

;; Validator registry for proof-of-sustainability consensus
(define-map validators
  { validator: principal }
  {
    verified-reductions: uint,   ;; total kg CO2e reductions verified
    reward-balance: uint,        ;; accumulated rewards in microSTX
    active: bool
  }
)

;; Auto-offset log: records triggered automatic offset purchases
(define-map auto-offset-log
  { supplier-id: principal, block-height: uint }
  {
    emissions-exceeded: uint,
    credits-purchased: uint,
    cost-ustx: uint
  }
)

(define-data-var listing-nonce uint u0)
(define-data-var total-network-emissions uint u0)
(define-data-var total-network-offsets uint u0)

;; ============================================================
;; PRIVATE HELPERS
;; ============================================================

(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (is-registered-supplier (supplier-id principal))
  (match (map-get? suppliers { supplier-id: supplier-id })
    entry (get active entry)
    false
  )
)

(define-private (is-registered-validator (validator principal))
  (match (map-get? validators { validator: validator })
    entry (get active entry)
    false
  )
)

;; Calculate a simplified carbon intensity score (0-100)
;; Lower emissions and grid intensity = better (lower) score
(define-private (calculate-carbon-score (emissions uint) (grid-intensity uint))
  (let (
    (raw-score (+ (/ emissions u10) (/ grid-intensity u100)))
  )
    (if (> raw-score u100) u100 raw-score)
  )
)

;; ============================================================
;; SUPPLIER MANAGEMENT
;; ============================================================

;; Register a new supplier on the SOAR platform
(define-public (register-supplier (name (string-ascii 64)))
  (begin
    (asserts! (is-none (map-get? suppliers { supplier-id: tx-sender })) ERR-ALREADY-EXISTS)
    (map-set suppliers
      { supplier-id: tx-sender }
      {
        name: name,
        carbon-score: u50,
        total-emissions: u0,
        total-credits: u0,
        active: true
      }
    )
    (ok true)
  )
)

;; Deactivate a supplier (admin only)
(define-public (deactivate-supplier (supplier-id principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (is-registered-supplier supplier-id) ERR-NOT-FOUND)
    (map-set suppliers
      { supplier-id: supplier-id }
      (merge (unwrap-panic (map-get? suppliers { supplier-id: supplier-id }))
             { active: false })
    )
    (ok true)
  )
)

;; ============================================================
;; SKU CARBON TRACKING
;; ============================================================

;; Log or update emissions data for a product SKU
;; IoT/satellite/grid data is submitted off-chain and aggregated here
(define-public (record-sku-emissions
    (sku-id (string-ascii 32))
    (emissions-kg uint)
    (transport-mode (string-ascii 16))
    (grid-intensity uint))
  (let (
    (supplier (unwrap! (map-get? suppliers { supplier-id: tx-sender }) ERR-NOT-FOUND))
    (new-total (+ (get total-emissions supplier) emissions-kg))
    (new-score (calculate-carbon-score emissions-kg grid-intensity))
  )
    (asserts! (get active supplier) ERR-NOT-AUTHORIZED)
    ;; Update SKU record
    (map-set sku-carbon-records
      { sku-id: sku-id, supplier-id: tx-sender }
      {
        emissions-kg: emissions-kg,
        last-updated: block-height,
        transport-mode: transport-mode,
        grid-intensity: grid-intensity
      }
    )
    ;; Update supplier aggregate stats
    (map-set suppliers
      { supplier-id: tx-sender }
      (merge supplier {
        total-emissions: new-total,
        carbon-score: new-score
      })
    )
    ;; Update network total
    (var-set total-network-emissions (+ (var-get total-network-emissions) emissions-kg))
    ;; Trigger auto-offset if threshold exceeded
    (if (>= new-total EMISSIONS-THRESHOLD)
      (auto-purchase-offset tx-sender new-total)
      false
    )
    (ok true)
  )
)

;; ============================================================
;; CARBON CREDIT MARKETPLACE
;; ============================================================

;; List carbon credits for sale
(define-public (list-credits (amount uint) (price-per-credit uint))
  (let (
    (supplier (unwrap! (map-get? suppliers { supplier-id: tx-sender }) ERR-NOT-FOUND))
    (listing-id (+ (var-get listing-nonce) u1))
  )
    (asserts! (get active supplier) ERR-NOT-AUTHORIZED)
    (asserts! (>= (get total-credits supplier) amount) ERR-INSUFFICIENT-CREDITS)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    ;; Deduct credits from seller immediately (escrow model)
    (map-set suppliers
      { supplier-id: tx-sender }
      (merge supplier { total-credits: (- (get total-credits supplier) amount) })
    )
    (map-set credit-listings
      { listing-id: listing-id }
      {
        seller: tx-sender,
        credits-amount: amount,
        price-per-credit: price-per-credit,
        active: true
      }
    )
    (var-set listing-nonce listing-id)
    (ok listing-id)
  )
)

;; Purchase carbon credits from the marketplace
(define-public (purchase-credits (listing-id uint))
  (let (
    (listing (unwrap! (map-get? credit-listings { listing-id: listing-id }) ERR-NOT-FOUND))
    (buyer (unwrap! (map-get? suppliers { supplier-id: tx-sender }) ERR-NOT-FOUND))
    (total-cost (* (get credits-amount listing) (get price-per-credit listing)))
  )
    (asserts! (get active listing) ERR-NOT-FOUND)
    (asserts! (get active buyer) ERR-NOT-AUTHORIZED)
    ;; Transfer STX from buyer to seller
    (try! (stx-transfer? total-cost tx-sender (get seller listing)))
    ;; Credit buyer with purchased credits
    (map-set suppliers
      { supplier-id: tx-sender }
      (merge buyer { total-credits: (+ (get total-credits buyer) (get credits-amount listing)) })
    )
    ;; Mark listing as inactive
    (map-set credit-listings
      { listing-id: listing-id }
      (merge listing { active: false })
    )
    (var-set total-network-offsets (+ (var-get total-network-offsets) (get credits-amount listing)))
    (ok true)
  )
)

;; ============================================================
;; AUTO-OFFSET (SMART CONTRACT TRIGGER)
;; ============================================================

;; Internal: automatically log an offset trigger when threshold is exceeded.
;; In production this would integrate with an oracle and external offset registry.
(define-private (auto-purchase-offset (supplier-id principal) (total-emissions uint))
  (let (
    (credits-needed (/ total-emissions u1000)) ;; 1 credit per tonne CO2e
  )
    (map-set auto-offset-log
      { supplier-id: supplier-id, block-height: block-height }
      {
        emissions-exceeded: total-emissions,
        credits-purchased: credits-needed,
        cost-ustx: u0  ;; placeholder: real integration would deduct STX
      }
    )
  )
)

;; Typed wrapper so callers can use try! without indeterminate err type
(define-private (try-auto-purchase-offset (supplier-id principal) (total-emissions uint))
  (begin
    (auto-purchase-offset supplier-id total-emissions)
  )
)

;; ============================================================
;; ESG REPORTING
;; ============================================================

;; Submit an ESG report for a given reporting period
;; report-hash: keccak/sha256 hash of the full off-chain report document
(define-public (submit-esg-report
    (period uint)
    (total-emissions uint)
    (total-offsets uint)
    (report-hash (buff 32)))
  (let (
    (supplier (unwrap! (map-get? suppliers { supplier-id: tx-sender }) ERR-NOT-FOUND))
    (net (- (to-int total-emissions) (to-int total-offsets)))
  )
    (asserts! (get active supplier) ERR-NOT-AUTHORIZED)
    (map-set esg-reports
      { supplier-id: tx-sender, period: period }
      {
        total-emissions: total-emissions,
        total-offsets: total-offsets,
        net-carbon: net,
        report-hash: report-hash,
        verified: false
      }
    )
    (ok true)
  )
)

;; Validator verifies an ESG report (proof-of-sustainability consensus)
(define-public (verify-esg-report (supplier-id principal) (period uint))
  (let (
    (report (unwrap! (map-get? esg-reports { supplier-id: supplier-id, period: period }) ERR-NOT-FOUND))
    (validator (unwrap! (map-get? validators { validator: tx-sender }) ERR-NOT-AUTHORIZED))
  )
    (asserts! (get active validator) ERR-NOT-AUTHORIZED)
    (asserts! (not (get verified report)) ERR-ALREADY-EXISTS)
    ;; Mark report verified
    (map-set esg-reports
      { supplier-id: supplier-id, period: period }
      (merge report { verified: true })
    )
    ;; Reward validator with reduced-emissions credit
    (map-set validators
      { validator: tx-sender }
      (merge validator {
        verified-reductions: (+ (get verified-reductions validator) (get total-offsets report)),
        reward-balance: (+ (get reward-balance validator) u1000000) ;; 1 STX reward in microSTX
      })
    )
    (ok true)
  )
)

;; ============================================================
;; VALIDATOR MANAGEMENT
;; ============================================================

;; Register a network validator
(define-public (register-validator)
  (begin
    (asserts! (is-none (map-get? validators { validator: tx-sender })) ERR-ALREADY-EXISTS)
    (map-set validators
      { validator: tx-sender }
      {
        verified-reductions: u0,
        reward-balance: u0,
        active: true
      }
    )
    (ok true)
  )
)

;; Validator claims accumulated rewards
(define-public (claim-validator-rewards)
  (let (
    (validator (unwrap! (map-get? validators { validator: tx-sender }) ERR-NOT-FOUND))
    (reward (get reward-balance validator))
  )
    (asserts! (> reward u0) ERR-INVALID-AMOUNT)
    (try! (as-contract (stx-transfer? reward tx-sender tx-sender)))
    (map-set validators
      { validator: tx-sender }
      (merge validator { reward-balance: u0 })
    )
    (ok reward)
  )
)

;; ============================================================
;; ADMIN: AWARD CREDITS
;; ============================================================

;; Contract owner awards verified carbon credits to a supplier
;; (e.g. after off-chain verification of emission reductions)
(define-public (award-credits (supplier-id principal) (amount uint))
  (let (
    (supplier (unwrap! (map-get? suppliers { supplier-id: supplier-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (map-set suppliers
      { supplier-id: supplier-id }
      (merge supplier { total-credits: (+ (get total-credits supplier) amount) })
    )
    (ok true)
  )
)

;; ============================================================
;; READ-ONLY FUNCTIONS
;; ============================================================

(define-read-only (get-supplier (supplier-id principal))
  (map-get? suppliers { supplier-id: supplier-id })
)

(define-read-only (get-sku-record (sku-id (string-ascii 32)) (supplier-id principal))
  (map-get? sku-carbon-records { sku-id: sku-id, supplier-id: supplier-id })
)

(define-read-only (get-credit-listing (listing-id uint))
  (map-get? credit-listings { listing-id: listing-id })
)

(define-read-only (get-esg-report (supplier-id principal) (period uint))
  (map-get? esg-reports { supplier-id: supplier-id, period: period })
)

(define-read-only (get-validator (validator principal))
  (map-get? validators { validator: validator })
)

(define-read-only (get-network-stats)
  {
    total-emissions: (var-get total-network-emissions),
    total-offsets: (var-get total-network-offsets),
    net-emissions: (- (to-int (var-get total-network-emissions))
                      (to-int (var-get total-network-offsets)))
  }
)

(define-read-only (get-latest-listing-id)
  (var-get listing-nonce)
)
