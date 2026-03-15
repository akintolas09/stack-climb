;; StackClimb Data Marketplace
;; Clarity Version: 2
;; Epoch: 2.1
;;
;; A decentralized data marketplace where datasets gain value as they
;; advance through community-driven validator tiers.

;; ============================================================
;; Constants
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)

(define-constant ERR-NOT-AUTHORIZED       (err u100))
(define-constant ERR-DATASET-NOT-FOUND    (err u101))
(define-constant ERR-ALREADY-REGISTERED  (err u102))
(define-constant ERR-INVALID-TIER        (err u103))
(define-constant ERR-INSUFFICIENT-STAKE  (err u104))
(define-constant ERR-ALREADY-VALIDATED   (err u105))
(define-constant ERR-INVALID-PRICE       (err u106))
(define-constant ERR-TRANSFER-FAILED     (err u107))
(define-constant ERR-NOT-VALIDATOR       (err u108))
(define-constant ERR-DATASET-INACTIVE    (err u109))

;; Tier definitions: 1 = raw, 2 = verified, 3 = enriched
(define-constant TIER-RAW      u1)
(define-constant TIER-VERIFIED u2)
(define-constant TIER-ENRICHED u3)

;; Minimum STX stake (in micro-STX) required to register as a validator
(define-constant MIN-VALIDATOR-STAKE u1000000) ;; 1 STX

;; Platform royalty rate in basis points (5%)
(define-constant PLATFORM-ROYALTY-BPS u500)

;; Contributor royalty on secondary validation (2%)
(define-constant CONTRIBUTOR-ROYALTY-BPS u200)

(define-constant BPS-DENOMINATOR u10000)

;; ============================================================
;; Data Variables
;; ============================================================

(define-data-var dataset-nonce uint u0)
(define-data-var validator-nonce uint u0)
(define-data-var platform-treasury uint u0)

;; ============================================================
;; Data Maps
;; ============================================================

;; Core dataset record
(define-map datasets
  { dataset-id: uint }
  {
    owner: principal,
    tier: uint,
    price: uint,               ;; price in micro-STX per access
    validation-score: uint,    ;; 0-100 confidence score
    active: bool,
    created-at: uint,          ;; block height
    validation-count: uint,
    total-earned: uint
  }
)

;; Dataset metadata stored separately (URI to off-chain content)
(define-map dataset-metadata
  { dataset-id: uint }
  {
    name: (string-ascii 128),
    description: (string-ascii 512),
    category: (string-ascii 64),
    data-uri: (string-ascii 256)    ;; IPFS or other content-addressed URI
  }
)

;; Validator node registry
(define-map validators
  { validator: principal }
  {
    validator-id: uint,
    stake: uint,
    reputation: uint,           ;; 0-100
    validations-completed: uint,
    active: bool,
    registered-at: uint
  }
)

;; Track which validators have validated which datasets
(define-map validation-records
  { dataset-id: uint, validator: principal }
  {
    score: uint,                ;; validator's assigned quality score 0-100
    tier-promoted-to: uint,
    validated-at: uint
  }
)

;; Provenance: maps dataset-id to original contributor
(define-map provenance
  { dataset-id: uint }
  { contributor: principal, registered-at: uint }
)

;; Access log: tracks who purchased access to which dataset
(define-map access-grants
  { dataset-id: uint, consumer: principal }
  { granted-at: uint, expires-at: uint }  ;; expires-at u0 = perpetual
)

;; Reputation scores for data providers
(define-map provider-reputation
  { provider: principal }
  { score: uint, datasets-published: uint, total-earned: uint }
)

;; ============================================================
;; Private Helpers
;; ============================================================

(define-private (calculate-royalty (amount uint) (bps uint))
  (/ (* amount bps) BPS-DENOMINATOR)
)

(define-private (average-score (current-score uint) (new-score uint) (count uint))
  (/ (+ (* current-score count) new-score) (+ count u1))
)

(define-private (score-to-tier (score uint))
  (if (>= score u80)
    TIER-ENRICHED
    (if (>= score u50)
      TIER-VERIFIED
      TIER-RAW
    )
  )
)

;; ============================================================
;; Read-Only Functions
;; ============================================================

(define-read-only (get-dataset (dataset-id uint))
  (map-get? datasets { dataset-id: dataset-id })
)

(define-read-only (get-dataset-metadata (dataset-id uint))
  (map-get? dataset-metadata { dataset-id: dataset-id })
)

(define-read-only (get-validator (validator principal))
  (map-get? validators { validator: validator })
)

(define-read-only (get-validation-record (dataset-id uint) (validator principal))
  (map-get? validation-records { dataset-id: dataset-id, validator: validator })
)

(define-read-only (get-provenance (dataset-id uint))
  (map-get? provenance { dataset-id: dataset-id })
)

(define-read-only (has-access (dataset-id uint) (consumer principal))
  (is-some (map-get? access-grants { dataset-id: dataset-id, consumer: consumer }))
)

(define-read-only (get-provider-reputation (provider principal))
  (default-to
    { score: u50, datasets-published: u0, total-earned: u0 }
    (map-get? provider-reputation { provider: provider })
  )
)

(define-read-only (get-dataset-count)
  (var-get dataset-nonce)
)

(define-read-only (get-platform-treasury)
  (var-get platform-treasury)
)

;; ============================================================
;; Dataset Registration
;; ============================================================

;; Register a new dataset on the marketplace
(define-public (register-dataset
  (name (string-ascii 128))
  (description (string-ascii 512))
  (category (string-ascii 64))
  (data-uri (string-ascii 256))
  (price uint)
)
  (let
    (
      (new-id (+ (var-get dataset-nonce) u1))
      (caller tx-sender)
    )
    (asserts! (> price u0) ERR-INVALID-PRICE)

    ;; Store core dataset record
    (map-set datasets
      { dataset-id: new-id }
      {
        owner: caller,
        tier: TIER-RAW,
        price: price,
        validation-score: u0,
        active: true,
        created-at: block-height,
        validation-count: u0,
        total-earned: u0
      }
    )

    ;; Store metadata
    (map-set dataset-metadata
      { dataset-id: new-id }
      {
        name: name,
        description: description,
        category: category,
        data-uri: data-uri
      }
    )

    ;; Record provenance
    (map-set provenance
      { dataset-id: new-id }
      { contributor: caller, registered-at: block-height }
    )

    ;; Update provider reputation record
    (let ((rep (get-provider-reputation caller)))
      (map-set provider-reputation
        { provider: caller }
        (merge rep {
          datasets-published: (+ (get datasets-published rep) u1)
        })
      )
    )

    (var-set dataset-nonce new-id)
    (ok new-id)
  )
)

;; Dataset owner can update the price
(define-public (update-price (dataset-id uint) (new-price uint))
  (let ((dataset (unwrap! (get-dataset dataset-id) ERR-DATASET-NOT-FOUND)))
    (asserts! (is-eq (get owner dataset) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (> new-price u0) ERR-INVALID-PRICE)
    (map-set datasets
      { dataset-id: dataset-id }
      (merge dataset { price: new-price })
    )
    (ok true)
  )
)

;; Dataset owner can deactivate their listing
(define-public (deactivate-dataset (dataset-id uint))
  (let ((dataset (unwrap! (get-dataset dataset-id) ERR-DATASET-NOT-FOUND)))
    (asserts! (is-eq (get owner dataset) tx-sender) ERR-NOT-AUTHORIZED)
    (map-set datasets
      { dataset-id: dataset-id }
      (merge dataset { active: false })
    )
    (ok true)
  )
)

;; ============================================================
;; Validator Management
;; ============================================================

;; Register as a validator by staking STX
(define-public (register-validator)
  (let ((caller tx-sender))
    (asserts! (is-none (get-validator caller)) ERR-ALREADY-REGISTERED)
    (asserts!
      (>= (stx-get-balance caller) MIN-VALIDATOR-STAKE)
      ERR-INSUFFICIENT-STAKE
    )

    ;; Transfer stake to contract
    (try! (stx-transfer? MIN-VALIDATOR-STAKE caller (as-contract tx-sender)))

    (let ((new-vid (+ (var-get validator-nonce) u1)))
      (map-set validators
        { validator: caller }
        {
          validator-id: new-vid,
          stake: MIN-VALIDATOR-STAKE,
          reputation: u50,
          validations-completed: u0,
          active: true,
          registered-at: block-height
        }
      )
      (var-set validator-nonce new-vid)
      (ok new-vid)
    )
  )
)

;; Validator withdraws stake and deregisters
(define-public (deregister-validator)
  (let
    (
      (caller tx-sender)
      (v (unwrap! (get-validator caller) ERR-NOT-VALIDATOR))
    )
    (asserts! (get active v) ERR-NOT-AUTHORIZED)

    ;; Return stake
    (try! (as-contract (stx-transfer? (get stake v) tx-sender caller)))

    (map-set validators
      { validator: caller }
      (merge v { active: false, stake: u0 })
    )
    (ok true)
  )
)

;; ============================================================
;; Data Validation & Tier Climbing
;; ============================================================

;; Active validators submit quality scores for datasets.
;; Score (0-100) drives tier promotion and adaptive pricing.
(define-public (validate-dataset (dataset-id uint) (score uint))
  (let
    (
      (caller tx-sender)
      (dataset (unwrap! (get-dataset dataset-id) ERR-DATASET-NOT-FOUND))
      (v (unwrap! (get-validator caller) ERR-NOT-VALIDATOR))
    )
    (asserts! (get active v) ERR-NOT-VALIDATOR)
    (asserts! (get active dataset) ERR-DATASET-INACTIVE)
    (asserts! (<= score u100) ERR-INVALID-PRICE) ;; score must be 0-100
    (asserts!
      (is-none (get-validation-record dataset-id caller))
      ERR-ALREADY-VALIDATED
    )

    (let
      (
        (old-score (get validation-score dataset))
        (old-count (get validation-count dataset))
        (new-score (average-score old-score score old-count))
        (new-tier  (score-to-tier new-score))
        (old-tier  (get tier dataset))

        ;; Contributor royalty paid on tier promotions
        (prov      (unwrap! (get-provenance dataset-id) ERR-DATASET-NOT-FOUND))
        (contributor (get contributor prov))
      )

      ;; Record the validation
      (map-set validation-records
        { dataset-id: dataset-id, validator: caller }
        {
          score: score,
          tier-promoted-to: new-tier,
          validated-at: block-height
        }
      )

      ;; Update dataset with new composite score and tier
      (map-set datasets
        { dataset-id: dataset-id }
        (merge dataset {
          validation-score: new-score,
          tier: new-tier,
          validation-count: (+ old-count u1)
        })
      )

      ;; Update validator reputation and count
      (map-set validators
        { validator: caller }
        (merge v {
          validations-completed: (+ (get validations-completed v) u1)
        })
      )

      (ok { new-score: new-score, new-tier: new-tier, tier-promoted: (> new-tier old-tier) })
    )
  )
)

;; ============================================================
;; Data Access & Payments
;; ============================================================

;; Purchase perpetual access to a dataset.
;; Distributes payment: platform fee -> provider -> contributor royalty.
(define-public (purchase-access (dataset-id uint))
  (let
    (
      (caller tx-sender)
      (dataset (unwrap! (get-dataset dataset-id) ERR-DATASET-NOT-FOUND))
    )
    (asserts! (get active dataset) ERR-DATASET-INACTIVE)

    (let
      (
        (price       (get price dataset))
        (owner       (get owner dataset))
        (prov        (unwrap! (get-provenance dataset-id) ERR-DATASET-NOT-FOUND))
        (contributor (get contributor prov))

        ;; Fee splits
        (platform-fee       (calculate-royalty price PLATFORM-ROYALTY-BPS))
        (contributor-fee    (if (is-eq contributor owner)
                              u0
                              (calculate-royalty price CONTRIBUTOR-ROYALTY-BPS)))
        (owner-payment      (- price (+ platform-fee contributor-fee)))
      )

      ;; Transfer platform fee to contract
      (try! (stx-transfer? platform-fee caller (as-contract tx-sender)))
      (var-set platform-treasury (+ (var-get platform-treasury) platform-fee))

      ;; Transfer contributor royalty (if contributor != owner)
      (if (> contributor-fee u0)
        (try! (stx-transfer? contributor-fee caller contributor))
        true
      )

      ;; Transfer remainder to dataset owner
      (try! (stx-transfer? owner-payment caller owner))

      ;; Grant access
      (map-set access-grants
        { dataset-id: dataset-id, consumer: caller }
        { granted-at: block-height, expires-at: u0 }
      )

      ;; Update dataset earnings
      (map-set datasets
        { dataset-id: dataset-id }
        (merge dataset {
          total-earned: (+ (get total-earned dataset) owner-payment)
        })
      )

      ;; Update provider reputation total-earned
      (let ((rep (get-provider-reputation owner)))
        (map-set provider-reputation
          { provider: owner }
          (merge rep {
            total-earned: (+ (get total-earned rep) owner-payment)
          })
        )
      )

      (ok { price: price, platform-fee: platform-fee, contributor-fee: contributor-fee, owner-payment: owner-payment })
    )
  )
)

;; ============================================================
;; Platform Administration
;; ============================================================

;; Contract owner can withdraw accumulated platform fees
(define-public (withdraw-treasury (amount uint) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= amount (var-get platform-treasury)) ERR-INSUFFICIENT-STAKE)
    (try! (as-contract (stx-transfer? amount tx-sender recipient)))
    (var-set platform-treasury (- (var-get platform-treasury) amount))
    (ok amount)
  )
)
