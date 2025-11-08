;; Commercial Fishing Quota Trading System
;; Enables fishermen to trade catch quotas while ensuring sustainable harvest limits

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-insufficient-quota (err u105))
(define-constant err-not-eligible (err u106))
(define-constant err-limit-exceeded (err u107))
(define-constant err-inactive (err u108))

;; Data Variables
(define-data-var vessel-id-nonce uint u0)
(define-data-var quota-id-nonce uint u0)
(define-data-var trade-id-nonce uint u0)
(define-data-var transfer-id-nonce uint u0)

;; Data Maps

;; Vessel Registry
(define-map vessels
  uint
  {
    vessel-name: (string-ascii 100),
    owner: principal,
    registration-number: (string-ascii 100),
    vessel-type: (string-ascii 50),
    eligible: bool,
    active: bool,
    registered-date: uint,
    total-quota-held: uint
  }
)

;; Quota Allocations
(define-map quotas
  uint
  {
    species: (string-ascii 100),
    vessel-id: uint,
    quota-amount: uint,
    used-amount: uint,
    available-amount: uint,
    season: (string-ascii 50),
    harvest-limit: uint,
    allocated-date: uint,
    expiry-date: uint,
    active: bool
  }
)

;; Trade Offers
(define-map trades
  uint
  {
    seller-vessel-id: uint,
    buyer-vessel-id: (optional uint),
    quota-id: uint,
    trade-amount: uint,
    price-per-unit: uint,
    total-price: uint,
    status: (string-ascii 20),
    created-date: uint,
    completed-date: (optional uint)
  }
)

;; Transfer Records
(define-map transfers
  uint
  {
    from-vessel-id: uint,
    to-vessel-id: uint,
    quota-id: uint,
    amount: uint,
    trade-id: (optional uint),
    transfer-date: uint,
    reason: (string-ascii 200),
    approved: bool
  }
)

;; Vessel owner mapping
(define-map vessel-owners
  { vessel-id: uint, owner: principal }
  { authorized: bool }
)

;; Species limits
(define-map species-limits
  (string-ascii 100)
  {
    total-quota: uint,
    allocated: uint,
    harvest-limit: uint,
    season-active: bool
  }
)

;; Helper Functions

(define-private (is-vessel-owner (vessel-id uint) (caller principal))
  (match (map-get? vessels vessel-id)
    vessel (is-eq (get owner vessel) caller)
    false
  )
)

(define-private (has-vessel-access (vessel-id uint) (caller principal))
  (or
    (is-eq caller contract-owner)
    (is-vessel-owner vessel-id caller)
    (default-to false
      (get authorized (map-get? vessel-owners { vessel-id: vessel-id, owner: caller }))
    )
  )
)

;; Public Functions

;; Register vessel
(define-public (register-vessel (vessel-name (string-ascii 100)) (registration-number (string-ascii 100)) (vessel-type (string-ascii 50)))
  (let
    (
      (new-vessel-id (+ (var-get vessel-id-nonce) u1))
    )
    (asserts! (> (len vessel-name) u0) err-invalid-input)
    (var-set vessel-id-nonce new-vessel-id)
    (map-set vessels new-vessel-id {
      vessel-name: vessel-name,
      owner: tx-sender,
      registration-number: registration-number,
      vessel-type: vessel-type,
      eligible: false,
      active: true,
      registered-date: block-height,
      total-quota-held: u0
    })
    (ok new-vessel-id)
  )
)

;; Verify vessel eligibility
(define-public (verify-vessel-eligibility (vessel-id uint))
  (let
    (
      (vessel (unwrap! (map-get? vessels vessel-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set vessels vessel-id
      (merge vessel { eligible: true })
    )
    (ok true)
  )
)

;; Set species limit
(define-public (set-species-limit (species (string-ascii 100)) (total-quota uint) (harvest-limit uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set species-limits species {
      total-quota: total-quota,
      allocated: u0,
      harvest-limit: harvest-limit,
      season-active: true
    })
    (ok true)
  )
)

;; Allocate quota to vessel
(define-public (allocate-quota (vessel-id uint) (species (string-ascii 100)) (amount uint) (season (string-ascii 50)) (expiry uint))
  (let
    (
      (vessel (unwrap! (map-get? vessels vessel-id) err-not-found))
      (species-limit (unwrap! (map-get? species-limits species) err-not-found))
      (new-quota-id (+ (var-get quota-id-nonce) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (get eligible vessel) err-not-eligible)
    (asserts! (get season-active species-limit) err-inactive)
    (asserts! (<= (+ (get allocated species-limit) amount) (get total-quota species-limit)) err-limit-exceeded)
    (var-set quota-id-nonce new-quota-id)
    (map-set quotas new-quota-id {
      species: species,
      vessel-id: vessel-id,
      quota-amount: amount,
      used-amount: u0,
      available-amount: amount,
      season: season,
      harvest-limit: (get harvest-limit species-limit),
      allocated-date: block-height,
      expiry-date: expiry,
      active: true
    })
    ;; Update species allocated
    (map-set species-limits species
      (merge species-limit { allocated: (+ (get allocated species-limit) amount) })
    )
    ;; Update vessel total quota
    (map-set vessels vessel-id
      (merge vessel { total-quota-held: (+ (get total-quota-held vessel) amount) })
    )
    (ok new-quota-id)
  )
)

;; Create trade offer
(define-public (create-trade-offer (quota-id uint) (amount uint) (price-per-unit uint))
  (let
    (
      (quota (unwrap! (map-get? quotas quota-id) err-not-found))
      (vessel-id (get vessel-id quota))
      (new-trade-id (+ (var-get trade-id-nonce) u1))
    )
    (asserts! (has-vessel-access vessel-id tx-sender) err-unauthorized)
    (asserts! (get active quota) err-inactive)
    (asserts! (<= amount (get available-amount quota)) err-insufficient-quota)
    (var-set trade-id-nonce new-trade-id)
    (map-set trades new-trade-id {
      seller-vessel-id: vessel-id,
      buyer-vessel-id: none,
      quota-id: quota-id,
      trade-amount: amount,
      price-per-unit: price-per-unit,
      total-price: (* amount price-per-unit),
      status: "open",
      created-date: block-height,
      completed-date: none
    })
    (ok new-trade-id)
  )
)

;; Accept trade offer
(define-public (accept-trade-offer (trade-id uint) (buyer-vessel-id uint))
  (let
    (
      (trade (unwrap! (map-get? trades trade-id) err-not-found))
      (buyer-vessel (unwrap! (map-get? vessels buyer-vessel-id) err-not-found))
      (quota (unwrap! (map-get? quotas (get quota-id trade)) err-not-found))
      (seller-vessel (unwrap! (map-get? vessels (get seller-vessel-id trade)) err-not-found))
    )
    (asserts! (has-vessel-access buyer-vessel-id tx-sender) err-unauthorized)
    (asserts! (get eligible buyer-vessel) err-not-eligible)
    (asserts! (get active buyer-vessel) err-inactive)
    (asserts! (is-eq (get status trade) "open") err-invalid-input)
    ;; Update trade status
    (map-set trades trade-id
      (merge trade {
        buyer-vessel-id: (some buyer-vessel-id),
        status: "completed",
        completed-date: (some block-height)
      })
    )
    ;; Update quota availability
    (map-set quotas (get quota-id trade)
      (merge quota {
        available-amount: (- (get available-amount quota) (get trade-amount trade))
      })
    )
    ;; Create transfer record
    (let
      (
        (new-transfer-id (+ (var-get transfer-id-nonce) u1))
      )
      (var-set transfer-id-nonce new-transfer-id)
      (map-set transfers new-transfer-id {
        from-vessel-id: (get seller-vessel-id trade),
        to-vessel-id: buyer-vessel-id,
        quota-id: (get quota-id trade),
        amount: (get trade-amount trade),
        trade-id: (some trade-id),
        transfer-date: block-height,
        reason: "trade-purchase",
        approved: true
      })
      (ok new-transfer-id)
    )
  )
)

;; Record harvest
(define-public (record-harvest (quota-id uint) (amount uint))
  (let
    (
      (quota (unwrap! (map-get? quotas quota-id) err-not-found))
      (vessel-id (get vessel-id quota))
    )
    (asserts! (has-vessel-access vessel-id tx-sender) err-unauthorized)
    (asserts! (get active quota) err-inactive)
    (asserts! (<= amount (get available-amount quota)) err-insufficient-quota)
    (asserts! (<= (+ (get used-amount quota) amount) (get harvest-limit quota)) err-limit-exceeded)
    (map-set quotas quota-id
      (merge quota {
        used-amount: (+ (get used-amount quota) amount),
        available-amount: (- (get available-amount quota) amount)
      })
    )
    (ok true)
  )
)

;; Transfer quota between vessels
(define-public (transfer-quota (from-quota-id uint) (to-vessel-id uint) (amount uint) (reason (string-ascii 200)))
  (let
    (
      (from-quota (unwrap! (map-get? quotas from-quota-id) err-not-found))
      (from-vessel-id (get vessel-id from-quota))
      (to-vessel (unwrap! (map-get? vessels to-vessel-id) err-not-found))
      (new-transfer-id (+ (var-get transfer-id-nonce) u1))
    )
    (asserts! (has-vessel-access from-vessel-id tx-sender) err-unauthorized)
    (asserts! (get eligible to-vessel) err-not-eligible)
    (asserts! (<= amount (get available-amount from-quota)) err-insufficient-quota)
    (var-set transfer-id-nonce new-transfer-id)
    ;; Update from quota
    (map-set quotas from-quota-id
      (merge from-quota {
        available-amount: (- (get available-amount from-quota) amount)
      })
    )
    ;; Create transfer record
    (map-set transfers new-transfer-id {
      from-vessel-id: from-vessel-id,
      to-vessel-id: to-vessel-id,
      quota-id: from-quota-id,
      amount: amount,
      trade-id: none,
      transfer-date: block-height,
      reason: reason,
      approved: true
    })
    (ok new-transfer-id)
  )
)

;; Cancel trade offer
(define-public (cancel-trade (trade-id uint))
  (let
    (
      (trade (unwrap! (map-get? trades trade-id) err-not-found))
      (vessel-id (get seller-vessel-id trade))
    )
    (asserts! (has-vessel-access vessel-id tx-sender) err-unauthorized)
    (asserts! (is-eq (get status trade) "open") err-invalid-input)
    (map-set trades trade-id
      (merge trade { status: "cancelled" })
    )
    (ok true)
  )
)

;; Read-only functions

(define-read-only (get-vessel (vessel-id uint))
  (ok (unwrap! (map-get? vessels vessel-id) err-not-found))
)

(define-read-only (get-quota (quota-id uint))
  (ok (unwrap! (map-get? quotas quota-id) err-not-found))
)

(define-read-only (get-trade (trade-id uint))
  (ok (unwrap! (map-get? trades trade-id) err-not-found))
)

(define-read-only (get-transfer (transfer-id uint))
  (ok (unwrap! (map-get? transfers transfer-id) err-not-found))
)

(define-read-only (get-species-limit (species (string-ascii 100)))
  (ok (unwrap! (map-get? species-limits species) err-not-found))
)

(define-read-only (get-quota-utilization (quota-id uint))
  (match (map-get? quotas quota-id)
    quota (ok {
      total: (get quota-amount quota),
      used: (get used-amount quota),
      available: (get available-amount quota),
      utilization-rate: (if (> (get quota-amount quota) u0)
        (/ (* (get used-amount quota) u100) (get quota-amount quota))
        u0
      )
    })
    err-not-found
  )
)

(define-read-only (get-total-vessels)
  (ok (var-get vessel-id-nonce))
)

(define-read-only (get-total-quotas)
  (ok (var-get quota-id-nonce))
)

(define-read-only (get-total-trades)
  (ok (var-get trade-id-nonce))
)


;; title: quota-trading-manager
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

