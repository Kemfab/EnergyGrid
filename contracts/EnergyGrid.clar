;; EnergyGrid - A decentralized energy trading and distribution platform
;; Enables peer-to-peer energy trading between producers and consumers

;; Data storage
(define-map producer-profiles principal {
  active: bool,
  energy-sources: (list 10 uint),
  efficiency-rating: uint,
  last-production: uint,
  trade-count: uint
})

(define-map energy-batches uint {
  generator: principal,
  kilowatts: uint,
  quality-index: uint,
  active: bool,
  source-type: uint,
  total-distributions: uint,
  generated-at: uint
})

(define-map distribution-logs {distributor: principal, batch-id: uint} {
  timestamp: uint,
  verified: bool
})

(define-map source-types uint (string-ascii 64))

;; Constants
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INVALID_PARAMS (err u101))
(define-constant ERR_PRODUCER_NOT_FOUND (err u102))
(define-constant ERR_BATCH_NOT_FOUND (err u103))
(define-constant ERR_INSUFFICIENT_ENERGY (err u104))
(define-constant ERR_ALREADY_REGISTERED (err u105))
(define-constant ERR_ALREADY_DISTRIBUTED (err u106))
(define-constant ERR_INVALID_PRINCIPAL (err u107))
(define-constant ERR_INVALID_VALUE (err u108))
(define-constant ERR_SOURCE_NOT_FOUND (err u109))

(define-constant ZERO_ADDRESS 'SP000000000000000000002Q6VF78)
(define-constant MIN_QUALITY_INDEX u1)
(define-constant MAX_QUALITY_INDEX u1000)
(define-constant MIN_ENERGY_KILOWATTS u1000)
(define-constant MAX_SOURCE_TYPE_ID u1000)

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var next-batch-id uint u1)
(define-data-var grid-fee-percent uint u5)
(define-data-var grid-balance uint u0)

;; Admin functions
(define-public (set-contract-owner (new-owner principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq new-owner ZERO_ADDRESS)) ERR_INVALID_PRINCIPAL)
    (ok (var-set contract-owner new-owner))))

(define-public (set-grid-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_NOT_AUTHORIZED)
    (asserts! (<= new-fee u20) ERR_INVALID_PARAMS)
    (ok (var-set grid-fee-percent new-fee))))

(define-public (add-source-type (type-id uint) (type-name (string-ascii 64)))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_NOT_AUTHORIZED)
    (asserts! (> (len type-name) u0) ERR_INVALID_PARAMS)
    (asserts! (< type-id MAX_SOURCE_TYPE_ID) ERR_INVALID_PARAMS)
    (asserts! (is-none (map-get? source-types type-id)) ERR_ALREADY_REGISTERED)
    (ok (map-set source-types type-id type-name))))

;; Producer functions
(define-public (register-producer (energy-sources (list 10 uint)))
  (begin
    (asserts! (is-none (map-get? producer-profiles tx-sender)) ERR_ALREADY_REGISTERED)
    (asserts! (validate-energy-sources energy-sources) ERR_INVALID_PARAMS)
    (ok (map-set producer-profiles tx-sender {
      active: true,
      energy-sources: energy-sources,
      efficiency-rating: u0,
      last-production: u0,
      trade-count: u0
    }))))

(define-public (update-energy-sources (energy-sources (list 10 uint)))
  (let ((producer-profile (unwrap! (map-get? producer-profiles tx-sender) ERR_PRODUCER_NOT_FOUND)))
    (asserts! (validate-energy-sources energy-sources) ERR_INVALID_PARAMS)
    (ok (map-set producer-profiles tx-sender (merge producer-profile {energy-sources: energy-sources})))))

(define-public (deactivate-producer)
  (let ((producer-profile (unwrap! (map-get? producer-profiles tx-sender) ERR_PRODUCER_NOT_FOUND)))
    (ok (map-set producer-profiles tx-sender (merge producer-profile {active: false})))))

(define-public (reactivate-producer)
  (let ((producer-profile (unwrap! (map-get? producer-profiles tx-sender) ERR_PRODUCER_NOT_FOUND)))
    (ok (map-set producer-profiles tx-sender (merge producer-profile {active: true})))))

;; Energy batch functions
(define-public (generate-energy-batch (kilowatts uint) (quality-index uint) (source-type uint) (stx-amount uint))
  (begin
    (asserts! (>= kilowatts MIN_ENERGY_KILOWATTS) ERR_INVALID_PARAMS)
    (asserts! (and (>= quality-index MIN_QUALITY_INDEX) (<= quality-index MAX_QUALITY_INDEX)) ERR_INVALID_PARAMS)
    (asserts! (is-some (map-get? source-types source-type)) ERR_SOURCE_NOT_FOUND)
    (asserts! (>= stx-amount kilowatts) ERR_INSUFFICIENT_ENERGY)
    
    (try! (stx-transfer? stx-amount tx-sender (as-contract tx-sender)))
    
    (let ((batch-id (var-get next-batch-id)))
      (map-set energy-batches batch-id {
        generator: tx-sender,
        kilowatts: kilowatts,
        quality-index: quality-index,
        active: true,
        source-type: source-type,
        total-distributions: u0,
        generated-at: u0
      })
      
      (var-set next-batch-id (+ batch-id u1))
      (ok batch-id))))

(define-public (shutdown-batch (batch-id uint))
  (let ((batch (unwrap! (map-get? energy-batches batch-id) ERR_BATCH_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get generator batch)) ERR_NOT_AUTHORIZED)
    (ok (map-set energy-batches batch-id (merge batch {active: false})))))

(define-public (restart-batch (batch-id uint))
  (let ((batch (unwrap! (map-get? energy-batches batch-id) ERR_BATCH_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get generator batch)) ERR_NOT_AUTHORIZED)
    (ok (map-set energy-batches batch-id (merge batch {active: true})))))

(define-public (add-batch-energy (batch-id uint) (additional-kilowatts uint))
  (let ((batch (unwrap! (map-get? energy-batches batch-id) ERR_BATCH_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get generator batch)) ERR_NOT_AUTHORIZED)
    (asserts! (> additional-kilowatts u0) ERR_INVALID_PARAMS)
    
    (try! (stx-transfer? additional-kilowatts tx-sender (as-contract tx-sender)))
    
    (ok (map-set energy-batches batch-id 
      (merge batch {kilowatts: (+ (get kilowatts batch) additional-kilowatts)})))))

;; Helper function to check source match
(define-private (check-source-match (source-type uint) (energy-sources (list 10 uint)))
  (or
    (and (> (len energy-sources) u0) (is-eq source-type (unwrap-panic (element-at energy-sources u0))))
    (and (> (len energy-sources) u1) (is-eq source-type (unwrap-panic (element-at energy-sources u1))))
    (and (> (len energy-sources) u2) (is-eq source-type (unwrap-panic (element-at energy-sources u2))))
    (and (> (len energy-sources) u3) (is-eq source-type (unwrap-panic (element-at energy-sources u3))))
    (and (> (len energy-sources) u4) (is-eq source-type (unwrap-panic (element-at energy-sources u4))))
    (and (> (len energy-sources) u5) (is-eq source-type (unwrap-panic (element-at energy-sources u5))))
    (and (> (len energy-sources) u6) (is-eq source-type (unwrap-panic (element-at energy-sources u6))))
    (and (> (len energy-sources) u7) (is-eq source-type (unwrap-panic (element-at energy-sources u7))))
    (and (> (len energy-sources) u8) (is-eq source-type (unwrap-panic (element-at energy-sources u8))))
    (and (> (len energy-sources) u9) (is-eq source-type (unwrap-panic (element-at energy-sources u9))))
  ))

;; Distribution functions
(define-public (distribute-energy (batch-id uint))
  (let (
    (producer-profile (unwrap! (map-get? producer-profiles tx-sender) ERR_PRODUCER_NOT_FOUND))
    (batch (unwrap! (map-get? energy-batches batch-id) ERR_BATCH_NOT_FOUND))
    (distribution-key {distributor: tx-sender, batch-id: batch-id})
  )
    (asserts! (get active producer-profile) ERR_PRODUCER_NOT_FOUND)
    (asserts! (get active batch) ERR_BATCH_NOT_FOUND)
    (asserts! (is-none (map-get? distribution-logs distribution-key)) ERR_ALREADY_DISTRIBUTED)
    (asserts! (>= (get kilowatts batch) (get quality-index batch)) ERR_INSUFFICIENT_ENERGY)
    (asserts! (check-source-match (get source-type batch) (get energy-sources producer-profile)) ERR_INVALID_PARAMS)
    
    (let (
      (quality-index (get quality-index batch))
      (grid-fee (/ (* quality-index (var-get grid-fee-percent)) u100))
      (producer-efficiency (- quality-index grid-fee))
    )
      (map-set distribution-logs distribution-key {timestamp: u0, verified: true})
      
      (map-set energy-batches batch-id (merge batch {
        kilowatts: (- (get kilowatts batch) quality-index),
        total-distributions: (+ (get total-distributions batch) u1)
      }))
      
      (map-set producer-profiles tx-sender (merge producer-profile {
        efficiency-rating: (+ (get efficiency-rating producer-profile) producer-efficiency),
        trade-count: (+ (get trade-count producer-profile) u1)
      }))
      
      (var-set grid-balance (+ (var-get grid-balance) grid-fee))
      
      (ok producer-efficiency))))

(define-public (claim-efficiency-rewards)
  (let ((producer-profile (unwrap! (map-get? producer-profiles tx-sender) ERR_PRODUCER_NOT_FOUND)))
    (let ((efficiency-rating (get efficiency-rating producer-profile)))
      (asserts! (> efficiency-rating u0) ERR_INSUFFICIENT_ENERGY)
      
      (try! (as-contract (stx-transfer? efficiency-rating tx-sender tx-sender)))
      
      (map-set producer-profiles tx-sender (merge producer-profile {
        efficiency-rating: u0,
        last-production: u0
      }))
      
      (ok efficiency-rating))))

(define-public (withdraw-grid-fees)
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_NOT_AUTHORIZED)
    (let ((amount (var-get grid-balance)))
      (asserts! (> amount u0) ERR_INSUFFICIENT_ENERGY)
      
      (try! (as-contract (stx-transfer? amount tx-sender (var-get contract-owner))))
      
      (var-set grid-balance u0)
      
      (ok amount))))

;; Helper functions
(define-private (is-valid-source-type (source-type uint))
  (is-some (map-get? source-types source-type)))

(define-private (count-valid-source-types (energy-sources (list 10 uint)))
  (+ 
    (if (and (> (len energy-sources) u0) (is-valid-source-type (unwrap-panic (element-at energy-sources u0)))) u1 u0)
    (if (and (> (len energy-sources) u1) (is-valid-source-type (unwrap-panic (element-at energy-sources u1)))) u1 u0)
    (if (and (> (len energy-sources) u2) (is-valid-source-type (unwrap-panic (element-at energy-sources u2)))) u1 u0)
    (if (and (> (len energy-sources) u3) (is-valid-source-type (unwrap-panic (element-at energy-sources u3)))) u1 u0)
    (if (and (> (len energy-sources) u4) (is-valid-source-type (unwrap-panic (element-at energy-sources u4)))) u1 u0)
    (if (and (> (len energy-sources) u5) (is-valid-source-type (unwrap-panic (element-at energy-sources u5)))) u1 u0)
    (if (and (> (len energy-sources) u6) (is-valid-source-type (unwrap-panic (element-at energy-sources u6)))) u1 u0)
    (if (and (> (len energy-sources) u7) (is-valid-source-type (unwrap-panic (element-at energy-sources u7)))) u1 u0)
    (if (and (> (len energy-sources) u8) (is-valid-source-type (unwrap-panic (element-at energy-sources u8)))) u1 u0)
    (if (and (> (len energy-sources) u9) (is-valid-source-type (unwrap-panic (element-at energy-sources u9)))) u1 u0)
  ))

(define-private (validate-energy-sources (energy-sources (list 10 uint)))
  (let ((sources-len (len energy-sources)))
    (and 
      (> sources-len u0)
      (<= sources-len u10)
      (is-eq sources-len (count-valid-source-types energy-sources)))))

;; Read-only functions
(define-read-only (get-producer-profile (producer principal))
  (map-get? producer-profiles producer))

(define-read-only (get-energy-batch (batch-id uint))
  (map-get? energy-batches batch-id))

(define-read-only (get-source-type (type-id uint))
  (map-get? source-types type-id))

(define-read-only (get-grid-fee)
  (var-get grid-fee-percent))

(define-read-only (get-grid-balance)
  (var-get grid-balance))

(define-read-only (get-distribution-log (distributor principal) (batch-id uint))
  (map-get? distribution-logs {distributor: distributor, batch-id: batch-id}))