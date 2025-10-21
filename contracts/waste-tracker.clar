;; Environmental Compliance Tracking System - Waste Tracker Contract
;; Tracks waste disposal and recycling activities with sustainability metrics

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-invalid-data (err u202))
(define-constant err-unauthorized (err u203))
(define-constant err-invalid-status (err u204))
(define-constant err-chain-broken (err u205))

;; Data structures
(define-map waste-generators
  { generator-id: uint }
  {
    name: (string-ascii 100),
    facility-address: (string-ascii 200),
    contact-person: (string-ascii 100),
    license-number: (string-ascii 50),
    waste-types: (list 10 (string-ascii 50)),
    status: (string-ascii 20),
    registered-at: uint
  }
)

(define-map waste-facilities
  { facility-id: uint }
  {
    name: (string-ascii 100),
    facility-type: (string-ascii 50), ;; disposal, recycling, treatment
    location: (string-ascii 200),
    operator: principal,
    license-number: (string-ascii 50),
    accepted-waste-types: (list 20 (string-ascii 50)),
    status: (string-ascii 20),
    registered-at: uint
  }
)

(define-map waste-records
  { record-id: uint }
  {
    generator-id: uint,
    waste-type: (string-ascii 50),
    quantity: uint,
    measurement-unit: (string-ascii 20),
    generation-date: uint,
    hazard-classification: (string-ascii 30),
    manifest-number: (string-ascii 50),
    chain-status: (string-ascii 20),
    created-by: principal,
    created-at: uint
  }
)

(define-map waste-chain-custody
  { record-id: uint, sequence: uint }
  {
    from-party: uint,
    to-party: uint,
    transfer-date: uint,
    transport-method: (string-ascii 50),
    driver-info: (string-ascii 100),
    vehicle-info: (string-ascii 100),
    status: (string-ascii 20),
    notes: (optional (string-ascii 200)),
    verified-by: principal
  }
)

(define-map disposal-records
  { record-id: uint }
  {
    facility-id: uint,
    disposal-method: (string-ascii 50),
    quantity-processed: uint,
    disposal-date: uint,
    compliance-certificates: (list 5 (string-ascii 100)),
    final-status: (string-ascii 30),
    processed-by: principal,
    verification-status: (string-ascii 20)
  }
)

(define-map recycling-records
  { record-id: uint }
  {
    facility-id: uint,
    recycling-process: (string-ascii 50),
    input-quantity: uint,
    output-quantity: uint,
    recovery-rate: uint,
    end-products: (list 10 (string-ascii 50)),
    processing-date: uint,
    quality-grade: (string-ascii 20),
    processed-by: principal
  }
)

(define-map sustainability-metrics
  { generator-id: uint, period: (string-ascii 20) }
  {
    total-waste-generated: uint,
    recycled-quantity: uint,
    disposed-quantity: uint,
    recycling-rate: uint,
    sustainability-score: uint,
    last-updated: uint
  }
)

;; Data variables
(define-data-var next-generator-id uint u1)
(define-data-var next-facility-id uint u1)
(define-data-var next-record-id uint u1)
(define-data-var total-waste-tracked uint u0)
(define-data-var total-recycled uint u0)
(define-data-var system-active bool true)

;; Authorization functions
(define-private (is-contract-owner)
  (is-eq tx-sender contract-owner)
)

(define-private (is-generator-authorized (generator-id uint))
  (match (map-get? waste-generators { generator-id: generator-id })
    generator true
    false
  )
)

(define-private (is-facility-authorized (facility-id uint))
  (match (map-get? waste-facilities { facility-id: facility-id })
    facility (is-eq tx-sender (get operator facility))
    false
  )
)

;; Generator registration functions
(define-public (register-waste-generator (name (string-ascii 100)) (facility-address (string-ascii 200)) (contact-person (string-ascii 100)) (license-number (string-ascii 50)) (waste-types (list 10 (string-ascii 50))))
  (let
    (
      (generator-id (var-get next-generator-id))
    )
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (> (len name) u0) err-invalid-data)
    (asserts! (> (len facility-address) u0) err-invalid-data)
    (asserts! (> (len waste-types) u0) err-invalid-data)
    
    (map-set waste-generators
      { generator-id: generator-id }
      {
        name: name,
        facility-address: facility-address,
        contact-person: contact-person,
        license-number: license-number,
        waste-types: waste-types,
        status: "active",
        registered-at: block-height
      }
    )
    
    (var-set next-generator-id (+ generator-id u1))
    (ok generator-id)
  )
)

;; Waste facility registration
(define-public (register-waste-facility (name (string-ascii 100)) (facility-type (string-ascii 50)) (location (string-ascii 200)) (operator principal) (license-number (string-ascii 50)) (accepted-waste-types (list 20 (string-ascii 50))))
  (let
    (
      (facility-id (var-get next-facility-id))
    )
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (> (len name) u0) err-invalid-data)
    (asserts! (> (len location) u0) err-invalid-data)
    (asserts! (> (len accepted-waste-types) u0) err-invalid-data)
    
    (map-set waste-facilities
      { facility-id: facility-id }
      {
        name: name,
        facility-type: facility-type,
        location: location,
        operator: operator,
        license-number: license-number,
        accepted-waste-types: accepted-waste-types,
        status: "active",
        registered-at: block-height
      }
    )
    
    (var-set next-facility-id (+ facility-id u1))
    (ok facility-id)
  )
)

;; Waste recording functions
(define-public (create-waste-record (generator-id uint) (waste-type (string-ascii 50)) (quantity uint) (measurement-unit (string-ascii 20)) (hazard-classification (string-ascii 30)) (manifest-number (string-ascii 50)))
  (let
    (
      (record-id (var-get next-record-id))
      (generator (unwrap! (map-get? waste-generators { generator-id: generator-id }) err-not-found))
    )
    (asserts! (or (is-contract-owner) (is-generator-authorized generator-id)) err-unauthorized)
    (asserts! (is-eq (get status generator) "active") err-invalid-status)
    (asserts! (> quantity u0) err-invalid-data)
    (asserts! (> (len waste-type) u0) err-invalid-data)
    
    (map-set waste-records
      { record-id: record-id }
      {
        generator-id: generator-id,
        waste-type: waste-type,
        quantity: quantity,
        measurement-unit: measurement-unit,
        generation-date: block-height,
        hazard-classification: hazard-classification,
        manifest-number: manifest-number,
        chain-status: "generated",
        created-by: tx-sender,
        created-at: block-height
      }
    )
    
    (var-set next-record-id (+ record-id u1))
    (var-set total-waste-tracked (+ (var-get total-waste-tracked) quantity))
    
    (ok record-id)
  )
)

;; Chain of custody functions
(define-public (transfer-waste-custody (record-id uint) (from-party uint) (to-party uint) (transport-method (string-ascii 50)) (driver-info (string-ascii 100)) (vehicle-info (string-ascii 100)) (notes (optional (string-ascii 200))))
  (let
    (
      (waste-record (unwrap! (map-get? waste-records { record-id: record-id }) err-not-found))
      (next-sequence (get-next-custody-sequence record-id))
    )
    (asserts! (or (is-contract-owner) (is-facility-authorized from-party)) err-unauthorized)
    (asserts! (not (is-eq (get chain-status waste-record) "completed")) err-invalid-status)
    
    ;; Create custody transfer record
    (map-set waste-chain-custody
      { record-id: record-id, sequence: next-sequence }
      {
        from-party: from-party,
        to-party: to-party,
        transfer-date: block-height,
        transport-method: transport-method,
        driver-info: driver-info,
        vehicle-info: vehicle-info,
        status: "in-transit",
        notes: notes,
        verified-by: tx-sender
      }
    )
    
    ;; Update waste record status
    (map-set waste-records
      { record-id: record-id }
      (merge waste-record { chain-status: "in-transit" })
    )
    
    (ok next-sequence)
  )
)

(define-public (confirm-waste-receipt (record-id uint) (sequence uint))
  (let
    (
      (custody-record (unwrap! (map-get? waste-chain-custody { record-id: record-id, sequence: sequence }) err-not-found))
      (waste-record (unwrap! (map-get? waste-records { record-id: record-id }) err-not-found))
    )
    (asserts! (is-facility-authorized (get to-party custody-record)) err-unauthorized)
    (asserts! (is-eq (get status custody-record) "in-transit") err-invalid-status)
    
    ;; Update custody record
    (map-set waste-chain-custody
      { record-id: record-id, sequence: sequence }
      (merge custody-record { status: "received" })
    )
    
    ;; Update waste record
    (map-set waste-records
      { record-id: record-id }
      (merge waste-record { chain-status: "received" })
    )
    
    (ok true)
  )
)

;; Disposal and recycling functions
(define-public (record-waste-disposal (record-id uint) (facility-id uint) (disposal-method (string-ascii 50)) (quantity-processed uint) (compliance-certificates (list 5 (string-ascii 100))))
  (let
    (
      (waste-record (unwrap! (map-get? waste-records { record-id: record-id }) err-not-found))
      (facility (unwrap! (map-get? waste-facilities { facility-id: facility-id }) err-not-found))
    )
    (asserts! (is-facility-authorized facility-id) err-unauthorized)
    (asserts! (is-eq (get chain-status waste-record) "received") err-invalid-status)
    (asserts! (is-eq (get facility-type facility) "disposal") err-invalid-data)
    
    (map-set disposal-records
      { record-id: record-id }
      {
        facility-id: facility-id,
        disposal-method: disposal-method,
        quantity-processed: quantity-processed,
        disposal-date: block-height,
        compliance-certificates: compliance-certificates,
        final-status: "disposed",
        processed-by: tx-sender,
        verification-status: "pending"
      }
    )
    
    ;; Update waste record status
    (map-set waste-records
      { record-id: record-id }
      (merge waste-record { chain-status: "disposed" })
    )
    
    )
    
    ;; Update sustainability metrics
    (let ((metrics-result (update-sustainability-metrics (get generator-id waste-record) quantity-processed u0)))
      (ok true)
    )
)

(define-public (record-waste-recycling (record-id uint) (facility-id uint) (recycling-process (string-ascii 50)) (input-quantity uint) (output-quantity uint) (end-products (list 10 (string-ascii 50))) (quality-grade (string-ascii 20)))
  (let
    (
      (waste-record (unwrap! (map-get? waste-records { record-id: record-id }) err-not-found))
      (facility (unwrap! (map-get? waste-facilities { facility-id: facility-id }) err-not-found))
      (recovery-rate (calculate-recovery-rate input-quantity output-quantity))
    )
    (asserts! (is-facility-authorized facility-id) err-unauthorized)
    (asserts! (is-eq (get chain-status waste-record) "received") err-invalid-status)
    (asserts! (is-eq (get facility-type facility) "recycling") err-invalid-data)
    (asserts! (<= input-quantity (get quantity waste-record)) err-invalid-data)
    
    (map-set recycling-records
      { record-id: record-id }
      {
        facility-id: facility-id,
        recycling-process: recycling-process,
        input-quantity: input-quantity,
        output-quantity: output-quantity,
        recovery-rate: recovery-rate,
        end-products: end-products,
        processing-date: block-height,
        quality-grade: quality-grade,
        processed-by: tx-sender
      }
    )
    
    ;; Update waste record status
    (map-set waste-records
      { record-id: record-id }
      (merge waste-record { chain-status: "recycled" })
    )
    
    ;; Update sustainability metrics and total recycled
    (var-set total-recycled (+ (var-get total-recycled) output-quantity))
    (let ((metrics-result (update-sustainability-metrics (get generator-id waste-record) u0 input-quantity)))
      (ok recovery-rate)
    )
  )
)

;; Helper functions
(define-private (get-next-custody-sequence (record-id uint))
  (let
    (
      (current-max (fold find-max-sequence (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10) { record-id: record-id, max-seq: u0 }))
    )
    (+ (get max-seq current-max) u1)
  )
)

(define-private (find-max-sequence (seq uint) (state { record-id: uint, max-seq: uint }))
  (match (map-get? waste-chain-custody { record-id: (get record-id state), sequence: seq })
    custody-record (merge state { max-seq: seq })
    state
  )
)

(define-private (calculate-recovery-rate (input uint) (output uint))
  (if (is-eq input u0)
    u0
    (/ (* output u100) input)
  )
)

(define-private (update-sustainability-metrics (generator-id uint) (disposed-qty uint) (recycled-qty uint))
  (let
    (
      (period "current")
      (current-metrics (default-to 
        { total-waste-generated: u0, recycled-quantity: u0, disposed-quantity: u0, recycling-rate: u0, sustainability-score: u0, last-updated: u0 }
        (map-get? sustainability-metrics { generator-id: generator-id, period: period })
      ))
      (new-recycled (+ (get recycled-quantity current-metrics) recycled-qty))
      (new-disposed (+ (get disposed-quantity current-metrics) disposed-qty))
      (total-processed (+ new-recycled new-disposed))
      (new-recycling-rate (if (> total-processed u0) (/ (* new-recycled u100) total-processed) u0))
    )
    (map-set sustainability-metrics
      { generator-id: generator-id, period: period }
      {
        total-waste-generated: (get total-waste-generated current-metrics),
        recycled-quantity: new-recycled,
        disposed-quantity: new-disposed,
        recycling-rate: new-recycling-rate,
        sustainability-score: (calculate-sustainability-score new-recycling-rate total-processed),
        last-updated: block-height
      }
    )
    (ok true)
  )
)

(define-private (calculate-sustainability-score (recycling-rate uint) (total-processed uint))
  (if (is-eq total-processed u0)
    u0
    (+ recycling-rate (if (> total-processed u1000) u10 u0))
  )
)

;; Read-only functions
(define-read-only (get-waste-generator (generator-id uint))
  (map-get? waste-generators { generator-id: generator-id })
)

(define-read-only (get-waste-facility (facility-id uint))
  (map-get? waste-facilities { facility-id: facility-id })
)

(define-read-only (get-waste-record (record-id uint))
  (map-get? waste-records { record-id: record-id })
)

(define-read-only (get-custody-record (record-id uint) (sequence uint))
  (map-get? waste-chain-custody { record-id: record-id, sequence: sequence })
)

(define-read-only (get-disposal-record (record-id uint))
  (map-get? disposal-records { record-id: record-id })
)

(define-read-only (get-recycling-record (record-id uint))
  (map-get? recycling-records { record-id: record-id })
)

(define-read-only (get-sustainability-metrics (generator-id uint) (period (string-ascii 20)))
  (map-get? sustainability-metrics { generator-id: generator-id, period: period })
)

(define-read-only (get-system-stats)
  {
    total-generators: (var-get next-generator-id),
    total-facilities: (var-get next-facility-id),
    total-records: (var-get next-record-id),
    total-waste-tracked: (var-get total-waste-tracked),
    total-recycled: (var-get total-recycled),
    system-active: (var-get system-active)
  }
)

;; System management
(define-public (toggle-system-status)
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (var-set system-active (not (var-get system-active)))
    (ok (var-get system-active))
  )
)


;; title: waste-tracker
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

