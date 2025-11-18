;; DigiShipping - Supply Chain Transparency Smart Contract
;; A blockchain-based cargo tracking and compliance system

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-already-exists (err u104))

;; Shipment status types
(define-constant status-created u1)
(define-constant status-in-transit u2)
(define-constant status-customs u3)
(define-constant status-delivered u4)
(define-constant status-disputed u5)

;; Data Variables
(define-data-var shipment-nonce uint u0)

;; Data Maps
(define-map shipments
  { shipment-id: uint }
  {
    cargo-dna: (string-ascii 64),
    origin: (string-ascii 100),
    destination: (string-ascii 100),
    shipper: principal,
    receiver: principal,
    carrier: principal,
    status: uint,
    escrow-amount: uint,
    temperature-min: int,
    temperature-max: int,
    created-at: uint,
    delivered-at: (optional uint)
  }
)

(define-map custody-chain
  { shipment-id: uint, checkpoint: uint }
  {
    location: (string-ascii 100),
    temperature: int,
    timestamp: uint,
    custodian: principal,
    verified: bool
  }
)

(define-map compliance-docs
  { shipment-id: uint, doc-type: (string-ascii 50) }
  {
    doc-hash: (string-ascii 64),
    issuer: principal,
    verified: bool,
    timestamp: uint
  }
)

(define-map shipment-checkpoints
  { shipment-id: uint }
  { checkpoint-count: uint }
)

;; Read-only functions
(define-read-only (get-shipment (shipment-id uint))
  (ok (map-get? shipments { shipment-id: shipment-id }))
)

(define-read-only (get-custody-record (shipment-id uint) (checkpoint uint))
  (ok (map-get? custody-chain { shipment-id: shipment-id, checkpoint: checkpoint }))
)

(define-read-only (get-compliance-doc (shipment-id uint) (doc-type (string-ascii 50)))
  (ok (map-get? compliance-docs { shipment-id: shipment-id, doc-type: doc-type }))
)

(define-read-only (get-checkpoint-count (shipment-id uint))
  (default-to u0 (get checkpoint-count (map-get? shipment-checkpoints { shipment-id: shipment-id })))
)

;; Public functions

;; Create a new shipment with cargo DNA fingerprint
(define-public (create-shipment
    (cargo-dna (string-ascii 64))
    (origin (string-ascii 100))
    (destination (string-ascii 100))
    (receiver principal)
    (carrier principal)
    (escrow-amount uint)
    (temp-min int)
    (temp-max int))
  (let
    (
      (shipment-id (+ (var-get shipment-nonce) u1))
    )
    (asserts! (> escrow-amount u0) err-invalid-status)
    
    (map-set shipments
      { shipment-id: shipment-id }
      {
        cargo-dna: cargo-dna,
        origin: origin,
        destination: destination,
        shipper: tx-sender,
        receiver: receiver,
        carrier: carrier,
        status: status-created,
        escrow-amount: escrow-amount,
        temperature-min: temp-min,
        temperature-max: temp-max,
        created-at: block-height,
        delivered-at: none
      }
    )
    
    (map-set shipment-checkpoints
      { shipment-id: shipment-id }
      { checkpoint-count: u0 }
    )
    
    (var-set shipment-nonce shipment-id)
    (ok shipment-id)
  )
)

;; Add custody checkpoint with sensor data
(define-public (add-checkpoint
    (shipment-id uint)
    (location (string-ascii 100))
    (temperature int))
  (let
    (
      (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id }) err-not-found))
      (current-checkpoint (get-checkpoint-count shipment-id))
      (new-checkpoint (+ current-checkpoint u1))
    )
    (asserts! (or 
      (is-eq tx-sender (get carrier shipment))
      (is-eq tx-sender (get shipper shipment))) 
      err-unauthorized)
    
    (map-set custody-chain
      { shipment-id: shipment-id, checkpoint: new-checkpoint }
      {
        location: location,
        temperature: temperature,
        timestamp: block-height,
        custodian: tx-sender,
        verified: false
      }
    )
    
    (map-set shipment-checkpoints
      { shipment-id: shipment-id }
      { checkpoint-count: new-checkpoint }
    )
    
    (ok new-checkpoint)
  )
)

;; Update shipment status
(define-public (update-status (shipment-id uint) (new-status uint))
  (let
    (
      (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id }) err-not-found))
    )
    (asserts! (or 
      (is-eq tx-sender (get carrier shipment))
      (is-eq tx-sender (get shipper shipment))) 
      err-unauthorized)
    (asserts! (<= new-status status-disputed) err-invalid-status)
    
    (map-set shipments
      { shipment-id: shipment-id }
      (merge shipment { status: new-status })
    )
    (ok true)
  )
)

;; Add compliance documentation
(define-public (add-compliance-doc
    (shipment-id uint)
    (doc-type (string-ascii 50))
    (doc-hash (string-ascii 64)))
  (let
    (
      (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id }) err-not-found))
    )
    (asserts! (or 
      (is-eq tx-sender (get carrier shipment))
      (is-eq tx-sender (get shipper shipment))
      (is-eq tx-sender contract-owner))
      err-unauthorized)
    
    (map-set compliance-docs
      { shipment-id: shipment-id, doc-type: doc-type }
      {
        doc-hash: doc-hash,
        issuer: tx-sender,
        verified: false,
        timestamp: block-height
      }
    )
    (ok true)
  )
)

;; Verify checkpoint data (by authorized validator)
(define-public (verify-checkpoint (shipment-id uint) (checkpoint uint))
  (let
    (
      (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id }) err-not-found))
      (checkpoint-data (unwrap! (map-get? custody-chain 
        { shipment-id: shipment-id, checkpoint: checkpoint }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set custody-chain
      { shipment-id: shipment-id, checkpoint: checkpoint }
      (merge checkpoint-data { verified: true })
    )
    (ok true)
  )
)

;; Mark shipment as delivered and release escrow
(define-public (complete-delivery (shipment-id uint))
  (let
    (
      (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get receiver shipment)) err-unauthorized)
    (asserts! (is-eq (get status shipment) status-in-transit) err-invalid-status)
    
    (map-set shipments
      { shipment-id: shipment-id }
      (merge shipment { 
        status: status-delivered,
        delivered-at: (some block-height)
      })
    )
    
    ;; In production, this would trigger escrow payment release
    (ok true)
  )
)

;; Dispute shipment (for insurance claims)
(define-public (dispute-shipment (shipment-id uint))
  (let
    (
      (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id }) err-not-found))
    )
    (asserts! (or 
      (is-eq tx-sender (get shipper shipment))
      (is-eq tx-sender (get receiver shipment)))
      err-unauthorized)
    
    (map-set shipments
      { shipment-id: shipment-id }
      (merge shipment { status: status-disputed })
    )
    (ok true)
  )
)