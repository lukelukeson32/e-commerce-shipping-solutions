(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-rate (err u103))

(define-map shipments
  { shipment-id: uint }
  {
    merchant: principal,
    carrier: (string-ascii 30),
    tracking-number: (string-ascii 50),
    origin-zip: (string-ascii 10),
    destination-zip: (string-ascii 10),
    weight: uint,
    rate: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map carrier-rates
  { carrier: (string-ascii 30), service-type: (string-ascii 30) }
  {
    base-rate: uint,
    per-pound-rate: uint,
    active: bool
  }
)

(define-data-var shipment-nonce uint u0)

(define-read-only (get-shipment (shipment-id uint))
  (map-get? shipments { shipment-id: shipment-id })
)

(define-read-only (get-carrier-rate (carrier (string-ascii 30)) (service-type (string-ascii 30)))
  (map-get? carrier-rates { carrier: carrier, service-type: service-type })
)

(define-public (set-carrier-rate (carrier (string-ascii 30)) (service-type (string-ascii 30)) (base-rate uint) (per-pound-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> base-rate u0) err-invalid-rate)
    (map-set carrier-rates
      { carrier: carrier, service-type: service-type }
      { base-rate: base-rate, per-pound-rate: per-pound-rate, active: true }
    )
    (ok true)
  )
)

(define-public (create-shipment (carrier (string-ascii 30)) (origin-zip (string-ascii 10)) (destination-zip (string-ascii 10)) (weight uint) (rate uint))
  (let
    (
      (new-id (+ (var-get shipment-nonce) u1))
      (tracking (concat carrier (concat "-" (uint-to-ascii new-id))))
    )
    (map-set shipments
      { shipment-id: new-id }
      {
        merchant: tx-sender,
        carrier: carrier,
        tracking-number: tracking,
        origin-zip: origin-zip,
        destination-zip: destination-zip,
        weight: weight,
        rate: rate,
        status: "created",
        created-at: stacks-block-height
      }
    )
    (var-set shipment-nonce new-id)
    (ok new-id)
  )
)

(define-public (update-shipment-status (shipment-id uint) (new-status (string-ascii 20)))
  (let
    (
      (shipment (unwrap! (map-get? shipments { shipment-id: shipment-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get merchant shipment)) err-unauthorized)
    (map-set shipments
      { shipment-id: shipment-id }
      (merge shipment { status: new-status })
    )
    (ok true)
  )
)

(define-private (uint-to-ascii (value uint))
  (if (<= value u9)
    (unwrap-panic (element-at "0123456789" value))
    "0"
  )
)

