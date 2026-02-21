;; title: real_estate_property_management
;; version: 1.0.0
;; summary: Smart contract for Real Estate Property Management

(define-constant CONTRACT-OWNER tx-sender)

(define-constant ERR-NOT-FOUND (err u1))
(define-constant ERR-UNAUTHORIZED (err u2))
(define-constant ERR-INVALID-INPUT (err u3))
(define-constant ERR-PROPERTY-EXISTS (err u4))
(define-constant ERR-INSUFFICIENT-BALANCE (err u5))
(define-constant ERR-TENANT-EXISTS (err u6))

(define-data-var property-counter uint u0)
(define-data-var maintenance-counter uint u0)
(define-data-var rent-collector uint u0)

(define-map properties
  { property-id: uint }
  {
    owner: principal,
    address: (string-ascii 256),
    property-type: (string-ascii 50),
    value: uint,
    created-at: uint,
    is-available: bool
  }
)

(define-map tenants
  { property-id: uint, tenant-id: uint }
  {
    tenant-address: principal,
    rent-amount: uint,
    lease-start: uint,
    lease-end: uint,
    deposit-amount: uint,
    is-active: bool
  }
)

(define-map maintenance-requests
  { request-id: uint }
  {
    property-id: uint,
    description: (string-ascii 512),
    status: (string-ascii 20),
    requested-by: principal,
    estimated-cost: uint,
    created-at: uint,
    completed-at: uint
  }
)

(define-map property-rent-payments
  { property-id: uint, tenant-id: uint }
  {
    last-payment-date: uint,
    total-paid: uint,
    outstanding-balance: uint
  }
)

(define-map property-owners
  { owner: principal }
  {
    owned-properties: (list 100 uint),
    total-rent-collected: uint
  }
)

(define-read-only (get-property (property-id uint))
  (map-get? properties { property-id: property-id })
)

(define-read-only (get-tenant (property-id uint) (tenant-id uint))
  (map-get? tenants { property-id: property-id, tenant-id: tenant-id })
)

(define-read-only (get-maintenance-request (request-id uint))
  (map-get? maintenance-requests { request-id: request-id })
)

(define-read-only (get-rent-payment-status (property-id uint) (tenant-id uint))
  (map-get? property-rent-payments { property-id: property-id, tenant-id: tenant-id })
)

(define-read-only (get-owner-portfolio (owner principal))
  (map-get? property-owners { owner: owner })
)

(define-read-only (get-property-counter)
  (var-get property-counter)
)

(define-public (register-property (address (string-ascii 256)) (property-type (string-ascii 50)) (value uint))
  (let
    (
      (property-id (var-get property-counter))
      (current-block block-height)
    )
    (if (> value u0)
      (begin
        (map-set properties
          { property-id: property-id }
          {
            owner: tx-sender,
            address: address,
            property-type: property-type,
            value: value,
            created-at: current-block,
            is-available: true
          }
        )
        (var-set property-counter (+ property-id u1))
        (ok property-id)
      )
      ERR-INVALID-INPUT
    )
  )
)

(define-public (add-tenant (property-id uint) (tenant-address principal) (rent-amount uint) (lease-duration uint) (deposit-amount uint))
  (let
    (
      (property (map-get? properties { property-id: property-id }))
      (tenant-id (var-get maintenance-counter))
      (current-block block-height)
    )
    (match property
      property-data
      (if (is-eq (get owner property-data) tx-sender)
        (if (> rent-amount u0)
          (begin
            (map-set tenants
              { property-id: property-id, tenant-id: tenant-id }
              {
                tenant-address: tenant-address,
                rent-amount: rent-amount,
                lease-start: current-block,
                lease-end: (+ current-block lease-duration),
                deposit-amount: deposit-amount,
                is-active: true
              }
            )
            (map-set property-rent-payments
              { property-id: property-id, tenant-id: tenant-id }
              {
                last-payment-date: current-block,
                total-paid: u0,
                outstanding-balance: rent-amount
              }
            )
            (var-set maintenance-counter (+ tenant-id u1))
            (ok tenant-id)
          )
          ERR-INVALID-INPUT
        )
        ERR-UNAUTHORIZED
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (record-rent-payment (property-id uint) (tenant-id uint) (payment-amount uint))
  (let
    (
      (tenant (map-get? tenants { property-id: property-id, tenant-id: tenant-id }))
      (payment-record (map-get? property-rent-payments { property-id: property-id, tenant-id: tenant-id }))
      (current-block block-height)
    )
    (match tenant
      tenant-data
      (if (is-eq (get tenant-address tenant-data) tx-sender)
        (match payment-record
          payment-data
          (let
            (
              (new-balance (if (>= payment-amount (get outstanding-balance payment-data))
                u0
                (- (get outstanding-balance payment-data) payment-amount)
              ))
              (new-total (+ (get total-paid payment-data) payment-amount))
            )
            (begin
              (map-set property-rent-payments
                { property-id: property-id, tenant-id: tenant-id }
                {
                  last-payment-date: current-block,
                  total-paid: new-total,
                  outstanding-balance: new-balance
                }
              )
              (ok true)
            )
          )
          ERR-NOT-FOUND
        )
        ERR-UNAUTHORIZED
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (create-maintenance-request (property-id uint) (description (string-ascii 512)) (estimated-cost uint))
  (let
    (
      (property (map-get? properties { property-id: property-id }))
      (request-id (var-get maintenance-counter))
      (current-block block-height)
    )
    (match property
      property-data
      (begin
        (map-set maintenance-requests
          { request-id: request-id }
          {
            property-id: property-id,
            description: description,
            status: "open",
            requested-by: tx-sender,
            estimated-cost: estimated-cost,
            created-at: current-block,
            completed-at: u0
          }
        )
        (var-set maintenance-counter (+ request-id u1))
        (ok request-id)
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (update-maintenance-status (request-id uint) (new-status (string-ascii 20)))
  (let
    (
      (request (map-get? maintenance-requests { request-id: request-id }))
      (current-block block-height)
    )
    (match request
      request-data
      (let
        (
          (property-id (get property-id request-data))
          (property (map-get? properties { property-id: property-id }))
        )
        (match property
          property-data
          (if (is-eq (get owner property-data) tx-sender)
            (begin
              (map-set maintenance-requests
                { request-id: request-id }
                (merge request-data
                  {
                    status: new-status,
                    completed-at: (if (is-eq new-status "completed") current-block (get completed-at request-data))
                  }
                )
              )
              (ok true)
            )
            ERR-UNAUTHORIZED
          )
          ERR-NOT-FOUND
        )
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (update-property-value (property-id uint) (new-value uint))
  (let
    (
      (property (map-get? properties { property-id: property-id }))
    )
    (match property
      property-data
      (if (is-eq (get owner property-data) tx-sender)
        (if (> new-value u0)
          (begin
            (map-set properties
              { property-id: property-id }
              (merge property-data { value: new-value })
            )
            (ok true)
          )
          ERR-INVALID-INPUT
        )
        ERR-UNAUTHORIZED
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (set-property-availability (property-id uint) (is-available bool))
  (let
    (
      (property (map-get? properties { property-id: property-id }))
    )
    (match property
      property-data
      (if (is-eq (get owner property-data) tx-sender)
        (begin
          (map-set properties
            { property-id: property-id }
            (merge property-data { is-available: is-available })
          )
          (ok true)
        )
        ERR-UNAUTHORIZED
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (deactivate-tenant (property-id uint) (tenant-id uint))
  (let
    (
      (property (map-get? properties { property-id: property-id }))
      (tenant (map-get? tenants { property-id: property-id, tenant-id: tenant-id }))
    )
    (match property
      property-data
      (if (is-eq (get owner property-data) tx-sender)
        (match tenant
          tenant-data
          (begin
            (map-set tenants
              { property-id: property-id, tenant-id: tenant-id }
              (merge tenant-data { is-active: false })
            )
            (ok true)
          )
          ERR-NOT-FOUND
        )
        ERR-UNAUTHORIZED
      )
      ERR-NOT-FOUND
    )
  )
)
