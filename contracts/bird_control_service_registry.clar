;; title: bird_control_service_registry
;; version: 1.0.0
;; summary: Smart contract for Bird Control Service Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-DUPLICATE u409)
(define-constant ERR-INVALID-INPUT u400)

(define-map services
  { service-id: uint }
  {
    provider: principal,
    name: (string-ascii 100),
    description: (string-ascii 255),
    rate-per-visit: uint,
    is-active: bool,
    created-at: uint,
    service-count: uint
  }
)

(define-map service-providers
  { provider: principal }
  {
    company-name: (string-ascii 100),
    license-number: (string-ascii 50),
    is-certified: bool,
    total-services: uint,
    registered-at: uint
  }
)

(define-map customer-bookings
  { booking-id: uint }
  {
    customer: principal,
    service-id: uint,
    scheduled-height: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-data-var service-counter uint u0)
(define-data-var booking-counter uint u0)

(define-public (register-provider (company-name (string-ascii 100)) (license-number (string-ascii 50)))
  (let ((provider tx-sender))
    (if (is-some (map-get? service-providers { provider: provider }))
      (err ERR-DUPLICATE)
      (begin
        (map-set service-providers
          { provider: provider }
          {
            company-name: company-name,
            license-number: license-number,
            is-certified: false,
            total-services: u0,
            registered-at: burn-block-height
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (add-service (name (string-ascii 100)) (description (string-ascii 255)) (rate-per-visit uint))
  (let (
    (provider tx-sender)
    (service-id (+ (var-get service-counter) u1))
  )
    (if (is-none (map-get? service-providers { provider: provider }))
      (err ERR-UNAUTHORIZED)
      (begin
        (map-set services
          { service-id: service-id }
          {
            provider: provider,
            name: name,
            description: description,
            rate-per-visit: rate-per-visit,
            is-active: true,
            created-at: burn-block-height,
            service-count: u0
          }
        )
        (var-set service-counter service-id)
        (ok service-id)
      )
    )
  )
)

(define-public (book-service (service-id uint) (scheduled-height uint))
  (let (
    (booking-id (+ (var-get booking-counter) u1))
    (customer tx-sender)
  )
    (if (is-none (map-get? services { service-id: service-id }))
      (err ERR-NOT-FOUND)
      (begin
        (map-set customer-bookings
          { booking-id: booking-id }
          {
            customer: customer,
            service-id: service-id,
            scheduled-height: scheduled-height,
            status: "pending",
            created-at: burn-block-height
          }
        )
        (var-set booking-counter booking-id)
        (ok booking-id)
      )
    )
  )
)

(define-public (update-booking-status (booking-id uint) (new-status (string-ascii 20)))
  (let ((booking (map-get? customer-bookings { booking-id: booking-id })))
    (if (is-none booking)
      (err ERR-NOT-FOUND)
      (let ((booking-data (unwrap-panic booking)))
        (if (not (is-eq (get provider (unwrap-panic (map-get? services { service-id: (get service-id booking-data) }))) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set customer-bookings
              { booking-id: booking-id }
              (merge booking-data { status: new-status })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (deactivate-service (service-id uint))
  (let ((service (map-get? services { service-id: service-id })))
    (if (is-none service)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get provider (unwrap-panic service)) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set services
            { service-id: service-id }
            (merge (unwrap-panic service) { is-active: false })
          )
          (ok true)
        )
      )
    )
  )
)

(define-read-only (get-service (service-id uint))
  (map-get? services { service-id: service-id })
)

(define-read-only (get-provider (provider principal))
  (map-get? service-providers { provider: provider })
)

(define-read-only (get-booking (booking-id uint))
  (map-get? customer-bookings { booking-id: booking-id })
)
