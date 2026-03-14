;; title: beach_cleaning_service_registry
;; version: 1.0.0
;; summary: Smart contract for Beach Cleaning Service Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-REGISTERED u409)
(define-constant ERR-INVALID-RATING u400)

(define-data-var service-counter uint u0)
(define-data-var admin principal tx-sender)

(define-map services
  { service-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 150),
    hourly-rate: uint,
    rating: uint,
    total-reviews: uint,
    active: bool,
    created-at: uint
  }
)

(define-map service-owners
  { owner: principal }
  { service-id: uint }
)

(define-map bookings
  { booking-id: uint }
  {
    service-id: uint,
    customer: principal,
    scheduled-block: uint,
    hours: uint,
    total-cost: uint,
    completed: bool
  }
)

(define-data-var booking-counter uint u0)

(define-public (register-service (name (string-ascii 100)) (location (string-ascii 150)) (hourly-rate uint))
  (let ((service-id (var-get service-counter)))
    (if (is-some (map-get? service-owners { owner: tx-sender }))
      (err ERR-ALREADY-REGISTERED)
      (begin
        (map-set services
          { service-id: service-id }
          {
            owner: tx-sender,
            name: name,
            location: location,
            hourly-rate: hourly-rate,
            rating: u0,
            total-reviews: u0,
            active: true,
            created-at: burn-block-height
          }
        )
        (map-set service-owners
          { owner: tx-sender }
          { service-id: service-id }
        )
        (var-set service-counter (+ service-id u1))
        (ok service-id)
      )
    )
  )
)

(define-public (deactivate-service (service-id uint))
  (let ((service (map-get? services { service-id: service-id })))
    (if (is-none service)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap! service (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (let ((current-service (unwrap! service (err ERR-NOT-FOUND))))
          (map-set services
            { service-id: service-id }
            (merge current-service { active: false })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (submit-review (service-id uint) (rating uint))
  (if (or (< rating u1) (> rating u5))
    (err ERR-INVALID-RATING)
    (let ((service (map-get? services { service-id: service-id })))
      (if (is-none service)
        (err ERR-NOT-FOUND)
        (let ((current-service (unwrap! service (err ERR-NOT-FOUND))))
          (let ((new-total (+ (get total-reviews current-service) u1)))
            (let ((new-rating (/ (+ (* (get rating current-service) (get total-reviews current-service)) rating) new-total)))
              (map-set services
                { service-id: service-id }
                (merge current-service { rating: new-rating, total-reviews: new-total })
              )
              (ok true)
            )
          )
        )
      )
    )
  )
)

(define-public (book-service (service-id uint) (hours uint) (scheduled-block uint))
  (let ((service (map-get? services { service-id: service-id })))
    (if (is-none service)
      (err ERR-NOT-FOUND)
      (let ((current-service (unwrap! service (err ERR-NOT-FOUND))))
        (let ((total-cost (* hours (get hourly-rate current-service))))
          (let ((booking-id (var-get booking-counter)))
            (map-set bookings
              { booking-id: booking-id }
              {
                service-id: service-id,
                customer: tx-sender,
                scheduled-block: scheduled-block,
                hours: hours,
                total-cost: total-cost,
                completed: false
              }
            )
            (var-set booking-counter (+ booking-id u1))
            (ok booking-id)
          )
        )
      )
    )
  )
)

(define-public (mark-booking-complete (booking-id uint))
  (let ((booking (map-get? bookings { booking-id: booking-id })))
    (if (is-none booking)
      (err ERR-NOT-FOUND)
      (let ((current-booking (unwrap! booking (err ERR-NOT-FOUND))))
        (let ((service-id (get service-id current-booking)))
          (let ((service (map-get? services { service-id: service-id })))
            (if (not (is-eq (get owner (unwrap! service (err ERR-NOT-FOUND))) tx-sender))
              (err ERR-UNAUTHORIZED)
              (begin
                (map-set bookings
                  { booking-id: booking-id }
                  (merge current-booking { completed: true })
                )
                (ok true)
              )
            )
          )
        )
      )
    )
  )
)

(define-read-only (get-service (service-id uint))
  (map-get? services { service-id: service-id })
)

(define-read-only (get-service-by-owner (owner principal))
  (map-get? service-owners { owner: owner })
)

(define-read-only (get-booking (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)
