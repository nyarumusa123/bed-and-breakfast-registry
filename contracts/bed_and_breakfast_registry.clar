;; title: bed_and_breakfast_registry
;; version: 1.0.0
;; summary: Smart contract for Bed and Breakfast Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-map listings
  { id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 100),
    price-per-night: uint,
    available-rooms: uint,
    created-at: uint,
    is-active: bool
  }
)

(define-map reviews
  { listing-id: uint, review-id: uint }
  {
    reviewer: principal,
    rating: uint,
    comment: (string-ascii 256),
    created-at: uint
  }
)

(define-map bookings
  { booking-id: uint }
  {
    listing-id: uint,
    guest: principal,
    check-in: uint,
    check-out: uint,
    total-price: uint,
    status: (string-ascii 20)
  }
)

(define-data-var next-listing-id uint u1)
(define-data-var next-booking-id uint u1)
(define-data-var next-review-id uint u0)

(define-public (register-listing (name (string-ascii 100)) (location (string-ascii 100)) (price-per-night uint) (available-rooms uint))
  (let ((listing-id (var-get next-listing-id)))
    (if (and (> price-per-night u0) (> available-rooms u0))
      (begin
        (map-set listings
          { id: listing-id }
          {
            owner: tx-sender,
            name: name,
            location: location,
            price-per-night: price-per-night,
            available-rooms: available-rooms,
            created-at: burn-block-height,
            is-active: true
          }
        )
        (var-set next-listing-id (+ listing-id u1))
        (ok listing-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (create-booking (listing-id uint) (check-in uint) (check-out uint))
  (let ((listing (map-get? listings { id: listing-id })))
    (match listing
      property
      (let ((nights (- check-out check-in)) (total-price (* nights (get price-per-night property))) (booking-id (var-get next-booking-id)))
        (if (and (> nights u0) (get is-active property))
          (begin
            (map-set bookings
              { booking-id: booking-id }
              {
                listing-id: listing-id,
                guest: tx-sender,
                check-in: check-in,
                check-out: check-out,
                total-price: total-price,
                status: "confirmed"
              }
            )
            (var-set next-booking-id (+ booking-id u1))
            (ok booking-id)
          )
          (err ERR-INVALID-INPUT)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (add-review (listing-id uint) (rating uint) (comment (string-ascii 256)))
  (let ((listing (map-get? listings { id: listing-id })) (review-id (var-get next-review-id)))
    (match listing
      property
      (if (and (>= rating u1) (<= rating u5))
        (begin
          (map-set reviews
            { listing-id: listing-id, review-id: review-id }
            {
              reviewer: tx-sender,
              rating: rating,
              comment: comment,
              created-at: burn-block-height
            }
          )
          (var-set next-review-id (+ review-id u1))
          (ok review-id)
        )
        (err ERR-INVALID-INPUT)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-listing (listing-id uint))
  (let ((listing (map-get? listings { id: listing-id })))
    (match listing
      property
      (if (is-eq (get owner property) tx-sender)
        (begin
          (map-set listings
            { id: listing-id }
            (merge property { is-active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-listing (listing-id uint))
  (map-get? listings { id: listing-id })
)

(define-read-only (get-booking (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)

(define-read-only (get-review (listing-id uint) (review-id uint))
  (map-get? reviews { listing-id: listing-id, review-id: review-id })
)
