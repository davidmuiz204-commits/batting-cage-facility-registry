;; title: batting_cage_facility_registry
;; version: 1.0.0
;; summary: Smart contract for Batting Cage Facility Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var facility-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map facilities
  { facility-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 200),
    num-cages: uint,
    hourly-rate: uint,
    created-at: uint,
    is-active: bool
  }
)

(define-map facility-bookings
  { booking-id: uint }
  {
    facility-id: uint,
    customer: principal,
    booking-date: uint,
    duration-hours: uint,
    total-cost: uint,
    is-confirmed: bool
  }
)

(define-map booking-counter
  { facility-id: uint }
  { count: uint }
)

(define-public (register-facility (name (string-ascii 100)) (location (string-ascii 200)) (num-cages uint) (hourly-rate uint))
  (let
    (
      (facility-id (+ (var-get facility-counter) u1))
    )
    (if (> num-cages u0)
      (begin
        (map-set facilities
          { facility-id: facility-id }
          {
            owner: tx-sender,
            name: name,
            location: location,
            num-cages: num-cages,
            hourly-rate: hourly-rate,
            created-at: burn-block-height,
            is-active: true
          }
        )
        (var-set facility-counter facility-id)
        (ok facility-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (book-cage (facility-id uint) (duration-hours uint))
  (let
    (
      (facility (map-get? facilities { facility-id: facility-id }))
      (counter (map-get? booking-counter { facility-id: facility-id }))
      (current-count (if (is-some counter) (get count (unwrap! counter (err ERR-NOT-FOUND))) u0))
      (booking-id (+ current-count u1))
      (cost (if (is-some facility) (* (get hourly-rate (unwrap! facility (err ERR-NOT-FOUND))) duration-hours) u0))
    )
    (match facility
      facility-data
      (if (get is-active facility-data)
        (begin
          (map-set facility-bookings
            { booking-id: booking-id }
            {
              facility-id: facility-id,
              customer: tx-sender,
              booking-date: burn-block-height,
              duration-hours: duration-hours,
              total-cost: cost,
              is-confirmed: false
            }
          )
          (map-set booking-counter { facility-id: facility-id } { count: booking-id })
          (ok booking-id)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (confirm-booking (booking-id uint) (facility-id uint))
  (let
    (
      (booking (map-get? facility-bookings { booking-id: booking-id }))
      (facility (map-get? facilities { facility-id: facility-id }))
    )
    (match booking
      booking-data
      (match facility
        facility-data
        (if (is-eq (get owner facility-data) tx-sender)
          (begin
            (map-set facility-bookings
              { booking-id: booking-id }
              (merge booking-data { is-confirmed: true })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-facility-status (facility-id uint) (is-active bool))
  (let
    (
      (facility (map-get? facilities { facility-id: facility-id }))
    )
    (match facility
      facility-data
      (if (is-eq (get owner facility-data) tx-sender)
        (begin
          (map-set facilities
            { facility-id: facility-id }
            (merge facility-data { is-active: is-active })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-facility (facility-id uint))
  (map-get? facilities { facility-id: facility-id })
)

(define-read-only (get-booking (booking-id uint))
  (map-get? facility-bookings { booking-id: booking-id })
)

(define-read-only (get-facility-count)
  (ok (var-get facility-counter))
)
