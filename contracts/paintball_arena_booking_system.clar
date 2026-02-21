;; title: paintball_arena_booking_system
;; version: 1.0.0
;; summary: Smart contract for Paintball Arena Booking System

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-BOOKED u409)
(define-constant ERR-INVALID-TIME u400)
(define-constant ERR-INSUFFICIENT-BALANCE u402)

(define-data-var arena-fee uint u50000000)
(define-data-var total-bookings uint u0)

(define-map bookings
  { booking-id: uint }
  { customer: principal, arena-slot: (string-ascii 20), start-block: uint, end-block: uint, status: (string-ascii 10), price: uint }
)

(define-map arena-slots
  { slot-name: (string-ascii 20) }
  { capacity: uint, hourly-rate: uint, available: bool }
)

(define-map customer-bookings
  { customer: principal }
  { booking-ids: (list 50 uint) }
)

(define-public (register-arena-slot (slot-name (string-ascii 20)) (capacity uint) (hourly-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (map-set arena-slots
      { slot-name: slot-name }
      { capacity: capacity, hourly-rate: hourly-rate, available: true }
    )
    (ok true)
  )
)

(define-public (book-arena (slot-name (string-ascii 20)) (duration-blocks uint))
  (let
    (
      (slot (map-get? arena-slots { slot-name: slot-name }))
      (booking-id (+ (var-get total-bookings) u1))
      (cost (match slot
        slot-data (* (get hourly-rate slot-data) (/ duration-blocks u100))
        u0
      ))
    )
    (asserts! (is-some slot) (err ERR-NOT-FOUND))
    (asserts! (get available (unwrap! slot (err ERR-NOT-FOUND))) (err ERR-ALREADY-BOOKED))
    (asserts! (>= (stx-get-balance tx-sender) cost) (err ERR-INSUFFICIENT-BALANCE))
    (try! (stx-transfer? cost tx-sender CONTRACT-OWNER))
    (map-set bookings
      { booking-id: booking-id }
      { customer: tx-sender, arena-slot: slot-name, start-block: burn-block-height, end-block: (+ burn-block-height duration-blocks), status: "active", price: cost }
    )
    (var-set total-bookings booking-id)
    (ok booking-id)
  )
)

(define-public (cancel-booking (booking-id uint))
  (let
    (
      (booking (map-get? bookings { booking-id: booking-id }))
    )
    (asserts! (is-some booking) (err ERR-NOT-FOUND))
    (let
      (
        (booking-data (unwrap! booking (err ERR-NOT-FOUND)))
      )
      (asserts! (is-eq (get customer booking-data) tx-sender) (err ERR-UNAUTHORIZED))
      (map-set bookings
        { booking-id: booking-id }
        (merge booking-data { status: "cancelled" })
      )
      (ok true)
    )
  )
)

(define-public (complete-booking (booking-id uint))
  (let
    (
      (booking (map-get? bookings { booking-id: booking-id }))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (asserts! (is-some booking) (err ERR-NOT-FOUND))
    (let
      (
        (booking-data (unwrap! booking (err ERR-NOT-FOUND)))
      )
      (map-set bookings
        { booking-id: booking-id }
        (merge booking-data { status: "completed" })
      )
      (ok true)
    )
  )
)

(define-read-only (get-booking (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)

(define-read-only (get-arena-slot (slot-name (string-ascii 20)))
  (map-get? arena-slots { slot-name: slot-name })
)

(define-read-only (get-total-bookings)
  (var-get total-bookings)
)
