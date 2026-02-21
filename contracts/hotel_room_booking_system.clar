;; title: hotel_room_booking_system
;; version: 1.0.0
;; summary: Smart contract for Hotel Room Booking System

(define-constant contract-owner tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-ROOM-UNAVAILABLE (err u1001))
(define-constant ERR-INVALID-DATES (err u1002))
(define-constant ERR-BOOKING-EXISTS (err u1003))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u1004))
(define-constant ERR-NOT-OWNER (err u1005))
(define-constant ERR-INVALID-ROOM (err u1006))

(define-data-var next-booking-id uint u0)
(define-data-var next-room-id uint u0)
(define-data-var contract-balance uint u0)

(define-map rooms
  { room-id: uint }
  {
    room-number: (string-ascii 10),
    room-type: (string-ascii 20),
    price-per-night: uint,
    max-guests: uint,
    is-available: bool,
    created-at: uint
  }
)

(define-map bookings
  { booking-id: uint }
  {
    room-id: uint,
    guest-address: principal,
    check-in-block: uint,
    check-out-block: uint,
    total-nights: uint,
    total-price: uint,
    status: (string-ascii 15),
    created-at: uint
  }
)

(define-map room-bookings
  { room-id: uint, block-height: uint }
  { is-booked: bool }
)

(define-map guest-bookings
  { guest-address: principal, booking-index: uint }
  { booking-id: uint }
)

(define-read-only (get-room (room-id uint))
  (map-get? rooms { room-id: room-id })
)

(define-read-only (get-booking (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)

(define-read-only (is-room-available (room-id uint) (check-in uint) (check-out uint))
  (let (
    (room (map-get? rooms { room-id: room-id }))
  )
    (if (is-none room)
      false
      (let (
        (room-data (unwrap-panic room))
        (is-available (get is-available room-data))
      )
        (and is-available true)
      )
    )
  )
)

(define-read-only (get-contract-balance)
  (var-get contract-balance)
)

(define-read-only (get-next-booking-id)
  (var-get next-booking-id)
)

(define-read-only (get-next-room-id)
  (var-get next-room-id)
)

(define-public (create-room (room-number (string-ascii 10)) (room-type (string-ascii 20)) (price-per-night uint) (max-guests uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) ERR-NOT-OWNER)
    (asserts! (> price-per-night u0) ERR-INVALID-ROOM)
    (let (
      (new-room-id (var-get next-room-id))
    )
      (map-insert rooms
        { room-id: new-room-id }
        {
          room-number: room-number,
          room-type: room-type,
          price-per-night: price-per-night,
          max-guests: max-guests,
          is-available: true,
          created-at: burn-block-height
        }
      )
      (var-set next-room-id (+ new-room-id u1))
      (ok new-room-id)
    )
  )
)

(define-public (book-room (room-id uint) (check-in-block uint) (check-out-block uint) (guest-name (string-ascii 50)))
  (let (
    (room (unwrap! (map-get? rooms { room-id: room-id }) ERR-INVALID-ROOM))
    (price-per-night (get price-per-night room))
    (nights (/ (- check-out-block check-in-block) u144))
    (total-price (* price-per-night nights))
    (new-booking-id (var-get next-booking-id))
  )
    (asserts! (> check-out-block check-in-block) ERR-INVALID-DATES)
    (asserts! (get is-available room) ERR-ROOM-UNAVAILABLE)
    (asserts! (> total-price u0) ERR-INVALID-DATES)
    
    (map-insert bookings
      { booking-id: new-booking-id }
      {
        room-id: room-id,
        guest-address: tx-sender,
        check-in-block: check-in-block,
        check-out-block: check-out-block,
        total-nights: nights,
        total-price: total-price,
        status: "confirmed",
        created-at: burn-block-height
      }
    )
    
    (map-set room-bookings
      { room-id: room-id, block-height: check-in-block }
      { is-booked: true }
    )
    
    (var-set next-booking-id (+ new-booking-id u1))
    (var-set contract-balance (+ (var-get contract-balance) total-price))
    
    (ok new-booking-id)
  )
)

(define-public (cancel-booking (booking-id uint))
  (let (
    (booking (unwrap! (map-get? bookings { booking-id: booking-id }) ERR-NOT-FOUND))
    (guest (get guest-address booking))
    (room-id (get room-id booking))
    (total-price (get total-price booking))
    (status (get status booking))
  )
    (asserts! (is-eq tx-sender guest) ERR-UNAUTHORIZED)
    (asserts! (is-eq status "confirmed") ERR-INVALID-DATES)
    
    (map-set bookings
      { booking-id: booking-id }
      (merge booking { status: "cancelled" })
    )
    
    (var-set contract-balance (- (var-get contract-balance) total-price))
    
    (ok true)
  )
)

(define-public (update-room-availability (room-id uint) (is-available bool))
  (begin
    (asserts! (is-eq tx-sender contract-owner) ERR-NOT-OWNER)
    (let (
      (room (unwrap! (map-get? rooms { room-id: room-id }) ERR-INVALID-ROOM))
    )
      (map-set rooms
        { room-id: room-id }
        (merge room { is-available: is-available })
      )
      (ok true)
    )
  )
)

(define-public (checkout-guest (booking-id uint))
  (let (
    (booking (unwrap! (map-get? bookings { booking-id: booking-id }) ERR-NOT-FOUND))
    (status (get status booking))
  )
    (asserts! (is-eq tx-sender contract-owner) ERR-NOT-OWNER)
    (asserts! (is-eq status "confirmed") ERR-INVALID-DATES)
    
    (map-set bookings
      { booking-id: booking-id }
      (merge booking { status: "checked-out" })
    )
    
    (ok true)
  )
)
