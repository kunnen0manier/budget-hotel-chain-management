;; title: budget_hotel_chain_management
;; version: 1.0.0
;; summary: Smart contract for Budget Hotel Chain Management

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INSUFFICIENT-FUNDS u402)

(define-data-var next-hotel-id uint u0)
(define-data-var next-booking-id uint u0)
(define-data-var total-revenue uint u0)

(define-map hotels
  { hotel-id: uint }
  {
    name: (string-ascii 50),
    location: (string-ascii 100),
    total-rooms: uint,
    available-rooms: uint,
    price-per-night: uint,
    owner: principal,
    created-at: uint
  }
)

(define-map bookings
  { booking-id: uint }
  {
    hotel-id: uint,
    guest: principal,
    check-in: uint,
    check-out: uint,
    total-cost: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map room-inventory
  { hotel-id: uint }
  { booked-rooms: uint, available-rooms: uint }
)

(define-map guest-history
  { guest: principal }
  { total-bookings: uint, total-spent: uint }
)

(define-public (register-hotel (name (string-ascii 50)) (location (string-ascii 100)) (rooms uint) (price uint))
  (let ((hotel-id (var-get next-hotel-id)))
    (if (or (is-eq rooms u0) (is-eq price u0))
      (err ERR-INVALID-INPUT)
      (begin
        (map-set hotels { hotel-id: hotel-id } {
          name: name,
          location: location,
          total-rooms: rooms,
          available-rooms: rooms,
          price-per-night: price,
          owner: tx-sender,
          created-at: burn-block-height
        })
        (map-set room-inventory { hotel-id: hotel-id } {
          booked-rooms: u0,
          available-rooms: rooms
        })
        (var-set next-hotel-id (+ hotel-id u1))
        (ok hotel-id)
      )
    )
  )
)

(define-public (book-room (hotel-id uint) (nights uint))
  (let (
    (hotel (map-get? hotels { hotel-id: hotel-id }))
    (booking-id (var-get next-booking-id))
  )
    (match hotel
      hotel-data
        (let (
          (inventory (map-get? room-inventory { hotel-id: hotel-id }))
          (cost (* nights (get price-per-night hotel-data)))
        )
          (match inventory
            inv-data
              (if (> (get available-rooms inv-data) u0)
                (begin
                  (map-set bookings { booking-id: booking-id } {
                    hotel-id: hotel-id,
                    guest: tx-sender,
                    check-in: burn-block-height,
                    check-out: (+ burn-block-height nights),
                    total-cost: cost,
                    status: "confirmed",
                    created-at: burn-block-height
                  })
                  (map-set room-inventory { hotel-id: hotel-id } {
                    booked-rooms: (+ (get booked-rooms inv-data) u1),
                    available-rooms: (- (get available-rooms inv-data) u1)
                  })
                  (map-set guest-history { guest: tx-sender } {
                    total-bookings: (+ (get total-bookings (default-to { total-bookings: u0, total-spent: u0 } (map-get? guest-history { guest: tx-sender }))) u1),
                    total-spent: (+ (get total-spent (default-to { total-bookings: u0, total-spent: u0 } (map-get? guest-history { guest: tx-sender }))) cost)
                  })
                  (var-set total-revenue (+ (var-get total-revenue) cost))
                  (var-set next-booking-id (+ booking-id u1))
                  (ok booking-id)
                )
                (err ERR-INSUFFICIENT-FUNDS)
              )
            (err ERR-NOT-FOUND)
          )
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (cancel-booking (booking-id uint))
  (let ((booking (map-get? bookings { booking-id: booking-id })))
    (match booking
      booking-data
        (if (is-eq (get guest booking-data) tx-sender)
          (begin
            (map-set bookings { booking-id: booking-id } (merge booking-data { status: "cancelled" }))
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-room-availability (hotel-id uint) (available uint))
  (let ((hotel (map-get? hotels { hotel-id: hotel-id })))
    (match hotel
      hotel-data
        (if (is-eq (get owner hotel-data) tx-sender)
          (begin
            (map-set hotels { hotel-id: hotel-id } (merge hotel-data { available-rooms: available }))
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-hotel (hotel-id uint))
  (map-get? hotels { hotel-id: hotel-id })
)

(define-read-only (get-booking (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)

(define-read-only (get-guest-history (guest principal))
  (map-get? guest-history { guest: guest })
)
