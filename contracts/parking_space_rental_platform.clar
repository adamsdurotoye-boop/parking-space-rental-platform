;; title: parking_space_rental_platform
;; version: 1.0.0
;; summary: Smart contract for Parking Space Rental Platform

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-RENTED (err u102))
(define-constant ERR-INVALID-DURATION (err u103))
(define-constant ERR-INSUFFICIENT-FUNDS (err u104))
(define-constant ERR-RENTAL-NOT-EXPIRED (err u105))
(define-constant ERR-NOT-OWNER (err u106))

(define-data-var next-space-id uint u1)
(define-data-var next-rental-id uint u1)
(define-data-var platform-fee-percent uint u5)

(define-map parking-spaces
  { space-id: uint }
  {
    owner: principal,
    location: (string-ascii 100),
    price-per-hour: uint,
    is-available: bool,
    created-at: uint
  }
)

(define-map parking-rentals
  { rental-id: uint }
  {
    space-id: uint,
    renter: principal,
    rental-start: uint,
    rental-duration: uint,
    total-cost: uint,
    is-active: bool,
    is-paid: bool
  }
)

(define-map space-owner-lookup
  { owner: principal }
  { space-ids: (list 100 uint) }
)

(define-map rental-history
  { renter: principal }
  { rental-ids: (list 100 uint) }
)

(define-read-only (get-parking-space (space-id uint))
  (map-get? parking-spaces { space-id: space-id })
)

(define-read-only (get-rental-details (rental-id uint))
  (map-get? parking-rentals { rental-id: rental-id })
)

(define-read-only (get-next-space-id)
  (var-get next-space-id)
)

(define-read-only (get-next-rental-id)
  (var-get next-rental-id)
)

(define-read-only (get-platform-fee-percent)
  (var-get platform-fee-percent)
)

(define-read-only (is-space-available (space-id uint))
  (match (get-parking-space space-id)
    space (get is-available space)
    false
  )
)

(define-public (register-parking-space (location (string-ascii 100)) (price-per-hour uint))
  (let
    (
      (space-id (var-get next-space-id))
    )
    (if (is-eq price-per-hour u0)
      (err u103)
      (begin
        (map-insert parking-spaces
          { space-id: space-id }
          {
            owner: tx-sender,
            location: location,
            price-per-hour: price-per-hour,
            is-available: true,
            created-at: burn-block-height
          }
        )
        (var-set next-space-id (+ space-id u1))
        (ok space-id)
      )
    )
  )
)

(define-public (rent-parking-space (space-id uint) (duration-hours uint))
  (let
    (
      (space (unwrap! (get-parking-space space-id) ERR-NOT-FOUND))
      (rental-id (var-get next-rental-id))
      (total-cost (* (get price-per-hour space) duration-hours))
      (platform-fee (/ (* total-cost (var-get platform-fee-percent)) u100))
      (owner-receives (- total-cost platform-fee))
    )
    (if (not (get is-available space))
      (err u102)
      (if (is-eq duration-hours u0)
        (err u103)
        (if (< (stx-get-balance tx-sender) total-cost)
          (err u104)
          (begin
            (try! (stx-transfer? total-cost tx-sender (get owner space)))
            (map-insert parking-rentals
              { rental-id: rental-id }
              {
                space-id: space-id,
                renter: tx-sender,
                rental-start: burn-block-height,
                rental-duration: duration-hours,
                total-cost: total-cost,
                is-active: true,
                is-paid: true
              }
            )
            (map-set parking-spaces
              { space-id: space-id }
              (merge space { is-available: false })
            )
            (var-set next-rental-id (+ rental-id u1))
            (ok rental-id)
          )
        )
      )
    )
  )
)

(define-public (complete-rental (rental-id uint))
  (let
    (
      (rental (unwrap! (get-rental-details rental-id) ERR-NOT-FOUND))
      (space (unwrap! (get-parking-space (get space-id rental)) ERR-NOT-FOUND))
      (rental-end-block (+ (get rental-start rental) (get rental-duration rental)))
    )
    (if (not (is-eq tx-sender (get renter rental)))
      (err u100)
      (if (< burn-block-height rental-end-block)
        (err u105)
        (begin
          (map-set parking-rentals
            { rental-id: rental-id }
            (merge rental { is-active: false })
          )
          (map-set parking-spaces
            { space-id: (get space-id rental) }
            (merge space { is-available: true })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (update-space-price (space-id uint) (new-price uint))
  (let
    (
      (space (unwrap! (get-parking-space space-id) ERR-NOT-FOUND))
    )
    (if (not (is-eq tx-sender (get owner space)))
      (err u106)
      (if (is-eq new-price u0)
        (err u103)
        (begin
          (map-set parking-spaces
            { space-id: space-id }
            (merge space { price-per-hour: new-price })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (set-platform-fee (fee-percent uint))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    (err u100)
    (if (> fee-percent u50)
      (err u103)
      (begin
        (var-set platform-fee-percent fee-percent)
        (ok true)
      )
    )
  )
)

(define-public (delist-parking-space (space-id uint))
  (let
    (
      (space (unwrap! (get-parking-space space-id) ERR-NOT-FOUND))
    )
    (if (not (is-eq tx-sender (get owner space)))
      (err u106)
      (begin
        (map-set parking-spaces
          { space-id: space-id }
          (merge space { is-available: false })
        )
        (ok true)
      )
    )
  )
)
