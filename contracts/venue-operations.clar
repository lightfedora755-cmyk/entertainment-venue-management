(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-booking-conflict (err u103))
(define-constant err-invalid-status (err u104))

(define-map event-bookings
  { booking-id: uint }
  {
    event-name: (string-utf8 100),
    organizer: principal,
    venue-manager: principal,
    event-date: uint,
    capacity: uint,
    ticket-price: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map venue-operations
  { operation-id: uint }
  {
    booking-id: uint,
    operation-type: (string-ascii 30),
    staff-assigned: principal,
    cost: uint,
    completed: bool,
    notes: (string-utf8 200)
  }
)

(define-map concession-sales
  { booking-id: uint, item-type: (string-ascii 30) }
  {
    quantity-sold: uint,
    unit-price: uint,
    total-revenue: uint,
    staff-member: principal
  }
)

(define-map performance-metrics
  { booking-id: uint }
  {
    attendance: uint,
    total-revenue: uint,
    concession-revenue: uint,
    operating-costs: uint,
    satisfaction-score: uint,
    recorded-at: uint
  }
)

(define-data-var next-booking-id uint u1)
(define-data-var next-operation-id uint u1)

(define-public (create-booking (event-name (string-utf8 100)) (organizer principal) (event-date uint) (capacity uint) (ticket-price uint))
  (let ((booking-id (var-get next-booking-id)))
    (begin
      (map-set event-bookings
        { booking-id: booking-id }
        {
          event-name: event-name,
          organizer: organizer,
          venue-manager: tx-sender,
          event-date: event-date,
          capacity: capacity,
          ticket-price: ticket-price,
          status: "confirmed",
          created-at: stacks-block-height
        }
      )
      (var-set next-booking-id (+ booking-id u1))
      (ok booking-id)
    )
  )
)

(define-public (schedule-operation (booking-id uint) (operation-type (string-ascii 30)) (staff-assigned principal) (cost uint) (notes (string-utf8 200)))
  (let ((operation-id (var-get next-operation-id)))
    (if (is-some (map-get? event-bookings { booking-id: booking-id }))
      (begin
        (map-set venue-operations
          { operation-id: operation-id }
          {
            booking-id: booking-id,
            operation-type: operation-type,
            staff-assigned: staff-assigned,
            cost: cost,
            completed: false,
            notes: notes
          }
        )
        (var-set next-operation-id (+ operation-id u1))
        (ok operation-id)
      )
      err-not-found
    )
  )
)

(define-public (record-concession-sale (booking-id uint) (item-type (string-ascii 30)) (quantity uint) (unit-price uint))
  (if (is-some (map-get? event-bookings { booking-id: booking-id }))
    (let (
      (current-sales (default-to { quantity-sold: u0, unit-price: u0, total-revenue: u0, staff-member: tx-sender }
                       (map-get? concession-sales { booking-id: booking-id, item-type: item-type })))
      (new-revenue (* quantity unit-price))
      )
      (begin
        (map-set concession-sales
          { booking-id: booking-id, item-type: item-type }
          {
            quantity-sold: (+ (get quantity-sold current-sales) quantity),
            unit-price: unit-price,
            total-revenue: (+ (get total-revenue current-sales) new-revenue),
            staff-member: tx-sender
          }
        )
        (ok true)
      )
    )
    err-not-found
  )
)

(define-public (complete-operation (operation-id uint))
  (match (map-get? venue-operations { operation-id: operation-id })
    operation (if (or (is-eq tx-sender (get staff-assigned operation)) (is-eq tx-sender contract-owner))
      (begin
        (map-set venue-operations
          { operation-id: operation-id }
          (merge operation { completed: true })
        )
        (ok true)
      )
      err-unauthorized
    )
    err-not-found
  )
)

(define-public (record-performance (booking-id uint) (attendance uint) (total-revenue uint) (concession-revenue uint) (operating-costs uint) (satisfaction-score uint))
  (if (is-some (map-get? event-bookings { booking-id: booking-id }))
    (begin
      (map-set performance-metrics
        { booking-id: booking-id }
        {
          attendance: attendance,
          total-revenue: total-revenue,
          concession-revenue: concession-revenue,
          operating-costs: operating-costs,
          satisfaction-score: satisfaction-score,
          recorded-at: stacks-block-height
        }
      )
      (ok true)
    )
    err-not-found
  )
)

(define-public (update-booking-status (booking-id uint) (new-status (string-ascii 20)))
  (match (map-get? event-bookings { booking-id: booking-id })
    booking (if (is-eq tx-sender (get venue-manager booking))
      (begin
        (map-set event-bookings
          { booking-id: booking-id }
          (merge booking { status: new-status })
        )
        (ok true)
      )
      err-unauthorized
    )
    err-not-found
  )
)

(define-read-only (get-booking-details (booking-id uint))
  (map-get? event-bookings { booking-id: booking-id })
)

(define-read-only (get-operation-details (operation-id uint))
  (map-get? venue-operations { operation-id: operation-id })
)

(define-read-only (get-concession-data (booking-id uint) (item-type (string-ascii 30)))
  (map-get? concession-sales { booking-id: booking-id, item-type: item-type })
)

(define-read-only (get-performance-metrics (booking-id uint))
  (map-get? performance-metrics { booking-id: booking-id })
)


;; title: venue-operations
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

