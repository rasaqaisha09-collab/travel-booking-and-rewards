;; title: travel_booking_and_rewards
;; version: 1.0.0
;; summary: Smart contract for Travel Booking and Rewards

(define-constant contract-owner tx-sender)

(define-constant ERR-NOT-FOUND (err u1))
(define-constant ERR-UNAUTHORIZED (err u2))
(define-constant ERR-INVALID-AMOUNT (err u3))
(define-constant ERR-BOOKING-EXISTS (err u4))
(define-constant ERR-INSUFFICIENT-REWARDS (err u5))
(define-constant ERR-EXPIRED-BOOKING (err u6))

(define-map bookings
  { booking-id: uint }
  {
    traveler: principal,
    destination: (string-ascii 100),
    check-in-block: uint,
    check-out-block: uint,
    price-ustx: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map traveler-rewards
  { traveler: principal }
  {
    total-points: uint,
    total-spent-ustx: uint,
    tier: (string-ascii 20),
    last-updated: uint
  }
)

(define-map rewards-redemptions
  { redemption-id: uint }
  {
    traveler: principal,
    points-redeemed: uint,
    discount-ustx: uint,
    redeemed-at: uint
  }
)

(define-map booking-reviews
  { booking-id: uint }
  {
    rating: uint,
    comment: (string-ascii 256),
    reviewed-at: uint
  }
)

(define-data-var next-booking-id uint u1)
(define-data-var next-redemption-id uint u1)
(define-data-var reward-points-per-ustx uint u10)
(define-data-var contract-paused bool false)

(define-private (determine-tier (total-spent uint))
  (if (>= total-spent u1000000000)
    "platinum"
    (if (>= total-spent u500000000)
      "gold"
      (if (>= total-spent u100000000)
        "silver"
        "bronze"
      )
    )
  )
)

(define-public (create-booking
  (destination (string-ascii 100))
  (check-in-block uint)
  (check-out-block uint)
  (price-ustx uint)
)
  (let ((booking-id (var-get next-booking-id)))
    (asserts! (not (var-get contract-paused)) (err u7))
    (asserts! (> price-ustx u0) ERR-INVALID-AMOUNT)
    (asserts! (> check-out-block check-in-block) ERR-INVALID-AMOUNT)
    (asserts! (is-none (map-get? bookings { booking-id: booking-id })) ERR-BOOKING-EXISTS)
    (map-set bookings
      { booking-id: booking-id }
      {
        traveler: tx-sender,
        destination: destination,
        check-in-block: check-in-block,
        check-out-block: check-out-block,
        price-ustx: price-ustx,
        status: "active",
        created-at: burn-block-height
      }
    )
    (let ((current-rewards (default-to
      { total-points: u0, total-spent-ustx: u0, tier: "bronze", last-updated: burn-block-height }
      (map-get? traveler-rewards { traveler: tx-sender }))))
      (map-set traveler-rewards
        { traveler: tx-sender }
        {
          total-points: (+ (get total-points current-rewards) (* price-ustx (var-get reward-points-per-ustx))),
          total-spent-ustx: (+ (get total-spent-ustx current-rewards) price-ustx),
          tier: (determine-tier (+ (get total-spent-ustx current-rewards) price-ustx)),
          last-updated: burn-block-height
        }
      )
      (var-set next-booking-id (+ booking-id u1))
      (ok booking-id)
    )
  )
)

(define-public (cancel-booking (booking-id uint))
  (let ((booking (unwrap! (map-get? bookings { booking-id: booking-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get traveler booking)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status booking) "active") (err u8))
    (map-set bookings
      { booking-id: booking-id }
      (merge booking { status: "cancelled" })
    )
    (ok true)
  )
)

(define-public (review-booking
  (booking-id uint)
  (rating uint)
  (comment (string-ascii 256))
)
  (let ((booking (unwrap! (map-get? bookings { booking-id: booking-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get traveler booking)) ERR-UNAUTHORIZED)
    (asserts! (<= rating u5) ERR-INVALID-AMOUNT)
    (asserts! (> rating u0) ERR-INVALID-AMOUNT)
    (map-set booking-reviews
      { booking-id: booking-id }
      {
        rating: rating,
        comment: comment,
        reviewed-at: burn-block-height
      }
    )
    (ok true)
  )
)

(define-public (redeem-rewards (points-to-redeem uint))
  (let ((redemption-id (var-get next-redemption-id))
        (rewards (unwrap! (map-get? traveler-rewards { traveler: tx-sender }) ERR-NOT-FOUND)))
    (asserts! (>= (get total-points rewards) points-to-redeem) ERR-INSUFFICIENT-REWARDS)
    (asserts! (> points-to-redeem u0) ERR-INVALID-AMOUNT)
    (let ((discount-amount (/ points-to-redeem u10)))
      (map-set rewards-redemptions
        { redemption-id: redemption-id }
        {
          traveler: tx-sender,
          points-redeemed: points-to-redeem,
          discount-ustx: discount-amount,
          redeemed-at: burn-block-height
        }
      )
      (map-set traveler-rewards
        { traveler: tx-sender }
        (merge rewards { total-points: (- (get total-points rewards) points-to-redeem) })
      )
      (var-set next-redemption-id (+ redemption-id u1))
      (ok discount-amount)
    )
  )
)

(define-public (set-reward-multiplier (multiplier uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) ERR-UNAUTHORIZED)
    (asserts! (> multiplier u0) ERR-INVALID-AMOUNT)
    (var-set reward-points-per-ustx multiplier)
    (ok true)
  )
)

(define-public (toggle-pause)
  (begin
    (asserts! (is-eq tx-sender contract-owner) ERR-UNAUTHORIZED)
    (var-set contract-paused (not (var-get contract-paused)))
    (ok (var-get contract-paused))
  )
)

(define-read-only (get-booking (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)

(define-read-only (get-traveler-rewards (traveler principal))
  (map-get? traveler-rewards { traveler: traveler })
)

(define-read-only (get-booking-review (booking-id uint))
  (map-get? booking-reviews { booking-id: booking-id })
)
