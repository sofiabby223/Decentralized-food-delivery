;; Courier Allocation System Contract
;; Matches food delivery orders with available couriers

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-order-not-found (err u102))
(define-constant err-courier-not-found (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-courier-unavailable (err u105))
(define-constant err-insufficient-payment (err u106))

;; Data Variables
(define-data-var order-nonce uint u0)
(define-data-var courier-nonce uint u0)
(define-data-var platform-fee-percent uint u5)

;; Data Maps

;; Order records
(define-map orders
  uint
  {
    restaurant: principal,
    customer: principal,
    courier: (optional principal),
    pickup-location: (string-ascii 200),
    delivery-location: (string-ascii 200),
    order-value: uint,
    delivery-fee: uint,
    status: (string-ascii 20),
    created-at: uint,
    completed-at: (optional uint)
  }
)

;; Courier registry
(define-map couriers
  uint
  {
    courier-principal: principal,
    location: (string-ascii 200),
    available: bool,
    total-deliveries: uint,
    total-earnings: uint,
    rating-sum: uint,
    rating-count: uint,
    joined-at: uint
  }
)

;; Map principal to courier ID
(define-map courier-ids
  principal
  uint
)

;; Delivery payments
(define-map delivery-payments
  uint
  {
    order-id: uint,
    courier-payment: uint,
    platform-fee: uint,
    paid: bool,
    paid-at: (optional uint)
  }
)

;; Restaurant statistics
(define-map restaurant-stats
  principal
  {
    total-orders: uint,
    total-spent: uint,
    active-orders: uint
  }
)

;; Customer statistics
(define-map customer-stats
  principal
  {
    total-orders: uint,
    total-spent: uint
  }
)

;; Read-only functions

(define-read-only (get-order (order-id uint))
  (map-get? orders order-id)
)

(define-read-only (get-courier (courier-id uint))
  (map-get? couriers courier-id)
)

(define-read-only (get-courier-by-principal (courier-principal principal))
  (match (map-get? courier-ids courier-principal)
    courier-id (map-get? couriers courier-id)
    none
  )
)

(define-read-only (get-courier-rating (courier-id uint))
  (match (map-get? couriers courier-id)
    courier-data
      (if (> (get rating-count courier-data) u0)
        (ok (/ (get rating-sum courier-data) (get rating-count courier-data)))
        (ok u0)
      )
    (err err-courier-not-found)
  )
)

(define-read-only (get-total-orders)
  (var-get order-nonce)
)

(define-read-only (get-total-couriers)
  (var-get courier-nonce)
)

;; Public functions

;; Register as courier
(define-public (register-courier (location (string-ascii 200)))
  (let
    (
      (new-courier-id (+ (var-get courier-nonce) u1))
      (courier-principal tx-sender)
    )
    (asserts! (is-none (map-get? courier-ids courier-principal)) (err u107))
    
    (map-set couriers new-courier-id {
      courier-principal: courier-principal,
      location: location,
      available: true,
      total-deliveries: u0,
      total-earnings: u0,
      rating-sum: u0,
      rating-count: u0,
      joined-at: stacks-block-height
    })
    
    (map-set courier-ids courier-principal new-courier-id)
    (var-set courier-nonce new-courier-id)
    (ok new-courier-id)
  )
)

;; Update courier availability
(define-public (update-availability (available bool))
  (let
    (
      (courier-id (unwrap! (map-get? courier-ids tx-sender) err-courier-not-found))
      (courier-data (unwrap! (map-get? couriers courier-id) err-courier-not-found))
    )
    (map-set couriers courier-id
      (merge courier-data { available: available })
    )
    (ok true)
  )
)

;; Create new order
(define-public (create-order
    (customer principal)
    (pickup-location (string-ascii 200))
    (delivery-location (string-ascii 200))
    (order-value uint)
    (delivery-fee uint)
  )
  (let
    (
      (new-order-id (+ (var-get order-nonce) u1))
      (restaurant tx-sender)
    )
    (asserts! (> delivery-fee u0) err-insufficient-payment)
    
    (map-set orders new-order-id {
      restaurant: restaurant,
      customer: customer,
      courier: none,
      pickup-location: pickup-location,
      delivery-location: delivery-location,
      order-value: order-value,
      delivery-fee: delivery-fee,
      status: "pending",
      created-at: stacks-block-height,
      completed-at: none
    })
    
    ;; Update restaurant stats
    (match (map-get? restaurant-stats restaurant)
      stats
        (map-set restaurant-stats restaurant
          (merge stats {
            total-orders: (+ (get total-orders stats) u1),
            active-orders: (+ (get active-orders stats) u1)
          })
        )
      (map-set restaurant-stats restaurant {
        total-orders: u1,
        total-spent: u0,
        active-orders: u1
      })
    )
    
    (var-set order-nonce new-order-id)
    (ok new-order-id)
  )
)

;; Courier accepts order
(define-public (accept-order (order-id uint))
  (let
    (
      (courier-principal tx-sender)
      (courier-id (unwrap! (map-get? courier-ids courier-principal) err-courier-not-found))
      (courier-data (unwrap! (map-get? couriers courier-id) err-courier-not-found))
      (order-data (unwrap! (map-get? orders order-id) err-order-not-found))
    )
    (asserts! (get available courier-data) err-courier-unavailable)
    (asserts! (is-eq (get status order-data) "pending") err-invalid-status)
    
    (map-set orders order-id
      (merge order-data {
        courier: (some courier-principal),
        status: "accepted"
      })
    )
    
    (map-set couriers courier-id
      (merge courier-data { available: false })
    )
    
    (ok true)
  )
)

;; Mark order as picked up
(define-public (pickup-order (order-id uint))
  (let
    (
      (order-data (unwrap! (map-get? orders order-id) err-order-not-found))
    )
    (asserts! (is-eq (some tx-sender) (get courier order-data)) err-not-authorized)
    (asserts! (is-eq (get status order-data) "accepted") err-invalid-status)
    
    (map-set orders order-id
      (merge order-data { status: "picked-up" })
    )
    (ok true)
  )
)

;; Complete delivery
(define-public (complete-delivery (order-id uint))
  (let
    (
      (courier-principal tx-sender)
      (courier-id (unwrap! (map-get? courier-ids courier-principal) err-courier-not-found))
      (courier-data (unwrap! (map-get? couriers courier-id) err-courier-not-found))
      (order-data (unwrap! (map-get? orders order-id) err-order-not-found))
      (platform-fee (/ (* (get delivery-fee order-data) (var-get platform-fee-percent)) u100))
      (courier-payment (- (get delivery-fee order-data) platform-fee))
    )
    (asserts! (is-eq (some courier-principal) (get courier order-data)) err-not-authorized)
    (asserts! (is-eq (get status order-data) "picked-up") err-invalid-status)
    
    ;; Update order
    (map-set orders order-id
      (merge order-data {
        status: "completed",
        completed-at: (some stacks-block-height)
      })
    )
    
    ;; Record payment
    (map-set delivery-payments order-id {
      order-id: order-id,
      courier-payment: courier-payment,
      platform-fee: platform-fee,
      paid: true,
      paid-at: (some stacks-block-height)
    })
    
    ;; Update courier stats
    (map-set couriers courier-id
      (merge courier-data {
        available: true,
        total-deliveries: (+ (get total-deliveries courier-data) u1),
        total-earnings: (+ (get total-earnings courier-data) courier-payment)
      })
    )
    
    ;; Update restaurant stats
    (match (map-get? restaurant-stats (get restaurant order-data))
      stats
        (map-set restaurant-stats (get restaurant order-data)
          (merge stats {
            total-spent: (+ (get total-spent stats) (get delivery-fee order-data)),
            active-orders: (- (get active-orders stats) u1)
          })
        )
      false
    )
    
    ;; Update customer stats
    (match (map-get? customer-stats (get customer order-data))
      stats
        (map-set customer-stats (get customer order-data)
          (merge stats {
            total-orders: (+ (get total-orders stats) u1),
            total-spent: (+ (get total-spent stats) (+ (get order-value order-data) (get delivery-fee order-data)))
          })
        )
      (map-set customer-stats (get customer order-data) {
        total-orders: u1,
        total-spent: (+ (get order-value order-data) (get delivery-fee order-data))
      })
    )
    
    (ok true)
  )
)

;; Rate courier
(define-public (rate-courier (courier-id uint) (rating uint))
  (let
    (
      (courier-data (unwrap! (map-get? couriers courier-id) err-courier-not-found))
    )
    (asserts! (and (>= rating u1) (<= rating u5)) (err u108))
    
    (map-set couriers courier-id
      (merge courier-data {
        rating-sum: (+ (get rating-sum courier-data) rating),
        rating-count: (+ (get rating-count courier-data) u1)
      })
    )
    (ok true)
  )
)

;; Cancel order (restaurant only)
(define-public (cancel-order (order-id uint))
  (let
    (
      (order-data (unwrap! (map-get? orders order-id) err-order-not-found))
    )
    (asserts! (is-eq tx-sender (get restaurant order-data)) err-not-authorized)
    (asserts! (is-eq (get status order-data) "pending") err-invalid-status)
    
    (map-set orders order-id
      (merge order-data { status: "cancelled" })
    )
    (ok true)
  )
)

;; Update platform fee (owner only)
(define-public (update-platform-fee (new-fee-percent uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee-percent u20) (err u109))
    (var-set platform-fee-percent new-fee-percent)
    (ok true)
  )
)
