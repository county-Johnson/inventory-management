;; Inventory Management System for Small Retailers
;; This contract provides stock tracking, supplier management, and automated reordering capabilities

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-insufficient-stock (err u103))
(define-constant err-invalid-quantity (err u104))
(define-constant err-already-exists (err u105))

;; Data Variables
(define-data-var next-product-id uint u1)
(define-data-var next-supplier-id uint u1)
(define-data-var next-order-id uint u1)

;; Data Maps
(define-map products 
  { product-id: uint }
  {
    name: (string-ascii 50),
    current-stock: uint,
    reorder-level: uint,
    reorder-quantity: uint,
    unit-cost: uint,
    supplier-id: uint,
    active: bool
  }
)

(define-map suppliers
  { supplier-id: uint }
  {
    name: (string-ascii 50),
    contact: (string-ascii 100),
    active: bool
  }
)

(define-map reorders
  { order-id: uint }
  {
    product-id: uint,
    quantity: uint,
    supplier-id: uint,
    order-date: uint,
    status: (string-ascii 20)
  }
)

(define-map authorized-users principal bool)

;; Stock Movement Tracking
(define-map stock-movements
  { movement-id: uint }
  {
    product-id: uint,
    quantity: int,
    movement-type: (string-ascii 20),
    timestamp: uint,
    reference: (string-ascii 50)
  }
)
(define-data-var next-movement-id uint u1)

;; Authorization Functions
(define-private (is-owner-or-authorized)
  (or (is-eq tx-sender contract-owner)
      (default-to false (map-get? authorized-users tx-sender))))

(define-public (authorize-user (user principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set authorized-users user true))))

(define-public (deauthorize-user (user principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-delete authorized-users user))))

;; Supplier Management
(define-public (add-supplier (name (string-ascii 50)) (contact (string-ascii 100)))
  (let ((supplier-id (var-get next-supplier-id)))
    (asserts! (is-owner-or-authorized) err-unauthorized)
    (map-set suppliers { supplier-id: supplier-id }
      {
        name: name,
        contact: contact,
        active: true
      })
    (var-set next-supplier-id (+ supplier-id u1))
    (ok supplier-id)))

(define-public (update-supplier (supplier-id uint) (name (string-ascii 50)) (contact (string-ascii 100)))
  (begin
    (asserts! (is-owner-or-authorized) err-unauthorized)
    (asserts! (is-some (map-get? suppliers { supplier-id: supplier-id })) err-not-found)
    (map-set suppliers { supplier-id: supplier-id }
      {
        name: name,
        contact: contact,
        active: true
      })
    (ok true)))

(define-public (deactivate-supplier (supplier-id uint))
  (let ((supplier (unwrap! (map-get? suppliers { supplier-id: supplier-id }) err-not-found)))
    (asserts! (is-owner-or-authorized) err-unauthorized)
    (map-set suppliers { supplier-id: supplier-id }
      (merge supplier { active: false }))
    (ok true)))

;; Product Management
(define-public (add-product 
    (name (string-ascii 50))
    (initial-stock uint)
    (reorder-level uint)
    (reorder-quantity uint)
    (unit-cost uint)
    (supplier-id uint))
  (let ((product-id (var-get next-product-id)))
    (asserts! (is-owner-or-authorized) err-unauthorized)
    (asserts! (is-some (map-get? suppliers { supplier-id: supplier-id })) err-not-found)
    (asserts! (> reorder-quantity u0) err-invalid-quantity)
    (map-set products { product-id: product-id }
      {
        name: name,
        current-stock: initial-stock,
        reorder-level: reorder-level,
        reorder-quantity: reorder-quantity,
        unit-cost: unit-cost,
        supplier-id: supplier-id,
        active: true
      })
    (if (> initial-stock u0)
      (record-stock-movement product-id (to-int initial-stock) "initial-stock" "Initial inventory setup")
      true)
    (var-set next-product-id (+ product-id u1))
    (ok product-id)))

(define-public (update-product
    (product-id uint)
    (name (string-ascii 50))
    (reorder-level uint)
    (reorder-quantity uint)
    (unit-cost uint)
    (supplier-id uint))
  (let ((product (unwrap! (map-get? products { product-id: product-id }) err-not-found)))
    (asserts! (is-owner-or-authorized) err-unauthorized)
    (asserts! (is-some (map-get? suppliers { supplier-id: supplier-id })) err-not-found)
    (asserts! (> reorder-quantity u0) err-invalid-quantity)
    (map-set products { product-id: product-id }
      (merge product {
        name: name,
        reorder-level: reorder-level,
        reorder-quantity: reorder-quantity,
        unit-cost: unit-cost,
        supplier-id: supplier-id
      }))
    (ok true)))

;; Stock Movement Functions
(define-private (record-stock-movement (product-id uint) (quantity int) (movement-type (string-ascii 20)) (reference (string-ascii 50)))
  (let ((movement-id (var-get next-movement-id)))
    (map-set stock-movements { movement-id: movement-id }
      {
        product-id: product-id,
        quantity: quantity,
        movement-type: movement-type,
        timestamp: stacks-block-height,
        reference: reference
      })
    (var-set next-movement-id (+ movement-id u1))
    true))

(define-public (add-stock (product-id uint) (quantity uint) (reference (string-ascii 50)))
  (let ((product (unwrap! (map-get? products { product-id: product-id }) err-not-found)))
    (asserts! (is-owner-or-authorized) err-unauthorized)
    (asserts! (> quantity u0) err-invalid-quantity)
    (asserts! (get active product) err-not-found)
    (let ((new-stock (+ (get current-stock product) quantity)))
      (map-set products { product-id: product-id }
        (merge product { current-stock: new-stock }))
      (record-stock-movement product-id (to-int quantity) "stock-in" reference)
      (ok new-stock))))

(define-public (remove-stock (product-id uint) (quantity uint) (reference (string-ascii 50)))
  (let ((product (unwrap! (map-get? products { product-id: product-id }) err-not-found)))
    (asserts! (is-owner-or-authorized) err-unauthorized)
    (asserts! (> quantity u0) err-invalid-quantity)
    (asserts! (get active product) err-not-found)
    (asserts! (>= (get current-stock product) quantity) err-insufficient-stock)
    (let ((new-stock (- (get current-stock product) quantity)))
      (map-set products { product-id: product-id }
        (merge product { current-stock: new-stock }))
      (record-stock-movement product-id (to-int (- u0 quantity)) "stock-out" reference)
      (ok new-stock))))

;; Reorder Management
(define-public (create-reorder (product-id uint))
  (let ((product (unwrap! (map-get? products { product-id: product-id }) err-not-found))
        (order-id (var-get next-order-id)))
    (asserts! (is-owner-or-authorized) err-unauthorized)
    (asserts! (get active product) err-not-found)
    (asserts! (<= (get current-stock product) (get reorder-level product)) err-insufficient-stock)
    (map-set reorders { order-id: order-id }
      {
        product-id: product-id,
        quantity: (get reorder-quantity product),
        supplier-id: (get supplier-id product),
        order-date: stacks-block-height,
        status: "pending"
      })
    (var-set next-order-id (+ order-id u1))
    (ok order-id)))

(define-public (update-order-status (order-id uint) (status (string-ascii 20)))
  (let ((order (unwrap! (map-get? reorders { order-id: order-id }) err-not-found)))
    (asserts! (is-owner-or-authorized) err-unauthorized)
    (map-set reorders { order-id: order-id }
      (merge order { status: status }))
    (ok true)))

(define-public (fulfill-order (order-id uint))
  (let ((order (unwrap! (map-get? reorders { order-id: order-id }) err-not-found)))
    (asserts! (is-owner-or-authorized) err-unauthorized)
    (asserts! (is-eq (get status order) "pending") err-unauthorized)
    (unwrap! (add-stock (get product-id order) (get quantity order) "order-fulfillment") err-not-found)
    (map-set reorders { order-id: order-id }
      (merge order { status: "fulfilled" }))
    (ok true)))

;; Read-Only Functions
(define-read-only (get-product (product-id uint))
  (map-get? products { product-id: product-id }))

(define-read-only (get-supplier (supplier-id uint))
  (map-get? suppliers { supplier-id: supplier-id }))

(define-read-only (get-reorder (order-id uint))
  (map-get? reorders { order-id: order-id }))

(define-read-only (get-stock-movement (movement-id uint))
  (map-get? stock-movements { movement-id: movement-id }))

(define-read-only (check-reorder-needed (product-id uint))
  (match (map-get? products { product-id: product-id })
    product (ok (<= (get current-stock product) (get reorder-level product)))
    err-not-found))

(define-read-only (get-current-stock (product-id uint))
  (match (map-get? products { product-id: product-id })
    product (ok (get current-stock product))
    err-not-found))

(define-read-only (is-user-authorized (user principal))
  (or (is-eq user contract-owner)
      (default-to false (map-get? authorized-users user))))


;; title: inventory-tracker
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

