;; Healthcare Supply Chain Inventory Management Contract
;; Manages product sourcing, automated ordering, delivery coordination, and cost analytics

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u300))
(define-constant ERR-PRODUCT-NOT-FOUND (err u301))
(define-constant ERR-SUPPLIER-NOT-FOUND (err u302))
(define-constant ERR-ORDER-NOT-FOUND (err u303))
(define-constant ERR-INSUFFICIENT-INVENTORY (err u304))
(define-constant ERR-INVALID-QUANTITY (err u305))

;; Data variables
(define-data-var contract-admin principal tx-sender)
(define-data-var product-counter uint u0)
(define-data-var order-counter uint u0)
(define-data-var supplier-counter uint u0)

;; Data maps
(define-map products
  uint
  {
    sku: (string-ascii 20),
    name: (string-ascii 50),
    category: (string-ascii 30),
    unit-cost: uint,
    current-stock: uint,
    reorder-level: uint,
    supplier-id: uint,
    expiry-tracking: bool
  }
)

(define-map suppliers
  uint
  {
    name: (string-ascii 40),
    contact-address: principal,
    delivery-time-days: uint,
    quality-rating: uint,
    payment-terms: (string-ascii 20),
    active: bool
  }
)

(define-map purchase-orders
  uint
  {
    product-id: uint,
    supplier-id: uint,
    quantity: uint,
    unit-price: uint,
    total-cost: uint,
    order-date: uint,
    expected-delivery: uint,
    status: (string-ascii 15),
    received-quantity: uint
  }
)

(define-map inventory-transactions
  { product-id: uint, transaction-id: uint }
  {
    transaction-type: (string-ascii 10),
    quantity: uint,
    unit-cost: uint,
    timestamp: uint,
    reference-order: (optional uint)
  }
)

;; Private functions
(define-private (is-admin (caller principal))
  (is-eq caller (var-get contract-admin))
)

(define-private (calculate-total-cost (quantity uint) (unit-price uint))
  (* quantity unit-price)
)

;; Public functions
(define-public (register-supplier 
                 (name (string-ascii 40))
                 (contact-address principal)
                 (delivery-time-days uint)
                 (payment-terms (string-ascii 20)))
  (let ((supplier-id (+ (var-get supplier-counter) u1)))
    (asserts! (is-admin tx-sender) ERR-NOT-AUTHORIZED)
    
    (map-set suppliers supplier-id
      {
        name: name,
        contact-address: contact-address,
        delivery-time-days: delivery-time-days,
        quality-rating: u5,
        payment-terms: payment-terms,
        active: true
      }
    )
    
    (var-set supplier-counter supplier-id)
    (ok supplier-id)
  )
)

(define-public (add-product 
                 (sku (string-ascii 20))
                 (name (string-ascii 50))
                 (category (string-ascii 30))
                 (unit-cost uint)
                 (reorder-level uint)
                 (supplier-id uint))
  (let ((product-id (+ (var-get product-counter) u1)))
    (asserts! (is-admin tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? suppliers supplier-id)) ERR-SUPPLIER-NOT-FOUND)
    
    (map-set products product-id
      {
        sku: sku,
        name: name,
        category: category,
        unit-cost: unit-cost,
        current-stock: u0,
        reorder-level: reorder-level,
        supplier-id: supplier-id,
        expiry-tracking: false
      }
    )
    
    (var-set product-counter product-id)
    (ok product-id)
  )
)

(define-public (create-purchase-order 
                 (product-id uint)
                 (quantity uint)
                 (unit-price uint))
  (let ((product (unwrap! (map-get? products product-id) ERR-PRODUCT-NOT-FOUND))
        (supplier-id (get supplier-id product))
        (supplier (unwrap! (map-get? suppliers supplier-id) ERR-SUPPLIER-NOT-FOUND))
        (order-id (+ (var-get order-counter) u1))
        (total-cost (calculate-total-cost quantity unit-price))
        (expected-delivery (+ stacks-block-height (get delivery-time-days supplier))))
    
    (asserts! (is-admin tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (> quantity u0) ERR-INVALID-QUANTITY)
    (asserts! (get active supplier) ERR-SUPPLIER-NOT-FOUND)
    
    (map-set purchase-orders order-id
      {
        product-id: product-id,
        supplier-id: supplier-id,
        quantity: quantity,
        unit-price: unit-price,
        total-cost: total-cost,
        order-date: stacks-block-height,
        expected-delivery: expected-delivery,
        status: "ordered",
        received-quantity: u0
      }
    )
    
    (var-set order-counter order-id)
    (ok order-id)
  )
)

(define-public (receive-inventory 
                 (order-id uint)
                 (received-quantity uint))
  (let ((order (unwrap! (map-get? purchase-orders order-id) ERR-ORDER-NOT-FOUND))
        (product-id (get product-id order))
        (product (unwrap! (map-get? products product-id) ERR-PRODUCT-NOT-FOUND)))
    
    (asserts! (is-admin tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (<= received-quantity (get quantity order)) ERR-INVALID-QUANTITY)
    
    ;; Update order status
    (map-set purchase-orders order-id
      (merge order { 
        status: "received",
        received-quantity: received-quantity
      })
    )
    
    ;; Update product inventory
    (map-set products product-id
      (merge product { 
        current-stock: (+ (get current-stock product) received-quantity)
      })
    )
    
    (ok true)
  )
)

(define-public (consume-inventory 
                 (product-id uint)
                 (quantity uint))
  (let ((product (unwrap! (map-get? products product-id) ERR-PRODUCT-NOT-FOUND)))
    (asserts! (is-admin tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (>= (get current-stock product) quantity) ERR-INSUFFICIENT-INVENTORY)
    
    (map-set products product-id
      (merge product { 
        current-stock: (- (get current-stock product) quantity)
      })
    )
    (ok true)
  )
)

(define-public (update-supplier-rating 
                 (supplier-id uint)
                 (new-rating uint))
  (let ((supplier (unwrap! (map-get? suppliers supplier-id) ERR-SUPPLIER-NOT-FOUND)))
    (asserts! (is-admin tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-rating u10) ERR-INVALID-QUANTITY)
    
    (map-set suppliers supplier-id
      (merge supplier { quality-rating: new-rating })
    )
    (ok true)
  )
)

(define-public (check-reorder-alerts)
  (ok "Manual reorder check - implement alerts for low stock items")
)

;; Read-only functions
(define-read-only (get-product (product-id uint))
  (map-get? products product-id)
)

(define-read-only (get-supplier (supplier-id uint))
  (map-get? suppliers supplier-id)
)

(define-read-only (get-order (order-id uint))
  (map-get? purchase-orders order-id)
)

(define-read-only (get-inventory-summary (product-id uint))
  (let ((product (map-get? products product-id)))
    (match product
      some-product (some {
        product-id: product-id,
        current-stock: (get current-stock some-product),
        reorder-level: (get reorder-level some-product),
        needs-reorder: (< (get current-stock some-product) (get reorder-level some-product))
      })
      none
    )
  )
)

(define-read-only (get-system-stats)
  {
    admin: (var-get contract-admin),
    total-products: (var-get product-counter),
    total-suppliers: (var-get supplier-counter),
    total-orders: (var-get order-counter)
  }
)


;; title: inventory-management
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

