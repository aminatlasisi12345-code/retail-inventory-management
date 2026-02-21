;; title: retail_inventory_management
;; version: 1.0.0
;; summary: Smart contract for Retail Inventory Management

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INSUFFICIENT-STOCK (err u402))
(define-constant ERR-INVALID-QUANTITY (err u403))
(define-constant ERR-INVALID-PRICE (err u405))
(define-constant ERR-PRODUCT-EXISTS (err u406))
(define-constant ERR-LOW-STOCK-THRESHOLD (err u407))

(define-map products
  { product-id: uint }
  {
    name: (string-ascii 256),
    description: (string-ascii 512),
    current-stock: uint,
    reorder-level: uint,
    unit-price: uint,
    supplier: principal,
    last-restocked: uint,
    active: bool
  }
)

(define-map inventory-transactions
  { transaction-id: uint }
  {
    product-id: uint,
    transaction-type: (string-ascii 32),
    quantity-changed: uint,
    new-stock-level: uint,
    timestamp: uint,
    initiated-by: principal
  }
)

(define-map stock-alerts
  { alert-id: uint }
  {
    product-id: uint,
    alert-type: (string-ascii 32),
    is-resolved: bool,
    created-at: uint,
    resolved-at: (optional uint)
  }
)

(define-data-var next-product-id uint u1)
(define-data-var next-transaction-id uint u1)
(define-data-var next-alert-id uint u1)

(define-public (add-product (name (string-ascii 256)) (description (string-ascii 512)) (initial-stock uint) (reorder-level uint) (unit-price uint) (supplier principal))
  (let ((product-id (var-get next-product-id)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (> unit-price u0) ERR-INVALID-PRICE)
    (asserts! (> reorder-level u0) ERR-INVALID-QUANTITY)
    (map-set products
      { product-id: product-id }
      {
        name: name,
        description: description,
        current-stock: initial-stock,
        reorder-level: reorder-level,
        unit-price: unit-price,
        supplier: supplier,
        last-restocked: burn-block-height,
        active: true
      }
    )
    (var-set next-product-id (+ product-id u1))
    (ok product-id)
  )
)

(define-private (create-low-stock-alert (product-id uint))
  (let ((alert-id (var-get next-alert-id)))
    (map-set stock-alerts
      { alert-id: alert-id }
      {
        product-id: product-id,
        alert-type: "low-stock",
        is-resolved: false,
        created-at: burn-block-height,
        resolved-at: none
      }
    )
    (var-set next-alert-id (+ alert-id u1))
    true
  )
)

(define-public (adjust-stock (product-id uint) (quantity-change int) (transaction-type (string-ascii 32)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (match (map-get? products { product-id: product-id })
      product
      (begin
        (asserts! (get active product) ERR-NOT-FOUND)
        (let (
          (current-stock (get current-stock product))
          (new-stock (+ (to-int current-stock) quantity-change))
        )
          (asserts! (>= new-stock 0) ERR-INSUFFICIENT-STOCK)
          (map-set products
            { product-id: product-id }
            (merge product {
              current-stock: (to-uint new-stock),
              last-restocked: burn-block-height
            })
          )
          (let ((transaction-id (var-get next-transaction-id)))
            (map-set inventory-transactions
              { transaction-id: transaction-id }
              {
                product-id: product-id,
                transaction-type: transaction-type,
                quantity-changed: (to-uint (if (>= quantity-change 0) quantity-change (* -1 quantity-change))),
                new-stock-level: (to-uint new-stock),
                timestamp: burn-block-height,
                initiated-by: tx-sender
              }
            )
            (var-set next-transaction-id (+ transaction-id u1))
          )
          (if (< (to-uint new-stock) (get reorder-level product))
            (create-low-stock-alert product-id)
            true
          )
          (ok (to-uint new-stock))
        )
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (deactivate-product (product-id uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (match (map-get? products { product-id: product-id })
      product
      (begin
        (map-set products
          { product-id: product-id }
          (merge product { active: false })
        )
        (ok true)
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (resolve-stock-alert (alert-id uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (match (map-get? stock-alerts { alert-id: alert-id })
      alert
      (begin
        (map-set stock-alerts
          { alert-id: alert-id }
          (merge alert {
            is-resolved: true,
            resolved-at: (some burn-block-height)
          })
        )
        (ok true)
      )
      ERR-NOT-FOUND
    )
  )
)

(define-read-only (get-product (product-id uint))
  (map-get? products { product-id: product-id })
)

(define-read-only (get-product-stock (product-id uint))
  (match (map-get? products { product-id: product-id })
    product (ok (get current-stock product))
    ERR-NOT-FOUND
  )
)

(define-read-only (get-transaction-history (transaction-id uint))
  (map-get? inventory-transactions { transaction-id: transaction-id })
)

(define-read-only (get-stock-alert (alert-id uint))
  (map-get? stock-alerts { alert-id: alert-id })
)

(define-read-only (is-stock-low (product-id uint))
  (match (map-get? products { product-id: product-id })
    product (ok (< (get current-stock product) (get reorder-level product)))
    ERR-NOT-FOUND
  )
)

(define-read-only (get-product-value (product-id uint))
  (match (map-get? products { product-id: product-id })
    product (ok (* (get current-stock product) (get unit-price product)))
    ERR-NOT-FOUND
  )
)
