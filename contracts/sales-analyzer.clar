;; Sales Analyzer Smart Contract
;; Analyzes sales patterns and seasonal trends for retail inventory optimization

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u1001))
(define-constant ERR-INVALID-PRODUCT (err u1002))
(define-constant ERR-INVALID-STORE (err u1003))
(define-constant ERR-INVALID-QUANTITY (err u1004))
(define-constant ERR-INVALID-PRICE (err u1005))
(define-constant ERR-PRODUCT-NOT-FOUND (err u1006))
(define-constant ERR-STORE-NOT-FOUND (err u1007))
(define-constant ERR-INVALID-SEASON (err u1008))

;; Data Variables
(define-data-var contract-admin principal CONTRACT-OWNER)
(define-data-var total-sales-volume uint u0)
(define-data-var total-revenue uint u0)
(define-data-var analysis-counter uint u0)

;; Data Maps
(define-map products
  { product-id: uint }
  {
    name: (string-ascii 50),
    category: (string-ascii 30),
    created-at: uint,
    is-active: bool
  }
)

(define-map stores
  { store-id: uint }
  {
    name: (string-ascii 50),
    location: (string-ascii 100),
    created-at: uint,
    is-active: bool
  }
)

(define-map sales-records
  { record-id: uint }
  {
    product-id: uint,
    store-id: uint,
    quantity-sold: uint,
    unit-price: uint,
    total-amount: uint,
    sale-date: uint,
    season: (string-ascii 10)
  }
)

(define-map product-analytics
  { product-id: uint, store-id: uint }
  {
    total-quantity-sold: uint,
    total-revenue: uint,
    average-price: uint,
    sales-count: uint,
    last-sale-date: uint,
    trend-indicator: (string-ascii 10)
  }
)

(define-map seasonal-trends
  { product-id: uint, season: (string-ascii 10) }
  {
    total-quantity: uint,
    average-quantity: uint,
    total-revenue: uint,
    sales-count: uint,
    peak-month: uint
  }
)

(define-map inventory-recommendations
  { product-id: uint, store-id: uint }
  {
    recommended-stock: uint,
    reorder-point: uint,
    optimal-quantity: uint,
    last-updated: uint,
    confidence-score: uint
  }
)

;; Public Functions

;; Add a new product
(define-public (add-product (product-id uint) (name (string-ascii 50)) (category (string-ascii 30)))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-UNAUTHORIZED)
    (asserts! (> product-id u0) ERR-INVALID-PRODUCT)
    (map-set products
      { product-id: product-id }
      {
        name: name,
        category: category,
        created-at: stacks-block-height,
        is-active: true
      }
    )
    (ok product-id)
  )
)

;; Add a new store
(define-public (add-store (store-id uint) (name (string-ascii 50)) (location (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-UNAUTHORIZED)
    (asserts! (> store-id u0) ERR-INVALID-STORE)
    (map-set stores
      { store-id: store-id }
      {
        name: name,
        location: location,
        created-at: stacks-block-height,
        is-active: true
      }
    )
    (ok store-id)
  )
)

;; Record a sales transaction
(define-public (record-sale 
    (product-id uint) 
    (store-id uint) 
    (quantity uint) 
    (unit-price uint) 
    (season (string-ascii 10))
  )
  (let
    (
      (record-id (+ (var-get analysis-counter) u1))
      (total-amount (* quantity unit-price))
      (current-analytics (default-to 
        { total-quantity-sold: u0, total-revenue: u0, average-price: u0, 
          sales-count: u0, last-sale-date: u0, trend-indicator: "stable" }
        (map-get? product-analytics { product-id: product-id, store-id: store-id })
      ))
    )
    (asserts! (is-some (map-get? products { product-id: product-id })) ERR-PRODUCT-NOT-FOUND)
    (asserts! (is-some (map-get? stores { store-id: store-id })) ERR-STORE-NOT-FOUND)
    (asserts! (> quantity u0) ERR-INVALID-QUANTITY)
    (asserts! (> unit-price u0) ERR-INVALID-PRICE)
    
    ;; Record the sale
    (map-set sales-records
      { record-id: record-id }
      {
        product-id: product-id,
        store-id: store-id,
        quantity-sold: quantity,
        unit-price: unit-price,
        total-amount: total-amount,
        sale-date: stacks-block-height,
        season: season
      }
    )
    
    ;; Update product analytics
    (map-set product-analytics
      { product-id: product-id, store-id: store-id }
      {
        total-quantity-sold: (+ (get total-quantity-sold current-analytics) quantity),
        total-revenue: (+ (get total-revenue current-analytics) total-amount),
        average-price: (/ (+ (get total-revenue current-analytics) total-amount) 
                         (+ (get total-quantity-sold current-analytics) quantity)),
        sales-count: (+ (get sales-count current-analytics) u1),
        last-sale-date: stacks-block-height,
        trend-indicator: "increasing"
      }
    )
    
    ;; Update global counters
    (var-set analysis-counter record-id)
    (var-set total-sales-volume (+ (var-get total-sales-volume) quantity))
    (var-set total-revenue (+ (var-get total-revenue) total-amount))
    
    (ok record-id)
  )
)

;; Generate inventory recommendations
(define-public (generate-recommendations (product-id uint) (store-id uint))
  (let
    (
      (analytics (unwrap! (map-get? product-analytics { product-id: product-id, store-id: store-id })
                         ERR-PRODUCT-NOT-FOUND))
      (avg-sales-per-period (/ (get total-quantity-sold analytics) 
                             (max (get sales-count analytics) u1)))
      (recommended-stock (* avg-sales-per-period u7)) ;; 7 periods worth
      (reorder-point (* avg-sales-per-period u3))     ;; 3 periods worth
      (optimal-quantity (* avg-sales-per-period u10))  ;; 10 periods worth
    )
    (map-set inventory-recommendations
      { product-id: product-id, store-id: store-id }
      {
        recommended-stock: recommended-stock,
        reorder-point: reorder-point,
        optimal-quantity: optimal-quantity,
        last-updated: stacks-block-height,
        confidence-score: (min (get sales-count analytics) u100)
      }
    )
    (ok true)
  )
)

;; Update seasonal trends
(define-public (update-seasonal-trends (product-id uint) (season (string-ascii 10)))
  (let
    (
      (current-trend (default-to
        { total-quantity: u0, average-quantity: u0, total-revenue: u0, 
          sales-count: u0, peak-month: u1 }
        (map-get? seasonal-trends { product-id: product-id, season: season })
      ))
    )
    (asserts! (is-some (map-get? products { product-id: product-id })) ERR-PRODUCT-NOT-FOUND)
    
    ;; This is a simplified trend update - in practice would aggregate from sales-records
    (map-set seasonal-trends
      { product-id: product-id, season: season }
      {
        total-quantity: (get total-quantity current-trend),
        average-quantity: (get average-quantity current-trend),
        total-revenue: (get total-revenue current-trend),
        sales-count: (+ (get sales-count current-trend) u1),
        peak-month: (get peak-month current-trend)
      }
    )
    (ok true)
  )
)

;; Admin function to update contract admin
(define-public (set-contract-admin (new-admin principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-UNAUTHORIZED)
    (var-set contract-admin new-admin)
    (ok true)
  )
)

;; Read-only functions

;; Get product information
(define-read-only (get-product (product-id uint))
  (map-get? products { product-id: product-id })
)

;; Get store information
(define-read-only (get-store (store-id uint))
  (map-get? stores { store-id: store-id })
)

;; Get sales record
(define-read-only (get-sales-record (record-id uint))
  (map-get? sales-records { record-id: record-id })
)

;; Get product analytics
(define-read-only (get-product-analytics (product-id uint) (store-id uint))
  (map-get? product-analytics { product-id: product-id, store-id: store-id })
)

;; Get seasonal trends
(define-read-only (get-seasonal-trends (product-id uint) (season (string-ascii 10)))
  (map-get? seasonal-trends { product-id: product-id, season: season })
)

;; Get inventory recommendations
(define-read-only (get-inventory-recommendations (product-id uint) (store-id uint))
  (map-get? inventory-recommendations { product-id: product-id, store-id: store-id })
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-sales-volume: (var-get total-sales-volume),
    total-revenue: (var-get total-revenue),
    analysis-counter: (var-get analysis-counter),
    contract-admin: (var-get contract-admin)
  }
)

;; Get contract admin
(define-read-only (get-contract-admin)
  (var-get contract-admin)
)

;; Utility function to get maximum of two values
(define-private (max (a uint) (b uint))
  (if (>= a b) a b)
)

;; Utility function to get minimum of two values  
(define-private (min (a uint) (b uint))
  (if (<= a b) a b)
)

;; title: sales-analyzer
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

