(define-data-var next-store-id uint u0)
(define-data-var next-category-id uint u0)
(define-data-var total-sales-tracked uint u0)

(define-map stores
  { store-id: uint }
  {
    store-name: (string-ascii 100),
    consultant-principal: principal,
    total-space-sqft: uint,
    categories-count: uint,
    total-skus: uint,
    store-status: (string-ascii 20)
  }
)

(define-map categories
  { store-id: uint, category-id: uint }
  {
    category-name: (string-ascii 50),
    assigned-space: uint,
    total-skus: uint,
    annual-sales: uint,
    performance-score: uint
  }
)

(define-map product-placement
  { store-id: uint, sku-id: uint }
  {
    category-id: uint,
    shelf-position: (string-ascii 30),
    daily-velocity: uint,
    profit-margin: uint
  }
)

(define-public (register-store (store-name (string-ascii 100)) (total-space-sqft uint))
  (let ((store-id (var-get next-store-id)))
    (if (> total-space-sqft u0)
      (begin
        (map-insert stores
          { store-id: store-id }
          {
            store-name: store-name,
            consultant-principal: tx-sender,
            total-space-sqft: total-space-sqft,
            categories-count: u0,
            total-skus: u0,
            store-status: "active"
          }
        )
        (var-set next-store-id (+ store-id u1))
        (ok store-id)
      )
      (err u1)
    )
  )
)

(define-public (create-category (store-id uint) (category-name (string-ascii 50)) (assigned-space uint))
  (let ((category-id (var-get next-category-id)))
    (match (map-get? stores { store-id: store-id })
      store (if (> assigned-space u0)
        (begin
          (map-insert categories
            { store-id: store-id, category-id: category-id }
            {
              category-name: category-name,
              assigned-space: assigned-space,
              total-skus: u0,
              annual-sales: u0,
              performance-score: u50
            }
          )
          (map-insert stores
            { store-id: store-id }
            (merge store { categories-count: (+ (get categories-count store) u1) })
          )
          (var-set next-category-id (+ category-id u1))
          (ok category-id)
        )
        (err u2)
      )
      (err u3)
    )
  )
)

(define-public (update-product-placement (store-id uint) (sku-id uint) (category-id uint) (daily-velocity uint) (profit-margin uint))
  (match (map-get? stores { store-id: store-id })
    store (begin
      (map-insert product-placement
        { store-id: store-id, sku-id: sku-id }
        {
          category-id: category-id,
          shelf-position: "prime",
          daily-velocity: daily-velocity,
          profit-margin: profit-margin
        }
      )
      (map-insert stores
        { store-id: store-id }
        (merge store { total-skus: (+ (get total-skus store) u1) })
      )
      (ok true)
    )
    (err u3)
  )
)

(define-public (record-sales (store-id uint) (category-id uint) (sales-amount uint))
  (match (map-get? categories { store-id: store-id, category-id: category-id })
    category (begin
      (map-insert categories
        { store-id: store-id, category-id: category-id }
        (merge category { annual-sales: (+ (get annual-sales category) sales-amount) })
      )
      (var-set total-sales-tracked (+ (var-get total-sales-tracked) sales-amount))
      (ok true)
    )
    (err u4)
  )
)

(define-public (update-performance-score (store-id uint) (category-id uint) (score uint))
  (match (map-get? categories { store-id: store-id, category-id: category-id })
    category (if (<= score u100)
      (begin
        (map-insert categories
          { store-id: store-id, category-id: category-id }
          (merge category { performance-score: score })
        )
        (ok true)
      )
      (err u5)
    )
    (err u4)
  )
)

(define-public (optimize-space-allocation (store-id uint) (category-id uint) (new-space uint))
  (match (map-get? stores { store-id: store-id })
    store (match (map-get? categories { store-id: store-id, category-id: category-id })
      category (if (<= new-space (get total-space-sqft store))
        (begin
          (map-insert categories
            { store-id: store-id, category-id: category-id }
            (merge category { assigned-space: new-space })
          )
          (ok true)
        )
        (err u6)
      )
      (err u4)
    )
    (err u3)
  )
)

(define-read-only (get-store (store-id uint))
  (map-get? stores { store-id: store-id })
)

(define-read-only (get-category (store-id uint) (category-id uint))
  (map-get? categories { store-id: store-id, category-id: category-id })
)

(define-read-only (get-product-placement (store-id uint) (sku-id uint))
  (map-get? product-placement { store-id: store-id, sku-id: sku-id })
)

(define-read-only (get-total-sales)
  (ok (var-get total-sales-tracked))
)

