;; title: feed_store_registry
;; version: 1.0.0
;; summary: Smart contract for Feed Store Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-map stores
  { store-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 200),
    phone: (string-ascii 20),
    active: bool,
    created-at: uint,
    updated-at: uint
  }
)

(define-map store-inventory
  { store-id: uint, product-id: uint }
  {
    quantity: uint,
    price: uint,
    last-restocked: uint
  }
)

(define-map store-ratings
  { store-id: uint }
  {
    total-rating: uint,
    review-count: uint,
    average: uint
  }
)

(define-data-var next-store-id uint u1)
(define-data-var total-stores uint u0)

(define-public (register-store (name (string-ascii 100)) (location (string-ascii 200)) (phone (string-ascii 20)))
  (let
    (
      (store-id (var-get next-store-id))
    )
    (if (> (len name) u0)
      (begin
        (map-set stores
          { store-id: store-id }
          {
            owner: tx-sender,
            name: name,
            location: location,
            phone: phone,
            active: true,
            created-at: burn-block-height,
            updated-at: burn-block-height
          }
        )
        (var-set next-store-id (+ store-id u1))
        (var-set total-stores (+ (var-get total-stores) u1))
        (ok store-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (update-store (store-id uint) (name (string-ascii 100)) (location (string-ascii 200)))
  (let
    (
      (store (map-get? stores { store-id: store-id }))
    )
    (match store
      store-data
      (if (is-eq (get owner store-data) tx-sender)
        (begin
          (map-set stores
            { store-id: store-id }
            (merge store-data { name: name, location: location, updated-at: burn-block-height })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-store (store-id uint))
  (let
    (
      (store (map-get? stores { store-id: store-id }))
    )
    (match store
      store-data
      (if (is-eq (get owner store-data) tx-sender)
        (begin
          (map-set stores
            { store-id: store-id }
            (merge store-data { active: false, updated-at: burn-block-height })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (add-inventory (store-id uint) (product-id uint) (quantity uint) (price uint))
  (let
    (
      (store (map-get? stores { store-id: store-id }))
    )
    (match store
      store-data
      (if (is-eq (get owner store-data) tx-sender)
        (begin
          (map-set store-inventory
            { store-id: store-id, product-id: product-id }
            { quantity: quantity, price: price, last-restocked: burn-block-height }
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (submit-review (store-id uint) (rating uint))
  (let
    (
      (store (map-get? stores { store-id: store-id }))
      (current-ratings (map-get? store-ratings { store-id: store-id }))
    )
    (if (and (is-some store) (<= rating u5) (> rating u0))
      (match current-ratings
        ratings-data
        (ok (map-set store-ratings
          { store-id: store-id }
          {
            total-rating: (+ (get total-rating ratings-data) rating),
            review-count: (+ (get review-count ratings-data) u1),
            average: (/ (+ (get total-rating ratings-data) rating) (+ (get review-count ratings-data) u1))
          }
        ))
        (ok (map-set store-ratings
          { store-id: store-id }
          { total-rating: rating, review-count: u1, average: rating }
        ))
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-read-only (get-store (store-id uint))
  (map-get? stores { store-id: store-id })
)

(define-read-only (get-inventory (store-id uint) (product-id uint))
  (map-get? store-inventory { store-id: store-id, product-id: product-id })
)

(define-read-only (get-store-rating (store-id uint))
  (map-get? store-ratings { store-id: store-id })
)
