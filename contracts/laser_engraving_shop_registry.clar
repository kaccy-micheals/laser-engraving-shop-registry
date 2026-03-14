;; title: laser_engraving_shop_registry
;; version: 1.0.0
;; summary: Smart contract for Laser Engraving Shop Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var shop-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map shops
  { shop-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 200),
    hourly-rate: uint,
    created-at: uint,
    active: bool
  }
)

(define-map shop-services
  { shop-id: uint, service-id: uint }
  {
    service-name: (string-ascii 50),
    price: uint,
    turnaround-days: uint
  }
)

(define-map shop-ratings
  { shop-id: uint }
  {
    total-rating: uint,
    review-count: uint
  }
)

(define-read-only (get-shop-details (shop-id uint))
  (let ((shop (map-get? shops { shop-id: shop-id })))
    (if (is-some shop)
      (ok shop)
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-shop-rating (shop-id uint))
  (let ((rating (map-get? shop-ratings { shop-id: shop-id })))
    (match rating
      rating-data
      (ok rating-data)
      (ok { total-rating: u0, review-count: u0 })
    )
  )
)

(define-read-only (get-active-shops)
  (ok (var-get shop-counter))
)

(define-public (register-shop (name (string-ascii 100)) (location (string-ascii 200)) (hourly-rate uint))
  (let
    (
      (new-shop-id (+ (var-get shop-counter) u1))
    )
    (if (and (> (len name) u0) (> (len location) u0) (> hourly-rate u0))
      (begin
        (map-set shops
          { shop-id: new-shop-id }
          {
            owner: tx-sender,
            name: name,
            location: location,
            hourly-rate: hourly-rate,
            created-at: burn-block-height,
            active: true
          }
        )
        (map-set shop-ratings
          { shop-id: new-shop-id }
          { total-rating: u0, review-count: u0 }
        )
        (var-set shop-counter new-shop-id)
        (ok new-shop-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (add-service (shop-id uint) (service-id uint) (service-name (string-ascii 50)) (price uint) (turnaround-days uint))
  (let ((shop (map-get? shops { shop-id: shop-id })))
    (if (is-none shop)
      (err ERR-NOT-FOUND)
      (if (is-eq (get owner (unwrap-panic shop)) tx-sender)
        (begin
          (map-set shop-services
            { shop-id: shop-id, service-id: service-id }
            {
              service-name: service-name,
              price: price,
              turnaround-days: turnaround-days
            }
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    )
  )
)

(define-public (submit-review (shop-id uint) (rating uint))
  (let ((shop (map-get? shops { shop-id: shop-id })))
    (if (is-none shop)
      (err ERR-NOT-FOUND)
      (if (and (>= rating u1) (<= rating u5))
        (let ((current-rating (map-get? shop-ratings { shop-id: shop-id })))
          (match current-rating
            rating-data
            (begin
              (map-set shop-ratings
                { shop-id: shop-id }
                {
                  total-rating: (+ (get total-rating rating-data) rating),
                  review-count: (+ (get review-count rating-data) u1)
                }
              )
              (ok true)
            )
            (err ERR-NOT-FOUND)
          )
        )
        (err ERR-INVALID-INPUT)
      )
    )
  )
)

(define-public (deactivate-shop (shop-id uint))
  (let ((shop (map-get? shops { shop-id: shop-id })))
    (if (is-none shop)
      (err ERR-NOT-FOUND)
      (if (is-eq (get owner (unwrap-panic shop)) tx-sender)
        (begin
          (map-set shops
            { shop-id: shop-id }
            (merge (unwrap-panic shop) { active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    )
  )
)
