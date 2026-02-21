;; title: satellite_internet_service_registry
;; version: 1.0.0
;; summary: Smart contract for Satellite Internet Service Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-providers uint u0)

(define-map providers
  { provider-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    coverage-area: (string-ascii 150),
    bandwidth-mbps: uint,
    latency-ms: uint,
    price-per-gb: uint,
    active: bool,
    created-at: uint
  }
)

(define-map user-subscriptions
  { user: principal, provider-id: uint }
  {
    subscription-date: uint,
    data-allowance-gb: uint,
    data-used-gb: uint,
    status: (string-ascii 20)
  }
)

(define-map provider-ratings
  { provider-id: uint }
  {
    total-ratings: uint,
    sum-ratings: uint,
    average-rating: uint
  }
)

(define-public (register-provider (name (string-ascii 100)) (coverage (string-ascii 150)) (bandwidth uint) (latency uint) (price uint))
  (let ((provider-id (+ (var-get total-providers) u1)))
    (if (is-eq (var-get contract-owner) tx-sender)
      (begin
        (map-set providers
          { provider-id: provider-id }
          {
            owner: tx-sender,
            name: name,
            coverage-area: coverage,
            bandwidth-mbps: bandwidth,
            latency-ms: latency,
            price-per-gb: price,
            active: true,
            created-at: burn-block-height
          }
        )
        (var-set total-providers provider-id)
        (ok provider-id)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (subscribe-to-provider (provider-id uint) (data-allowance uint))
  (let ((provider (map-get? providers { provider-id: provider-id })))
    (match provider
      provider-data (begin
        (if (get active provider-data)
          (begin
            (map-set user-subscriptions
              { user: tx-sender, provider-id: provider-id }
              {
                subscription-date: burn-block-height,
                data-allowance-gb: data-allowance,
                data-used-gb: u0,
                status: "active"
              }
            )
            (ok true)
          )
          (err ERR-INVALID-INPUT)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-data-usage (provider-id uint) (data-consumed uint))
  (let ((subscription (map-get? user-subscriptions { user: tx-sender, provider-id: provider-id })))
    (match subscription
      sub-data (begin
        (map-set user-subscriptions
          { user: tx-sender, provider-id: provider-id }
          {
            subscription-date: (get subscription-date sub-data),
            data-allowance-gb: (get data-allowance-gb sub-data),
            data-used-gb: (+ (get data-used-gb sub-data) data-consumed),
            status: (get status sub-data)
          }
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (rate-provider (provider-id uint) (rating uint))
  (if (and (>= rating u1) (<= rating u5))
    (let ((current-rating (map-get? provider-ratings { provider-id: provider-id })))
      (match current-rating
        rating-data (map-set provider-ratings
          { provider-id: provider-id }
          {
            total-ratings: (+ (get total-ratings rating-data) u1),
            sum-ratings: (+ (get sum-ratings rating-data) rating),
            average-rating: (/ (+ (get sum-ratings rating-data) rating) (+ (get total-ratings rating-data) u1))
          }
        )
        (map-set provider-ratings
          { provider-id: provider-id }
          {
            total-ratings: u1,
            sum-ratings: rating,
            average-rating: rating
          }
        )
      )
      (ok true)
    )
    (err ERR-INVALID-INPUT)
  )
)

(define-read-only (get-provider-info (provider-id uint))
  (map-get? providers { provider-id: provider-id })
)

(define-read-only (get-user-subscription (provider-id uint))
  (map-get? user-subscriptions { user: tx-sender, provider-id: provider-id })
)

(define-read-only (get-provider-rating (provider-id uint))
  (map-get? provider-ratings { provider-id: provider-id })
)
