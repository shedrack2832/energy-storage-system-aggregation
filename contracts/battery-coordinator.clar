(define-constant contract-owner tx-sender)

(define-constant err-unauthorized (err u100))
(define-constant err-invalid-capacity (err u101))
(define-constant err-battery-not-found (err u102))
(define-constant err-insufficient-reserve (err u103))

(define-data-var total-dispatch-capacity uint u0)
(define-data-var grid-service-revenue uint u0)

(define-map battery-registry
  { battery-id: uint }
  { owner: principal, capacity-kwh: uint, current-charge: uint, is-active: bool }
)

(define-map dispatch-history
  { dispatch-id: uint }
  { battery-id: uint, power-output-kw: uint, timestamp: uint, revenue-earned: uint }
)

(define-map revenue-allocation
  { participant: principal }
  { share-percentage: uint, accumulated-revenue: uint }
)

(define-public (register-battery (battery-id uint) (capacity-kwh uint))
  (begin
    (asserts! (> capacity-kwh u0) err-invalid-capacity)
    (asserts! (is-none (map-get? battery-registry { battery-id: battery-id })) (err u104))
    (map-set battery-registry
      { battery-id: battery-id }
      { owner: tx-sender, capacity-kwh: capacity-kwh, current-charge: u0, is-active: true }
    )
    (ok true)
  )
)

(define-public (dispatch-power (dispatch-id uint) (battery-id uint) (power-output-kw uint) (revenue-amount uint))
  (begin
    (asserts! (is-some (map-get? battery-registry { battery-id: battery-id })) err-battery-not-found)
    (let ((battery (unwrap! (map-get? battery-registry { battery-id: battery-id }) err-battery-not-found)))
      (begin
        (asserts! (get is-active battery) (err u105))
        (asserts! (>= (get current-charge battery) power-output-kw) err-insufficient-reserve)
        (map-set dispatch-history
          { dispatch-id: dispatch-id }
          { battery-id: battery-id, power-output-kw: power-output-kw, timestamp: u0, revenue-earned: revenue-amount }
        )
        (map-set battery-registry
          { battery-id: battery-id }
          (merge battery { current-charge: (- (get current-charge battery) power-output-kw) })
        )
        (var-set total-dispatch-capacity (+ (var-get total-dispatch-capacity) power-output-kw))
        (var-set grid-service-revenue (+ (var-get grid-service-revenue) revenue-amount))
        (ok true)
      )
    )
  )
)

(define-public (charge-battery (battery-id uint) (charge-amount uint))
  (begin
    (asserts! (is-some (map-get? battery-registry { battery-id: battery-id })) err-battery-not-found)
    (let ((battery (unwrap! (map-get? battery-registry { battery-id: battery-id }) err-battery-not-found)))
      (begin
        (asserts! (<= (+ (get current-charge battery) charge-amount) (get capacity-kwh battery)) (err u106))
        (map-set battery-registry
          { battery-id: battery-id }
          (merge battery { current-charge: (+ (get current-charge battery) charge-amount) })
        )
        (ok true)
      )
    )
  )
)

(define-public (set-revenue-share (participant principal) (share-percentage uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (asserts! (<= share-percentage u100) (err u107))
    (map-set revenue-allocation
      { participant: participant }
      { share-percentage: share-percentage, accumulated-revenue: u0 }
    )
    (ok true)
  )
)

(define-public (distribute-revenue (participant principal) (revenue-amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (let ((allocation (unwrap-panic (map-get? revenue-allocation { participant: participant }))))
      (begin
        (map-set revenue-allocation
          { participant: participant }
          (merge allocation { accumulated-revenue: (+ (get accumulated-revenue allocation) revenue-amount) })
        )
        (ok true)
      )
    )
  )
)

(define-read-only (get-battery-info (battery-id uint))
  (map-get? battery-registry { battery-id: battery-id })
)

(define-read-only (get-dispatch-record (dispatch-id uint))
  (map-get? dispatch-history { dispatch-id: dispatch-id })
)

(define-read-only (get-revenue-allocation (participant principal))
  (map-get? revenue-allocation { participant: participant })
)

(define-read-only (get-total-capacity)
  (var-get total-dispatch-capacity)
)

(define-read-only (get-total-revenue)
  (var-get grid-service-revenue)
)
