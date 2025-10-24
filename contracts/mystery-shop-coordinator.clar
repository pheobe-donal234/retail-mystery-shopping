(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-already-submitted (err u104))

(define-data-var assignment-nonce uint u0)
(define-data-var shopper-nonce uint u0)

(define-map shoppers
  { shopper-id: uint }
  {
    address: principal,
    name: (string-ascii 50),
    rating: uint,
    completed-shops: uint,
    active: bool
  }
)

(define-map assignments
  { assignment-id: uint }
  {
    retailer: principal,
    shopper-id: (optional uint),
    location: (string-ascii 100),
    scheduled-date: uint,
    compensation: uint,
    status: (string-ascii 20),
    report-hash: (optional (string-ascii 64))
  }
)

(define-map evaluations
  { assignment-id: uint }
  {
    rating: uint,
    findings: (string-ascii 200),
    submitted-at: uint,
    analyzed: bool
  }
)

(define-public (register-shopper (name (string-ascii 50)))
  (let
    (
      (shopper-id (+ (var-get shopper-nonce) u1))
    )
    (map-set shoppers
      { shopper-id: shopper-id }
      {
        address: tx-sender,
        name: name,
        rating: u5,
        completed-shops: u0,
        active: true
      }
    )
    (var-set shopper-nonce shopper-id)
    (ok shopper-id)
  )
)

(define-public (create-assignment (location (string-ascii 100)) (scheduled-date uint) (compensation uint))
  (let
    (
      (assignment-id (+ (var-get assignment-nonce) u1))
    )
    (map-set assignments
      { assignment-id: assignment-id }
      {
        retailer: tx-sender,
        shopper-id: none,
        location: location,
        scheduled-date: scheduled-date,
        compensation: compensation,
        status: "open",
        report-hash: none
      }
    )
    (var-set assignment-nonce assignment-id)
    (ok assignment-id)
  )
)

(define-public (accept-assignment (assignment-id uint) (shopper-id uint))
  (let
    (
      (assignment (unwrap! (map-get? assignments { assignment-id: assignment-id }) err-not-found))
      (shopper (unwrap! (map-get? shoppers { shopper-id: shopper-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get address shopper)) err-unauthorized)
    (asserts! (is-eq (get status assignment) "open") err-invalid-status)
    (asserts! (get active shopper) err-invalid-status)
    (map-set assignments
      { assignment-id: assignment-id }
      (merge assignment { shopper-id: (some shopper-id), status: "assigned" })
    )
    (ok true)
  )
)

(define-public (submit-report (assignment-id uint) (rating uint) (findings (string-ascii 200)) (report-hash (string-ascii 64)))
  (let
    (
      (assignment (unwrap! (map-get? assignments { assignment-id: assignment-id }) err-not-found))
      (shopper-id (unwrap! (get shopper-id assignment) err-invalid-status))
      (shopper (unwrap! (map-get? shoppers { shopper-id: shopper-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get address shopper)) err-unauthorized)
    (asserts! (is-eq (get status assignment) "assigned") err-invalid-status)
    (asserts! (<= rating u10) err-invalid-status)
    (map-set assignments
      { assignment-id: assignment-id }
      (merge assignment { status: "completed", report-hash: (some report-hash) })
    )
    (map-set evaluations
      { assignment-id: assignment-id }
      {
        rating: rating,
        findings: findings,
        submitted-at: stacks-block-height,
        analyzed: false
      }
    )
    (map-set shoppers
      { shopper-id: shopper-id }
      (merge shopper { completed-shops: (+ (get completed-shops shopper) u1) })
    )
    (ok true)
  )
)

(define-public (analyze-report (assignment-id uint))
  (let
    (
      (assignment (unwrap! (map-get? assignments { assignment-id: assignment-id }) err-not-found))
      (evaluation (unwrap! (map-get? evaluations { assignment-id: assignment-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get retailer assignment)) err-unauthorized)
    (map-set evaluations
      { assignment-id: assignment-id }
      (merge evaluation { analyzed: true })
    )
    (ok true)
  )
)

(define-public (update-shopper-rating (shopper-id uint) (new-rating uint))
  (let
    (
      (shopper (unwrap! (map-get? shoppers { shopper-id: shopper-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-rating u10) err-invalid-status)
    (map-set shoppers
      { shopper-id: shopper-id }
      (merge shopper { rating: new-rating })
    )
    (ok true)
  )
)

(define-public (deactivate-shopper (shopper-id uint))
  (let
    (
      (shopper (unwrap! (map-get? shoppers { shopper-id: shopper-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set shoppers
      { shopper-id: shopper-id }
      (merge shopper { active: false })
    )
    (ok true)
  )
)

(define-read-only (get-shopper (shopper-id uint))
  (ok (map-get? shoppers { shopper-id: shopper-id }))
)

(define-read-only (get-assignment (assignment-id uint))
  (ok (map-get? assignments { assignment-id: assignment-id }))
)

(define-read-only (get-evaluation (assignment-id uint))
  (ok (map-get? evaluations { assignment-id: assignment-id }))
)

(define-read-only (get-assignment-count)
  (ok (var-get assignment-nonce))
)

(define-read-only (get-shopper-count)
  (ok (var-get shopper-nonce))
)
