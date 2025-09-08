;; Sustainable Tourism Platform - Eco-friendly travel with verified sustainability metrics
;; Contract for managing eco-friendly tourism bookings and sustainability verification

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-booking-exists (err u104))
(define-constant err-insufficient-rating (err u105))
(define-constant err-already-verified (err u106))

;; Data Variables
(define-data-var next-provider-id uint u1)
(define-data-var next-booking-id uint u1)
(define-data-var min-sustainability-rating uint u70)

;; Data Maps
(define-map providers
  uint
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 100),
    description: (string-ascii 500),
    price-per-night: uint,
    sustainability-rating: uint,
    carbon-offset: uint,
    verified: bool,
    total-bookings: uint,
    active: bool
  }
)

(define-map bookings
  uint
  {
    guest: principal,
    provider-id: uint,
    check-in: uint,
    check-out: uint,
    total-amount: uint,
    carbon-credits: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map sustainability-metrics
  uint
  {
    energy-efficiency: uint,
    waste-reduction: uint,
    water-conservation: uint,
    local-sourcing: uint,
    biodiversity-impact: uint,
    last-updated: uint
  }
)

(define-map verifier-approvals
  { provider-id: uint, verifier: principal }
  { approved: bool, timestamp: uint }
)

(define-map authorized-verifiers principal bool)

;; Provider Management Functions
(define-public (register-provider 
  (name (string-ascii 100))
  (location (string-ascii 100))
  (description (string-ascii 500))
  (price-per-night uint))
  (let ((provider-id (var-get next-provider-id)))
    (map-set providers provider-id
      {
        owner: tx-sender,
        name: name,
        location: location,
        description: description,
        price-per-night: price-per-night,
        sustainability-rating: u0,
        carbon-offset: u0,
        verified: false,
        total-bookings: u0,
        active: true
      })
    (var-set next-provider-id (+ provider-id u1))
    (ok provider-id)))

(define-public (update-provider-info
  (provider-id uint)
  (name (string-ascii 100))
  (location (string-ascii 100))
  (description (string-ascii 500))
  (price-per-night uint))
  (let ((provider (unwrap! (map-get? providers provider-id) err-not-found)))
    (asserts! (is-eq tx-sender (get owner provider)) err-unauthorized)
    (map-set providers provider-id
      (merge provider {
        name: name,
        location: location,
        description: description,
        price-per-night: price-per-night
      }))
    (ok true)))

;; Sustainability Metrics Functions
(define-public (update-sustainability-metrics
  (provider-id uint)
  (energy-efficiency uint)
  (waste-reduction uint)
  (water-conservation uint)
  (local-sourcing uint)
  (biodiversity-impact uint))
  (let ((provider (unwrap! (map-get? providers provider-id) err-not-found)))
    (asserts! (is-eq tx-sender (get owner provider)) err-unauthorized)
    (let ((avg-rating (/ (+ energy-efficiency waste-reduction water-conservation local-sourcing biodiversity-impact) u5)))
      (map-set sustainability-metrics provider-id
        {
          energy-efficiency: energy-efficiency,
          waste-reduction: waste-reduction,
          water-conservation: water-conservation,
          local-sourcing: local-sourcing,
          biodiversity-impact: biodiversity-impact,
          last-updated: block-height
        })
      (map-set providers provider-id
        (merge provider { sustainability-rating: avg-rating }))
      (ok avg-rating))))

;; Verification Functions
(define-public (add-verifier (verifier principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set authorized-verifiers verifier true)
    (ok true)))

(define-public (verify-provider (provider-id uint))
  (let ((provider (unwrap! (map-get? providers provider-id) err-not-found)))
    (asserts! (default-to false (map-get? authorized-verifiers tx-sender)) err-unauthorized)
    (asserts! (>= (get sustainability-rating provider) (var-get min-sustainability-rating)) err-insufficient-rating)
    (map-set verifier-approvals
      { provider-id: provider-id, verifier: tx-sender }
      { approved: true, timestamp: block-height })
    (map-set providers provider-id
      (merge provider { verified: true }))
    (ok true)))

;; Booking Functions
(define-public (create-booking
  (provider-id uint)
  (check-in uint)
  (check-out uint))
  (let (
    (provider (unwrap! (map-get? providers provider-id) err-not-found))
    (nights (- check-out check-in))
    (total-amount (* nights (get price-per-night provider)))
    (carbon-credits (/ (* total-amount (get carbon-offset provider)) u100))
    (booking-id (var-get next-booking-id))
  )
    (asserts! (get active provider) err-unauthorized)
    (asserts! (> nights u0) err-invalid-amount)
    (try! (stx-transfer? total-amount tx-sender (get owner provider)))
    
    (map-set bookings booking-id
      {
        guest: tx-sender,
        provider-id: provider-id,
        check-in: check-in,
        check-out: check-out,
        total-amount: total-amount,
        carbon-credits: carbon-credits,
        status: "confirmed",
        created-at: block-height
      })
    
    (map-set providers provider-id
      (merge provider { total-bookings: (+ (get total-bookings provider) u1) }))
    
    (var-set next-booking-id (+ booking-id u1))
    (ok booking-id)))

(define-public (cancel-booking (booking-id uint))
  (let ((booking (unwrap! (map-get? bookings booking-id) err-not-found)))
    (asserts! (is-eq tx-sender (get guest booking)) err-unauthorized)
    (asserts! (is-eq (get status booking) "confirmed") err-unauthorized)
    (map-set bookings booking-id
      (merge booking { status: "cancelled" }))
    (ok true)))

;; Carbon Offset Functions
(define-public (update-carbon-offset (provider-id uint) (offset-percentage uint))
  (let ((provider (unwrap! (map-get? providers provider-id) err-not-found)))
    (asserts! (is-eq tx-sender (get owner provider)) err-unauthorized)
    (map-set providers provider-id
      (merge provider { carbon-offset: offset-percentage }))
    (ok true)))

;; Administrative Functions
(define-public (set-min-sustainability-rating (new-rating uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set min-sustainability-rating new-rating)
    (ok true)))

(define-public (deactivate-provider (provider-id uint))
  (let ((provider (unwrap! (map-get? providers provider-id) err-not-found)))
    (asserts! (is-eq tx-sender (get owner provider)) err-unauthorized)
    (map-set providers provider-id
      (merge provider { active: false }))
    (ok true)))

;; Read-only Functions
(define-read-only (get-provider (provider-id uint))
  (map-get? providers provider-id))

(define-read-only (get-booking (booking-id uint))
  (map-get? bookings booking-id))

(define-read-only (get-sustainability-metrics (provider-id uint))
  (map-get? sustainability-metrics provider-id))

(define-read-only (get-verification-status (provider-id uint) (verifier principal))
  (map-get? verifier-approvals { provider-id: provider-id, verifier: verifier }))

(define-read-only (is-verified-provider (provider-id uint))
  (match (map-get? providers provider-id)
    provider (get verified provider)
    false))

(define-read-only (get-provider-sustainability-rating (provider-id uint))
  (match (map-get? providers provider-id)
    provider (get sustainability-rating provider)
    u0))

(define-read-only (get-total-carbon-credits (booking-id uint))
  (match (map-get? bookings booking-id)
    booking (get carbon-credits booking)
    u0))

(define-read-only (get-min-sustainability-rating)
  (var-get min-sustainability-rating))

(define-read-only (get-next-provider-id)
  (var-get next-provider-id))

(define-read-only (get-next-booking-id)
  (var-get next-booking-id))