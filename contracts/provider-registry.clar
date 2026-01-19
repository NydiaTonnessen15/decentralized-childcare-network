;; title: provider-registry
;; version: 1.0.0
;; summary: Registers childcare providers with credentials
;; description: Manages background checks, availability, rates, and provider ratings

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PROVIDER-EXISTS (err u101))
(define-constant ERR-PROVIDER-NOT-FOUND (err u102))
(define-constant ERR-INVALID-RATING (err u103))
(define-constant ERR-ALREADY-RATED (err u104))
(define-constant ERR-EMPTY-STRING (err u105))
(define-constant ERR-INVALID-RATE (err u106))
(define-constant ERR-NOT-VERIFIED (err u107))
(define-constant ERR-ALREADY-VERIFIED (err u108))

;; Data Variables
(define-data-var total-providers uint u0)
(define-data-var rating-nonce uint u0)

;; Data Maps

;; Provider profiles
(define-map provider-profiles
  { provider: principal }
  {
    name: (string-utf8 100),
    bio: (string-utf8 500),
    certifications: (string-utf8 300),
    hourly-rate: uint,
    years-experience: uint,
    max-children: uint,
    background-check-verified: bool,
    verified-at: uint,
    total-ratings: uint,
    cumulative-rating: uint,
    active: bool,
    registered-at: uint
  }
)

;; Background checks
(define-map background-checks
  { provider: principal }
  {
    check-number: (string-ascii 50),
    verified-by: principal,
    verification-date: uint,
    expiration-date: uint,
    status: (string-ascii 20)
  }
)

;; Provider availability
(define-map provider-availability
  { provider: principal, day-of-week: uint }
  {
    available: bool,
    start-time: uint,
    end-time: uint
  }
)

;; Provider ratings
(define-map provider-ratings
  { rating-id: uint }
  {
    provider: principal,
    rater: principal,
    rating: uint,
    review: (string-utf8 500),
    rated-at: uint
  }
)

;; Rating index by provider
(define-map provider-rating-index
  { provider: principal, rater: principal }
  { rated: bool }
)

;; References
(define-map provider-references
  { provider: principal, reference-id: uint }
  {
    reference-name: (string-utf8 100),
    reference-contact: (string-utf8 100),
    relationship: (string-utf8 100),
    verified: bool
  }
)

;; Public Functions

;; Register as childcare provider
(define-public (register-provider
  (name (string-utf8 100))
  (bio (string-utf8 500))
  (certifications (string-utf8 300))
  (hourly-rate uint)
  (years-experience uint)
  (max-children uint))
  (begin
    (asserts! (is-none (map-get? provider-profiles { provider: tx-sender })) ERR-PROVIDER-EXISTS)
    (asserts! (> (len name) u0) ERR-EMPTY-STRING)
    (asserts! (> (len bio) u0) ERR-EMPTY-STRING)
    (asserts! (> hourly-rate u0) ERR-INVALID-RATE)
    (asserts! (> max-children u0) ERR-INVALID-RATE)
    
    (map-set provider-profiles
      { provider: tx-sender }
      {
        name: name,
        bio: bio,
        certifications: certifications,
        hourly-rate: hourly-rate,
        years-experience: years-experience,
        max-children: max-children,
        background-check-verified: false,
        verified-at: u0,
        total-ratings: u0,
        cumulative-rating: u0,
        active: true,
        registered-at: stacks-block-height
      }
    )
    
    (var-set total-providers (+ (var-get total-providers) u1))
    (ok true)
  )
)

;; Submit background check verification
(define-public (submit-background-check
  (provider principal)
  (check-number (string-ascii 50))
  (expiration-date uint)
  (status (string-ascii 20)))
  (let
    (
      (provider-info (unwrap! (map-get? provider-profiles { provider: provider }) ERR-PROVIDER-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> (len check-number) u0) ERR-EMPTY-STRING)
    
    (map-set background-checks
      { provider: provider }
      {
        check-number: check-number,
        verified-by: tx-sender,
        verification-date: stacks-block-height,
        expiration-date: expiration-date,
        status: status
      }
    )
    
    (map-set provider-profiles
      { provider: provider }
      (merge provider-info {
        background-check-verified: true,
        verified-at: stacks-block-height
      })
    )
    
    (ok true)
  )
)

;; Set availability
(define-public (set-availability
  (day-of-week uint)
  (available bool)
  (start-time uint)
  (end-time uint))
  (let
    (
      (provider-info (unwrap! (map-get? provider-profiles { provider: tx-sender }) ERR-PROVIDER-NOT-FOUND))
    )
    (asserts! (<= day-of-week u6) ERR-INVALID-RATE)
    
    (map-set provider-availability
      { provider: tx-sender, day-of-week: day-of-week }
      {
        available: available,
        start-time: start-time,
        end-time: end-time
      }
    )
    
    (ok true)
  )
)

;; Rate provider
(define-public (rate-provider
  (provider principal)
  (rating uint)
  (review (string-utf8 500)))
  (let
    (
      (provider-info (unwrap! (map-get? provider-profiles { provider: provider }) ERR-PROVIDER-NOT-FOUND))
      (rating-id (+ (var-get rating-nonce) u1))
    )
    (asserts! (and (>= rating u1) (<= rating u5)) ERR-INVALID-RATING)
    (asserts! (is-none (map-get? provider-rating-index { provider: provider, rater: tx-sender })) ERR-ALREADY-RATED)
    (asserts! (not (is-eq tx-sender provider)) ERR-NOT-AUTHORIZED)
    
    (map-set provider-ratings
      { rating-id: rating-id }
      {
        provider: provider,
        rater: tx-sender,
        rating: rating,
        review: review,
        rated-at: stacks-block-height
      }
    )
    
    (map-set provider-rating-index
      { provider: provider, rater: tx-sender }
      { rated: true }
    )
    
    (map-set provider-profiles
      { provider: provider }
      (merge provider-info {
        total-ratings: (+ (get total-ratings provider-info) u1),
        cumulative-rating: (+ (get cumulative-rating provider-info) rating)
      })
    )
    
    (var-set rating-nonce rating-id)
    (ok true)
  )
)

;; Add reference
(define-public (add-reference
  (reference-id uint)
  (reference-name (string-utf8 100))
  (reference-contact (string-utf8 100))
  (relationship (string-utf8 100)))
  (let
    (
      (provider-info (unwrap! (map-get? provider-profiles { provider: tx-sender }) ERR-PROVIDER-NOT-FOUND))
    )
    (asserts! (> (len reference-name) u0) ERR-EMPTY-STRING)
    (asserts! (> (len reference-contact) u0) ERR-EMPTY-STRING)
    
    (map-set provider-references
      { provider: tx-sender, reference-id: reference-id }
      {
        reference-name: reference-name,
        reference-contact: reference-contact,
        relationship: relationship,
        verified: false
      }
    )
    
    (ok true)
  )
)

;; Update provider profile
(define-public (update-provider-profile
  (bio (string-utf8 500))
  (certifications (string-utf8 300))
  (hourly-rate uint)
  (max-children uint))
  (let
    (
      (provider-info (unwrap! (map-get? provider-profiles { provider: tx-sender }) ERR-PROVIDER-NOT-FOUND))
    )
    (asserts! (> (len bio) u0) ERR-EMPTY-STRING)
    (asserts! (> hourly-rate u0) ERR-INVALID-RATE)
    (asserts! (> max-children u0) ERR-INVALID-RATE)
    
    (map-set provider-profiles
      { provider: tx-sender }
      (merge provider-info {
        bio: bio,
        certifications: certifications,
        hourly-rate: hourly-rate,
        max-children: max-children
      })
    )
    
    (ok true)
  )
)

;; Toggle provider active status
(define-public (toggle-provider-status)
  (let
    (
      (provider-info (unwrap! (map-get? provider-profiles { provider: tx-sender }) ERR-PROVIDER-NOT-FOUND))
    )
    (map-set provider-profiles
      { provider: tx-sender }
      (merge provider-info { active: (not (get active provider-info)) })
    )
    
    (ok true)
  )
)

;; Read-Only Functions

;; Get provider profile
(define-read-only (get-provider-profile (provider principal))
  (map-get? provider-profiles { provider: provider })
)

;; Get background check
(define-read-only (get-background-check (provider principal))
  (map-get? background-checks { provider: provider })
)

;; Get availability
(define-read-only (get-availability (provider principal) (day-of-week uint))
  (map-get? provider-availability { provider: provider, day-of-week: day-of-week })
)

;; Get rating
(define-read-only (get-rating (rating-id uint))
  (map-get? provider-ratings { rating-id: rating-id })
)

;; Get reference
(define-read-only (get-reference (provider principal) (reference-id uint))
  (map-get? provider-references { provider: provider, reference-id: reference-id })
)

;; Get average rating
(define-read-only (get-average-rating (provider principal))
  (match (map-get? provider-profiles { provider: provider })
    provider-info
      (if (> (get total-ratings provider-info) u0)
        (ok (/ (get cumulative-rating provider-info) (get total-ratings provider-info)))
        (ok u0)
      )
    ERR-PROVIDER-NOT-FOUND
  )
)

;; Get total providers
(define-read-only (get-total-providers)
  (ok (var-get total-providers))
)

;; Check if provider is verified
(define-read-only (is-provider-verified (provider principal))
  (match (map-get? provider-profiles { provider: provider })
    provider-info (ok (get background-check-verified provider-info))
    (ok false)
  )
)

;; Check if provider is active
(define-read-only (is-provider-active (provider principal))
  (match (map-get? provider-profiles { provider: provider })
    provider-info (ok (get active provider-info))
    (ok false)
  )
)

