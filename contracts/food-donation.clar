;; Food Donation Tracking Contract
;; Manages food donation registration, quality verification, and donor reputation

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-DONATION-NOT-FOUND (err u101))
(define-constant ERR-DONATION-EXPIRED (err u102))
(define-constant ERR-DONATION-ALREADY-CLAIMED (err u103))
(define-constant ERR-INVALID-PARAMETERS (err u104))
(define-constant ERR-DONOR-NOT-FOUND (err u105))
(define-constant MIN-EXPIRY-HOURS u2) ;; Minimum 2 hours from now

;; Data Variables
(define-data-var next-donation-id uint u1)
(define-data-var total-weight-rescued uint u0)
(define-data-var total-donations uint u0)

;; Data Maps
(define-map donations uint {
  donor: principal,
  food-type: (string-ascii 50),
  description: (string-utf8 300),
  weight-pounds: uint,
  expiry-block: uint,
  pickup-location: (string-utf8 200),
  pickup-window-start: uint,
  pickup-window-end: uint,
  status: (string-ascii 20), ;; "available", "claimed", "picked-up", "expired"
  claimed-by: (optional principal),
  pickup-time: (optional uint),
  quality-score: (optional uint) ;; 1-10 scale
})

(define-map donor-profiles principal {
  name: (string-utf8 100),
  organization-type: (string-ascii 30), ;; "restaurant", "grocery", "individual", "event"
  contact-info: (string-utf8 200),
  address: (string-utf8 300),
  total-donations: uint,
  total-weight-donated: uint,
  reliability-score: uint, ;; 0-100 scale
  verification-status: bool,
  join-date: uint
})

(define-map donation-verifications { donation-id: uint, verifier: principal } {
  quality-rating: uint, ;; 1-10 scale
  freshness-rating: uint, ;; 1-10 scale
  packaging-rating: uint, ;; 1-10 scale
  comments: (string-utf8 200),
  verification-time: uint
})

(define-map food-categories (string-ascii 50) {
  shelf-life-hours: uint,
  handling-requirements: (string-utf8 200),
  nutritional-value: uint ;; 1-10 scale
})

;; Private Functions
(define-private (is-donation-available (donation-id uint))
  (match (map-get? donations donation-id)
    donation
    (and 
      (is-eq (get status donation) "available")
      (< stacks-block-height (get expiry-block donation))
    )
    false
  )
)

(define-private (calculate-reliability-impact (donor principal) (quality-score uint))
  (let (
    (current-profile (unwrap! (map-get? donor-profiles donor) u50))
    (current-score (get reliability-score current-profile))
    (donation-count (get total-donations current-profile))
  )
    (if (> donation-count u0)
      (+ (/ (* current-score (- donation-count u1)) donation-count) 
         (/ (* quality-score u10) donation-count))
      (* quality-score u10)
    )
  )
)

;; Public Functions

;; Register as a food donor
(define-public (register-donor (name (string-utf8 100)) 
                              (organization-type (string-ascii 30))
                              (contact-info (string-utf8 200))
                              (address (string-utf8 300)))
  (let (
    (donor tx-sender)
  )
    (map-set donor-profiles donor {
      name: name,
      organization-type: organization-type,
      contact-info: contact-info,
      address: address,
      total-donations: u0,
      total-weight-donated: u0,
      reliability-score: u50, ;; Start at 50/100
      verification-status: false,
      join-date: stacks-block-height
    })
    (ok true)
  )
)

;; Create a food donation
(define-public (create-donation (food-type (string-ascii 50))
                               (description (string-utf8 300))
                               (weight-pounds uint)
                               (expiry-hours uint)
                               (pickup-location (string-utf8 200))
                               (pickup-window-hours uint))
  (let (
    (donation-id (var-get next-donation-id))
    (donor tx-sender)
    (expiry-block (+ stacks-block-height (* expiry-hours u10))) ;; Approximate blocks per hour
    (pickup-start (+ stacks-block-height u10))
    (pickup-end (+ pickup-start (* pickup-window-hours u10)))
  )
    (asserts! (> weight-pounds u0) ERR-INVALID-PARAMETERS)
    (asserts! (>= expiry-hours MIN-EXPIRY-HOURS) ERR-INVALID-PARAMETERS)
    (asserts! (> pickup-window-hours u0) ERR-INVALID-PARAMETERS)
    (asserts! (is-some (map-get? donor-profiles donor)) ERR-DONOR-NOT-FOUND)
    
    (map-set donations donation-id {
      donor: donor,
      food-type: food-type,
      description: description,
      weight-pounds: weight-pounds,
      expiry-block: expiry-block,
      pickup-location: pickup-location,
      pickup-window-start: pickup-start,
      pickup-window-end: pickup-end,
      status: "available",
      claimed-by: none,
      pickup-time: none,
      quality-score: none
    })
    
    ;; Update counters
    (var-set next-donation-id (+ donation-id u1))
    (var-set total-donations (+ (var-get total-donations) u1))
    
    ;; Update donor profile
    (match (map-get? donor-profiles donor)
      donor-profile
      (map-set donor-profiles donor (merge donor-profile {
        total-donations: (+ (get total-donations donor-profile) u1),
        total-weight-donated: (+ (get total-weight-donated donor-profile) weight-pounds)
      }))
      true
    )
    
    (ok donation-id)
  )
)

;; Claim a donation for pickup
(define-public (claim-donation (donation-id uint))
  (let (
    (claimer tx-sender)
    (donation (unwrap! (map-get? donations donation-id) ERR-DONATION-NOT-FOUND))
  )
    (asserts! (is-donation-available donation-id) ERR-DONATION-EXPIRED)
    (asserts! (is-none (get claimed-by donation)) ERR-DONATION-ALREADY-CLAIMED)
    
    (map-set donations donation-id (merge donation {
      status: "claimed",
      claimed-by: (some claimer)
    }))
    
    (ok true)
  )
)

;; Confirm pickup and record quality
(define-public (confirm-pickup (donation-id uint) (quality-rating uint))
  (let (
    (volunteer tx-sender)
    (donation (unwrap! (map-get? donations donation-id) ERR-DONATION-NOT-FOUND))
  )
    (asserts! (is-eq (some volunteer) (get claimed-by donation)) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= quality-rating u1) (<= quality-rating u10)) ERR-INVALID-PARAMETERS)
    
    ;; Update donation status
    (map-set donations donation-id (merge donation {
      status: "picked-up",
      pickup-time: (some stacks-block-height),
      quality-score: (some quality-rating)
    }))
    
    ;; Update global counters
    (var-set total-weight-rescued 
      (+ (var-get total-weight-rescued) (get weight-pounds donation)))
    
    ;; Update donor reliability
    (let (
      (donor (get donor donation))
      (new-reliability (calculate-reliability-impact donor quality-rating))
    )
      (match (map-get? donor-profiles donor)
        donor-profile
        (map-set donor-profiles donor (merge donor-profile {
          reliability-score: (if (> new-reliability u100) u100 new-reliability)
        }))
        true
      )
    )
    
    (ok true)
  )
)

;; Add food category with handling requirements
(define-public (add-food-category (category (string-ascii 50))
                                  (shelf-life-hours uint)
                                  (handling-requirements (string-utf8 200))
                                  (nutritional-value uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= nutritional-value u1) (<= nutritional-value u10)) ERR-INVALID-PARAMETERS)
    
    (map-set food-categories category {
      shelf-life-hours: shelf-life-hours,
      handling-requirements: handling-requirements,
      nutritional-value: nutritional-value
    })
    
    (ok true)
  )
)

;; Verify food quality (community verification)
(define-public (verify-food-quality (donation-id uint)
                                   (quality-rating uint)
                                   (freshness-rating uint)
                                   (packaging-rating uint)
                                   (comments (string-utf8 200)))
  (let (
    (verifier tx-sender)
  )
    (asserts! (is-some (map-get? donations donation-id)) ERR-DONATION-NOT-FOUND)
    (asserts! (and (>= quality-rating u1) (<= quality-rating u10)) ERR-INVALID-PARAMETERS)
    (asserts! (and (>= freshness-rating u1) (<= freshness-rating u10)) ERR-INVALID-PARAMETERS)
    (asserts! (and (>= packaging-rating u1) (<= packaging-rating u10)) ERR-INVALID-PARAMETERS)
    
    (map-set donation-verifications { donation-id: donation-id, verifier: verifier } {
      quality-rating: quality-rating,
      freshness-rating: freshness-rating,
      packaging-rating: packaging-rating,
      comments: comments,
      verification-time: stacks-block-height
    })
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-donation (donation-id uint))
  (map-get? donations donation-id)
)

(define-read-only (get-donor-profile (donor principal))
  (map-get? donor-profiles donor)
)

(define-read-only (get-food-category (category (string-ascii 50)))
  (map-get? food-categories category)
)

(define-read-only (get-total-impact)
  {
    total-weight-rescued: (var-get total-weight-rescued),
    total-donations: (var-get total-donations),
    estimated-meals: (* (var-get total-weight-rescued) u3) ;; Rough estimate: 1 pound = 3 meals
  }
)
