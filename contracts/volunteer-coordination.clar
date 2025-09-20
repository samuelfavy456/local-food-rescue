;; Volunteer Coordination Contract
;; Manages volunteer registration, route optimization, delivery tracking, and reward system

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-VOLUNTEER-NOT-FOUND (err u201))
(define-constant ERR-ROUTE-NOT-FOUND (err u202))
(define-constant ERR-DELIVERY-NOT-FOUND (err u203))
(define-constant ERR-INVALID-PARAMETERS (err u204))
(define-constant ERR-ROUTE-FULL (err u205))
(define-constant ERR-ALREADY-ASSIGNED (err u206))
(define-constant MAX-ROUTE-CAPACITY u10)

;; Data Variables
(define-data-var next-route-id uint u1)
(define-data-var next-delivery-id uint u1)
(define-data-var total-volunteers uint u0)
(define-data-var total-deliveries-completed uint u0)

;; Data Maps
(define-map volunteer-profiles principal {
  name: (string-utf8 100),
  transportation-type: (string-ascii 20), ;; "car", "bike", "walking", "truck"
  capacity-pounds: uint,
  availability-hours: (list 24 bool), ;; 24-hour availability schedule
  service-area: (string-utf8 200),
  contact-info: (string-utf8 200),
  total-deliveries: uint,
  total-weight-delivered: uint,
  reliability-score: uint, ;; 0-100 scale
  reward-points: uint,
  join-date: uint,
  is-active: bool
})

(define-map delivery-routes uint {
  coordinator: principal,
  route-date: uint,
  pickup-locations: (list 10 (string-utf8 200)),
  delivery-locations: (list 10 (string-utf8 200)),
  estimated-duration: uint,
  total-weight: uint,
  status: (string-ascii 20), ;; "planned", "in-progress", "completed", "cancelled"
  assigned-volunteers: (list 5 principal),
  created-time: uint
})

(define-map volunteer-assignments { route-id: uint, volunteer: principal } {
  role: (string-ascii 30), ;; "driver", "helper", "coordinator"
  assigned-time: uint,
  acceptance-status: (string-ascii 20) ;; "pending", "accepted", "declined"
})

(define-map delivery-tracking uint {
  route-id: uint,
  volunteer: principal,
  pickup-time: (optional uint),
  delivery-time: (optional uint),
  weight-delivered: uint,
  recipient-info: (string-utf8 200),
  delivery-notes: (string-utf8 300),
  photo-verification: bool,
  quality-rating: (optional uint) ;; 1-10 scale from recipient
})

(define-map volunteer-rewards principal {
  weekly-points: uint,
  monthly-points: uint,
  lifetime-points: uint,
  current-streak: uint, ;; Consecutive weeks active
  badges-earned: (list 10 (string-ascii 30)),
  redemption-history: (list 20 uint) ;; Block heights of redemptions
})

(define-map impact-metrics principal {
  meals-delivered: uint,
  weight-rescued: uint,
  co2-saved: uint, ;; Estimated CO2 savings in grams
  families-served: uint,
  community-score: uint ;; Overall community impact score
})

;; Private Functions
(define-private (calculate-route-efficiency (pickup-count uint) (total-weight uint) (duration uint))
  (if (and (> duration u0) (> pickup-count u0))
    (/ (* total-weight pickup-count) duration)
    u0
  )
)

(define-private (update-volunteer-reliability (volunteer principal) (on-time bool))
  (match (map-get? volunteer-profiles volunteer)
    profile
    (let (
      (current-score (get reliability-score profile))
      (total-deliveries (get total-deliveries profile))
      (adjustment (if on-time u5 (- u0 u3)))
    )
      (map-set volunteer-profiles volunteer (merge profile {
        reliability-score: (if (> (+ current-score adjustment) u100) 
                             u100 
                             (+ current-score adjustment))
      }))
    )
    false
  )
)

(define-private (award-points (volunteer principal) (base-points uint) (weight-delivered uint))
  (let (
    (weight-bonus (/ weight-delivered u10)) ;; 1 point per 10 pounds
    (total-points (+ base-points weight-bonus))
  )
    (match (map-get? volunteer-rewards volunteer)
      rewards
      (map-set volunteer-rewards volunteer (merge rewards {
        weekly-points: (+ (get weekly-points rewards) total-points),
        monthly-points: (+ (get monthly-points rewards) total-points),
        lifetime-points: (+ (get lifetime-points rewards) total-points)
      }))
      ;; Initialize if first time
      (map-set volunteer-rewards volunteer {
        weekly-points: total-points,
        monthly-points: total-points,
        lifetime-points: total-points,
        current-streak: u1,
        badges-earned: (list),
        redemption-history: (list)
      })
    )
  )
)

;; Public Functions

;; Register as a volunteer
(define-public (register-volunteer (name (string-utf8 100))
                                  (transportation-type (string-ascii 20))
                                  (capacity-pounds uint)
                                  (availability-hours (list 24 bool))
                                  (service-area (string-utf8 200))
                                  (contact-info (string-utf8 200)))
  (let (
    (volunteer tx-sender)
  )
    (asserts! (> capacity-pounds u0) ERR-INVALID-PARAMETERS)
    
    (map-set volunteer-profiles volunteer {
      name: name,
      transportation-type: transportation-type,
      capacity-pounds: capacity-pounds,
      availability-hours: availability-hours,
      service-area: service-area,
      contact-info: contact-info,
      total-deliveries: u0,
      total-weight-delivered: u0,
      reliability-score: u80, ;; Start with good score
      reward-points: u0,
      join-date: stacks-block-height,
      is-active: true
    })
    
    ;; Initialize impact metrics
    (map-set impact-metrics volunteer {
      meals-delivered: u0,
      weight-rescued: u0,
      co2-saved: u0,
      families-served: u0,
      community-score: u0
    })
    
    ;; Update global counter
    (var-set total-volunteers (+ (var-get total-volunteers) u1))
    
    (ok true)
  )
)

;; Create a delivery route
(define-public (create-route (pickup-locations (list 10 (string-utf8 200)))
                            (delivery-locations (list 10 (string-utf8 200)))
                            (estimated-duration uint)
                            (total-weight uint))
  (let (
    (route-id (var-get next-route-id))
    (coordinator tx-sender)
  )
    (asserts! (> total-weight u0) ERR-INVALID-PARAMETERS)
    (asserts! (> estimated-duration u0) ERR-INVALID-PARAMETERS)
    (asserts! (> (len pickup-locations) u0) ERR-INVALID-PARAMETERS)
    
    (map-set delivery-routes route-id {
      coordinator: coordinator,
      route-date: stacks-block-height,
      pickup-locations: pickup-locations,
      delivery-locations: delivery-locations,
      estimated-duration: estimated-duration,
      total-weight: total-weight,
      status: "planned",
      assigned-volunteers: (list),
      created-time: stacks-block-height
    })
    
    (var-set next-route-id (+ route-id u1))
    (ok route-id)
  )
)

;; Assign volunteer to route
(define-public (assign-volunteer (route-id uint) (volunteer principal) (role (string-ascii 30)))
  (let (
    (assigner tx-sender)
    (route (unwrap! (map-get? delivery-routes route-id) ERR-ROUTE-NOT-FOUND))
  )
    (asserts! (is-eq assigner (get coordinator route)) ERR-NOT-AUTHORIZED)
    (asserts! (< (len (get assigned-volunteers route)) MAX-ROUTE-CAPACITY) ERR-ROUTE-FULL)
    (asserts! (is-some (map-get? volunteer-profiles volunteer)) ERR-VOLUNTEER-NOT-FOUND)
    
    ;; Check if already assigned
    (asserts! (is-none (map-get? volunteer-assignments { route-id: route-id, volunteer: volunteer }))
              ERR-ALREADY-ASSIGNED)
    
    ;; Create assignment
    (map-set volunteer-assignments { route-id: route-id, volunteer: volunteer } {
      role: role,
      assigned-time: stacks-block-height,
      acceptance-status: "pending"
    })
    
    ;; Update route with volunteer
    (map-set delivery-routes route-id (merge route {
      assigned-volunteers: (unwrap! (as-max-len? (append (get assigned-volunteers route) volunteer) u5) ERR-ROUTE-FULL)
    }))
    
    (ok true)
  )
)

;; Accept or decline route assignment
(define-public (respond-to-assignment (route-id uint) (accept bool))
  (let (
    (volunteer tx-sender)
    (assignment (unwrap! (map-get? volunteer-assignments { route-id: route-id, volunteer: volunteer }) ERR-NOT-AUTHORIZED))
  )
    (map-set volunteer-assignments { route-id: route-id, volunteer: volunteer } (merge assignment {
      acceptance-status: (if accept "accepted" "declined")
    }))
    
    (ok true)
  )
)

;; Start delivery route
(define-public (start-delivery (route-id uint))
  (let (
    (volunteer tx-sender)
    (route (unwrap! (map-get? delivery-routes route-id) ERR-ROUTE-NOT-FOUND))
    (delivery-id (var-get next-delivery-id))
  )
    ;; Verify volunteer is assigned and accepted
    (let (
      (assignment (unwrap! (map-get? volunteer-assignments { route-id: route-id, volunteer: volunteer }) ERR-NOT-AUTHORIZED))
    )
      (asserts! (is-eq (get acceptance-status assignment) "accepted") ERR-NOT-AUTHORIZED)
    )
    
    ;; Create delivery tracking record
    (map-set delivery-tracking delivery-id {
      route-id: route-id,
      volunteer: volunteer,
      pickup-time: (some stacks-block-height),
      delivery-time: none,
      weight-delivered: u0,
      recipient-info: u"",
      delivery-notes: u"",
      photo-verification: false,
      quality-rating: none
    })
    
    ;; Update route status
    (map-set delivery-routes route-id (merge route {
      status: "in-progress"
    }))
    
    (var-set next-delivery-id (+ delivery-id u1))
    (ok delivery-id)
  )
)

;; Complete delivery
(define-public (complete-delivery (delivery-id uint)
                                 (weight-delivered uint)
                                 (recipient-info (string-utf8 200))
                                 (delivery-notes (string-utf8 300))
                                 (photo-verification bool))
  (let (
    (volunteer tx-sender)
    (delivery (unwrap! (map-get? delivery-tracking delivery-id) ERR-DELIVERY-NOT-FOUND))
  )
    (asserts! (is-eq volunteer (get volunteer delivery)) ERR-NOT-AUTHORIZED)
    (asserts! (> weight-delivered u0) ERR-INVALID-PARAMETERS)
    
    ;; Update delivery record
    (map-set delivery-tracking delivery-id (merge delivery {
      delivery-time: (some stacks-block-height),
      weight-delivered: weight-delivered,
      recipient-info: recipient-info,
      delivery-notes: delivery-notes,
      photo-verification: photo-verification
    }))
    
    ;; Update volunteer profile
    (match (map-get? volunteer-profiles volunteer)
      profile
      (map-set volunteer-profiles volunteer (merge profile {
        total-deliveries: (+ (get total-deliveries profile) u1),
        total-weight-delivered: (+ (get total-weight-delivered profile) weight-delivered)
      }))
      true
    )
    
    ;; Award points
    (award-points volunteer u20 weight-delivered) ;; Base 20 points per delivery
    
    ;; Update impact metrics
    (match (map-get? impact-metrics volunteer)
      metrics
      (map-set impact-metrics volunteer (merge metrics {
        meals-delivered: (+ (get meals-delivered metrics) (* weight-delivered u3)), ;; 1 pound = ~3 meals
        weight-rescued: (+ (get weight-rescued metrics) weight-delivered),
        co2-saved: (+ (get co2-saved metrics) (* weight-delivered u1000)), ;; Rough estimate
        families-served: (+ (get families-served metrics) u1),
        community-score: (+ (get community-score metrics) u10)
      }))
      true
    )
    
    ;; Update global counter
    (var-set total-deliveries-completed (+ (var-get total-deliveries-completed) u1))
    
    ;; Update reliability (assuming on-time for now)
    (update-volunteer-reliability volunteer true)
    
    (ok true)
  )
)

;; Rate delivery quality (by recipient)
(define-public (rate-delivery (delivery-id uint) (quality-rating uint))
  (let (
    (delivery (unwrap! (map-get? delivery-tracking delivery-id) ERR-DELIVERY-NOT-FOUND))
  )
    (asserts! (and (>= quality-rating u1) (<= quality-rating u10)) ERR-INVALID-PARAMETERS)
    (asserts! (is-some (get delivery-time delivery)) ERR-INVALID-PARAMETERS) ;; Must be completed
    
    (map-set delivery-tracking delivery-id (merge delivery {
      quality-rating: (some quality-rating)
    }))
    
    ;; Bonus points for high ratings
    (if (>= quality-rating u8)
      (begin
        (award-points (get volunteer delivery) u5 u0) ;; Bonus 5 points for quality
        (ok true)
      )
      (ok true)
    )
  )
)

;; Update availability schedule
(define-public (update-availability (availability-hours (list 24 bool)))
  (let (
    (volunteer tx-sender)
    (profile (unwrap! (map-get? volunteer-profiles volunteer) ERR-VOLUNTEER-NOT-FOUND))
  )
    (map-set volunteer-profiles volunteer (merge profile {
      availability-hours: availability-hours
    }))
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-volunteer-profile (volunteer principal))
  (map-get? volunteer-profiles volunteer)
)

(define-read-only (get-delivery-route (route-id uint))
  (map-get? delivery-routes route-id)
)

(define-read-only (get-delivery-details (delivery-id uint))
  (map-get? delivery-tracking delivery-id)
)

(define-read-only (get-volunteer-rewards (volunteer principal))
  (map-get? volunteer-rewards volunteer)
)

(define-read-only (get-impact-metrics (volunteer principal))
  (map-get? impact-metrics volunteer)
)

(define-read-only (get-system-stats)
  {
    total-volunteers: (var-get total-volunteers),
    total-deliveries-completed: (var-get total-deliveries-completed),
    next-route-id: (var-get next-route-id),
    next-delivery-id: (var-get next-delivery-id)
  }
)
