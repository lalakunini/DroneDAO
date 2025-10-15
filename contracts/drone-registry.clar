;; title: drone-registry
;; version: 1.0.0
;; summary: Drone operator registration and fleet management system
;; description: Manages drone operators, their fleets, and performance metrics for the DroneDAO platform

;; Error constants
(define-constant ERR-UNAUTHORIZED u100)
(define-constant ERR-ALREADY-REGISTERED u101)
(define-constant ERR-NOT-FOUND u102)
(define-constant ERR-INVALID-STATUS u103)
(define-constant ERR-INSUFFICIENT-REPUTATION u104)
(define-constant ERR-ALREADY-EXISTS u105)

;; Status constants
(define-constant STATUS-INACTIVE u0)
(define-constant STATUS-AVAILABLE u1)
(define-constant STATUS-BUSY u2)
(define-constant STATUS-MAINTENANCE u3)
(define-constant STATUS-SUSPENDED u4)

;; Data variables
(define-data-var next-operator-id uint u1)
(define-data-var next-drone-id uint u1)
(define-data-var platform-fee-rate uint u250) ;; 2.5% in basis points
(define-data-var minimum-reputation uint u500) ;; Minimum reputation score out of 1000

;; Data maps for operator information
(define-map operators
  principal
  {
    operator-id: uint,
    name: (string-ascii 50),
    registration-block: uint,
    total-deliveries: uint,
    successful-deliveries: uint,
    reputation-score: uint,
    status: uint,
    service-regions: (list 10 (string-ascii 20)),
    contact-info: (string-ascii 100)
  }
)

;; Data maps for drone fleet management
(define-map drones
  uint ;; drone-id
  {
    operator: principal,
    model: (string-ascii 30),
    max-weight: uint, ;; in grams
    max-distance: uint, ;; in kilometers
    battery-life: uint, ;; in minutes
    status: uint,
    current-location: (string-ascii 50),
    registration-block: uint,
    total-flight-hours: uint,
    maintenance-due: uint ;; block height when maintenance is due
  }
)

;; Map to track drones owned by each operator
(define-map operator-drones
  principal
  (list 20 uint) ;; List of drone IDs
)

;; Map to track operator service areas and pricing
(define-map operator-pricing
  principal
  {
    base-rate: uint, ;; STX per kilometer
    weight-multiplier: uint, ;; Additional rate per 100g
    priority-multiplier: uint, ;; Multiplier for priority deliveries
    minimum-fee: uint ;; Minimum delivery fee in STX
  }
)

;; Public functions

;; Register a new drone operator
(define-public (register-operator 
  (name (string-ascii 50))
  (service-regions (list 10 (string-ascii 20)))
  (contact-info (string-ascii 100))
  (base-rate uint)
  (weight-multiplier uint)
  (priority-multiplier uint)
  (minimum-fee uint)
)
  (let (
    (operator tx-sender)
    (current-id (var-get next-operator-id))
  )
    ;; Check if operator is already registered
    (asserts! (is-none (map-get? operators operator)) (err ERR-ALREADY-REGISTERED))
    
    ;; Register the operator
    (map-set operators operator {
      operator-id: current-id,
      name: name,
      registration-block: stacks-block-height,
      total-deliveries: u0,
      successful-deliveries: u0,
      reputation-score: u750, ;; Start with decent reputation
      status: STATUS-AVAILABLE,
      service-regions: service-regions,
      contact-info: contact-info
    })
    
    ;; Set pricing information
    (map-set operator-pricing operator {
      base-rate: base-rate,
      weight-multiplier: weight-multiplier,
      priority-multiplier: priority-multiplier,
      minimum-fee: minimum-fee
    })
    
    ;; Initialize empty drone list
    (map-set operator-drones operator (list))
    
    ;; Increment operator ID counter
    (var-set next-operator-id (+ current-id u1))
    
    (ok current-id)
  )
)

;; Register a new drone for an operator
(define-public (register-drone
  (model (string-ascii 30))
  (max-weight uint)
  (max-distance uint)
  (battery-life uint)
  (current-location (string-ascii 50))
)
  (let (
    (operator tx-sender)
    (drone-id (var-get next-drone-id))
    (operator-data (unwrap! (map-get? operators operator) (err ERR-NOT-FOUND)))
    (current-drones (default-to (list) (map-get? operator-drones operator)))
  )
    ;; Only registered operators can add drones
    (asserts! (is-some (map-get? operators operator)) (err ERR-UNAUTHORIZED))
    
    ;; Register the drone
    (map-set drones drone-id {
      operator: operator,
      model: model,
      max-weight: max-weight,
      max-distance: max-distance,
      battery-life: battery-life,
      status: STATUS-AVAILABLE,
      current-location: current-location,
      registration-block: stacks-block-height,
      total-flight-hours: u0,
      maintenance-due: (+ stacks-block-height u4320) ;; 30 days from now
    })
    
    ;; Add drone to operator's fleet
    (map-set operator-drones operator (unwrap! (as-max-len? (append current-drones drone-id) u20) (err ERR-ALREADY-EXISTS)))
    
    ;; Increment drone ID counter
    (var-set next-drone-id (+ drone-id u1))
    
    (ok drone-id)
  )
)

;; Update drone status
(define-public (update-drone-status (drone-id uint) (new-status uint))
  (let (
    (drone-data (unwrap! (map-get? drones drone-id) (err ERR-NOT-FOUND)))
  )
    ;; Only the drone owner can update status
    (asserts! (is-eq (get operator drone-data) tx-sender) (err ERR-UNAUTHORIZED))
    
    ;; Validate status value
    (asserts! (<= new-status STATUS-SUSPENDED) (err ERR-INVALID-STATUS))
    
    ;; Update the drone status
    (map-set drones drone-id (merge drone-data { status: new-status }))
    
    (ok true)
  )
)

;; Update drone location
(define-public (update-drone-location (drone-id uint) (new-location (string-ascii 50)))
  (let (
    (drone-data (unwrap! (map-get? drones drone-id) (err ERR-NOT-FOUND)))
  )
    ;; Only the drone owner can update location
    (asserts! (is-eq (get operator drone-data) tx-sender) (err ERR-UNAUTHORIZED))
    
    ;; Update the drone location
    (map-set drones drone-id (merge drone-data { current-location: new-location }))
    
    (ok true)
  )
)

;; Update operator reputation after delivery completion
(define-public (update-operator-reputation 
  (operator principal) 
  (successful bool)
  (delivery-rating uint) ;; Rating from 1-10
)
  (let (
    (operator-data (unwrap! (map-get? operators operator) (err ERR-NOT-FOUND)))
    (current-reputation (get reputation-score operator-data))
    (total-deliveries (get total-deliveries operator-data))
    (successful-deliveries (get successful-deliveries operator-data))
    (new-total (+ total-deliveries u1))
    (new-successful (if successful (+ successful-deliveries u1) successful-deliveries))
    ;; Calculate new reputation based on success rate and recent rating
    (success-rate (* (/ new-successful new-total) u1000))
    (rating-adjustment (if successful (* delivery-rating u10) u0))
    (new-reputation (/ (+ (* current-reputation u9) (+ success-rate rating-adjustment)) u10))
  )
    ;; Update operator statistics
    (map-set operators operator (merge operator-data {
      total-deliveries: new-total,
      successful-deliveries: new-successful,
      reputation-score: (if (> new-reputation u1000) u1000 new-reputation)
    }))
    
    (ok true)
  )
)

;; Update operator pricing
(define-public (update-pricing
  (base-rate uint)
  (weight-multiplier uint)
  (priority-multiplier uint)
  (minimum-fee uint)
)
  (let (
    (operator tx-sender)
  )
    ;; Only registered operators can update pricing
    (asserts! (is-some (map-get? operators operator)) (err ERR-UNAUTHORIZED))
    
    ;; Update pricing information
    (map-set operator-pricing operator {
      base-rate: base-rate,
      weight-multiplier: weight-multiplier,
      priority-multiplier: priority-multiplier,
      minimum-fee: minimum-fee
    })
    
    (ok true)
  )
)

;; Read-only functions

;; Get operator information
(define-read-only (get-operator (operator principal))
  (map-get? operators operator)
)

;; Get drone information
(define-read-only (get-drone (drone-id uint))
  (map-get? drones drone-id)
)

;; Get operator's drone fleet
(define-read-only (get-operator-drones (operator principal))
  (map-get? operator-drones operator)
)

;; Get operator pricing information
(define-read-only (get-operator-pricing (operator principal))
  (map-get? operator-pricing operator)
)

;; Check if operator meets minimum reputation requirement
(define-read-only (is-operator-qualified (operator principal))
  (match (map-get? operators operator)
    operator-data (>= (get reputation-score operator-data) (var-get minimum-reputation))
    false
  )
)

;; Get available drones in a region
(define-read-only (get-available-drones-in-region (region (string-ascii 20)))
  ;; This is a simplified version - in practice, you'd filter by location and availability
  (var-get next-drone-id)
)

;; Calculate delivery fee estimate
(define-read-only (calculate-delivery-fee 
  (operator principal)
  (distance uint)
  (weight uint)
  (is-priority bool)
)
  (match (map-get? operator-pricing operator)
    pricing-data
    (let (
      (base-cost (* distance (get base-rate pricing-data)))
      (weight-cost (* (/ weight u100) (get weight-multiplier pricing-data)))
      (priority-cost (if is-priority (* base-cost (get priority-multiplier pricing-data)) u0))
      (total-cost (+ base-cost weight-cost priority-cost))
    )
      (if (>= total-cost (get minimum-fee pricing-data))
        (some total-cost)
        (some (get minimum-fee pricing-data))
      )
    )
    none
  )
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-operators: (- (var-get next-operator-id) u1),
    total-drones: (- (var-get next-drone-id) u1),
    platform-fee-rate: (var-get platform-fee-rate),
    minimum-reputation: (var-get minimum-reputation)
  }
)

