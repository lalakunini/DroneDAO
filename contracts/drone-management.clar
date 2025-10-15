;; Farm Drone DAO - Drone Management Contract
;; This contract handles drone registration, ownership, usage tracking, and maintenance

;; Constants for error handling
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-DRONE-NOT-FOUND (err u101))
(define-constant ERR-DRONE-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-DRONE-STATUS (err u103))
(define-constant ERR-USAGE-SLOT-OCCUPIED (err u104))
(define-constant ERR-INVALID-USAGE-TIME (err u105))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u106))
(define-constant ERR-MAINTENANCE-REQUIRED (err u107))
(define-constant ERR-DRONE-NOT-AVAILABLE (err u108))
(define-constant ERR-INVALID-OWNER-PERCENTAGE (err u109))
(define-constant ERR-OWNER-NOT-FOUND (err u110))

;; Contract deployer (DAO admin)
(define-constant CONTRACT-OWNER tx-sender)

;; Drone status constants
(define-constant STATUS-AVAILABLE u0)
(define-constant STATUS-IN-USE u1)
(define-constant STATUS-MAINTENANCE u2)
(define-constant STATUS-RETIRED u3)

;; Data structures

;; Drone information structure
(define-map drones
  { drone-id: uint }
  {
    model: (string-ascii 50),
    purchase-price: uint,
    current-value: uint,
    status: uint,
    flight-hours: uint,
    maintenance-hours: uint,
    last-maintenance: uint,
    next-maintenance-due: uint,
    created-at: uint,
    total-owners: uint
  }
)

;; Drone ownership tracking
(define-map drone-owners
  { drone-id: uint, owner: principal }
  {
    ownership-percentage: uint,
    investment: uint,
    joined-at: uint
  }
)

;; Usage booking system
(define-map usage-bookings
  { drone-id: uint, date: uint, time-slot: uint }
  {
    user: principal,
    duration: uint,
    purpose: (string-ascii 100),
    cost: uint,
    booked-at: uint,
    completed: bool
  }
)

;; Usage history tracking
(define-map usage-history
  { usage-id: uint }
  {
    drone-id: uint,
    user: principal,
    start-time: uint,
    end-time: uint,
    flight-time: uint,
    purpose: (string-ascii 100),
    cost-paid: uint,
    fuel-consumption: uint,
    area-covered: uint
  }
)

;; Maintenance records
(define-map maintenance-records
  { maintenance-id: uint }
  {
    drone-id: uint,
    performed-by: principal,
    maintenance-type: (string-ascii 50),
    cost: uint,
    description: (string-ascii 200),
    parts-replaced: (string-ascii 100),
    performed-at: uint,
    next-service-hours: uint
  }
)

;; Counter variables
(define-data-var drone-counter uint u0)
(define-data-var usage-counter uint u0)
(define-data-var maintenance-counter uint u0)

;; Pricing variables
(define-data-var hourly-rate uint u1000000) ;; 1 STX per hour default
(define-data-var maintenance-threshold uint u50) ;; 50 hours between maintenance

;; Public functions

;; Register a new drone in the system
(define-public (register-drone (model (string-ascii 50)) (purchase-price uint))
  (let
    (
      (new-drone-id (+ (var-get drone-counter) u1))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-none (map-get? drones {drone-id: new-drone-id})) ERR-DRONE-ALREADY-EXISTS)
    
    ;; Store drone information
    (map-set drones
      {drone-id: new-drone-id}
      {
        model: model,
        purchase-price: purchase-price,
        current-value: purchase-price,
        status: STATUS-AVAILABLE,
        flight-hours: u0,
        maintenance-hours: u0,
        last-maintenance: current-time,
        next-maintenance-due: (+ current-time (* (var-get maintenance-threshold) u3600)),
        created-at: current-time,
        total-owners: u0
      }
    )
    
    ;; Increment counter
    (var-set drone-counter new-drone-id)
    
    (ok new-drone-id)
  )
)

;; Add an owner to a drone with ownership percentage
(define-public (add-drone-owner (drone-id uint) (owner principal) (ownership-percentage uint) (investment uint))
  (let
    (
      (drone-info (unwrap! (map-get? drones {drone-id: drone-id}) ERR-DRONE-NOT-FOUND))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (and (> ownership-percentage u0) (<= ownership-percentage u100)) ERR-INVALID-OWNER-PERCENTAGE)
    
    ;; Add owner record
    (map-set drone-owners
      {drone-id: drone-id, owner: owner}
      {
        ownership-percentage: ownership-percentage,
        investment: investment,
        joined-at: current-time
      }
    )
    
    ;; Update drone total owners
    (map-set drones
      {drone-id: drone-id}
      (merge drone-info {total-owners: (+ (get total-owners drone-info) u1)})
    )
    
    (ok true)
  )
)

;; Book drone usage for a specific time slot
(define-public (book-drone-usage (drone-id uint) (date uint) (time-slot uint) (duration uint) (purpose (string-ascii 100)))
  (let
    (
      (drone-info (unwrap! (map-get? drones {drone-id: drone-id}) ERR-DRONE-NOT-FOUND))
      (booking-cost (* duration (var-get hourly-rate)))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
    )
    ;; Validation checks
    (asserts! (is-eq (get status drone-info) STATUS-AVAILABLE) ERR-DRONE-NOT-AVAILABLE)
    (asserts! (> duration u0) ERR-INVALID-USAGE-TIME)
    (asserts! (is-none (map-get? usage-bookings {drone-id: drone-id, date: date, time-slot: time-slot})) ERR-USAGE-SLOT-OCCUPIED)
    (asserts! (is-some (map-get? drone-owners {drone-id: drone-id, owner: tx-sender})) ERR-NOT-AUTHORIZED)
    
    ;; Check maintenance requirements
    (asserts! (< (get flight-hours drone-info) 
                 (+ (get maintenance-hours drone-info) (var-get maintenance-threshold))) 
              ERR-MAINTENANCE-REQUIRED)
    
    ;; Create booking
    (map-set usage-bookings
      {drone-id: drone-id, date: date, time-slot: time-slot}
      {
        user: tx-sender,
        duration: duration,
        purpose: purpose,
        cost: booking-cost,
        booked-at: current-time,
        completed: false
      }
    )
    
    (ok booking-cost)
  )
)

;; Complete a usage session and log flight hours
(define-public (complete-usage (drone-id uint) (date uint) (time-slot uint) (actual-flight-time uint) 
                              (fuel-consumption uint) (area-covered uint))
  (let
    (
      (booking-info (unwrap! (map-get? usage-bookings {drone-id: drone-id, date: date, time-slot: time-slot}) ERR-DRONE-NOT-FOUND))
      (drone-info (unwrap! (map-get? drones {drone-id: drone-id}) ERR-DRONE-NOT-FOUND))
      (new-usage-id (+ (var-get usage-counter) u1))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
    )
    (asserts! (is-eq tx-sender (get user booking-info)) ERR-NOT-AUTHORIZED)
    (asserts! (not (get completed booking-info)) ERR-INVALID-USAGE-TIME)
    
    ;; Log usage history
    (map-set usage-history
      {usage-id: new-usage-id}
      {
        drone-id: drone-id,
        user: tx-sender,
        start-time: (get booked-at booking-info),
        end-time: current-time,
        flight-time: actual-flight-time,
        purpose: (get purpose booking-info),
        cost-paid: (get cost booking-info),
        fuel-consumption: fuel-consumption,
        area-covered: area-covered
      }
    )
    
    ;; Update drone flight hours
    (map-set drones
      {drone-id: drone-id}
      (merge drone-info {flight-hours: (+ (get flight-hours drone-info) actual-flight-time)})
    )
    
    ;; Mark booking as completed
    (map-set usage-bookings
      {drone-id: drone-id, date: date, time-slot: time-slot}
      (merge booking-info {completed: true})
    )
    
    ;; Increment usage counter
    (var-set usage-counter new-usage-id)
    
    (ok new-usage-id)
  )
)

;; Record maintenance performed on a drone
(define-public (record-maintenance (drone-id uint) (maintenance-type (string-ascii 50)) 
                                  (cost uint) (description (string-ascii 200)) 
                                  (parts-replaced (string-ascii 100)) (next-service-hours uint))
  (let
    (
      (drone-info (unwrap! (map-get? drones {drone-id: drone-id}) ERR-DRONE-NOT-FOUND))
      (new-maintenance-id (+ (var-get maintenance-counter) u1))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
    )
    (asserts! (is-some (map-get? drone-owners {drone-id: drone-id, owner: tx-sender})) ERR-NOT-AUTHORIZED)
    
    ;; Record maintenance
    (map-set maintenance-records
      {maintenance-id: new-maintenance-id}
      {
        drone-id: drone-id,
        performed-by: tx-sender,
        maintenance-type: maintenance-type,
        cost: cost,
        description: description,
        parts-replaced: parts-replaced,
        performed-at: current-time,
        next-service-hours: next-service-hours
      }
    )
    
    ;; Update drone maintenance information
    (map-set drones
      {drone-id: drone-id}
      (merge drone-info {
        maintenance-hours: (get flight-hours drone-info),
        last-maintenance: current-time,
        next-maintenance-due: (+ current-time (* next-service-hours u3600)),
        status: STATUS-AVAILABLE
      })
    )
    
    ;; Increment maintenance counter
    (var-set maintenance-counter new-maintenance-id)
    
    (ok new-maintenance-id)
  )
)

;; Update drone status
(define-public (update-drone-status (drone-id uint) (new-status uint))
  (let
    (
      (drone-info (unwrap! (map-get? drones {drone-id: drone-id}) ERR-DRONE-NOT-FOUND))
    )
    (asserts! (is-some (map-get? drone-owners {drone-id: drone-id, owner: tx-sender})) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-status STATUS-RETIRED) ERR-INVALID-DRONE-STATUS)
    
    (map-set drones
      {drone-id: drone-id}
      (merge drone-info {status: new-status})
    )
    
    (ok true)
  )
)

;; Admin function to update hourly rate
(define-public (update-hourly-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set hourly-rate new-rate)
    (ok true)
  )
)

;; Read-only functions

;; Get drone information
(define-read-only (get-drone-info (drone-id uint))
  (map-get? drones {drone-id: drone-id})
)

;; Get drone ownership info for a specific owner
(define-read-only (get-drone-ownership (drone-id uint) (owner principal))
  (map-get? drone-owners {drone-id: drone-id, owner: owner})
)

;; Get usage booking information
(define-read-only (get-usage-booking (drone-id uint) (date uint) (time-slot uint))
  (map-get? usage-bookings {drone-id: drone-id, date: date, time-slot: time-slot})
)

;; Get usage history
(define-read-only (get-usage-history (usage-id uint))
  (map-get? usage-history {usage-id: usage-id})
)

;; Get maintenance record
(define-read-only (get-maintenance-record (maintenance-id uint))
  (map-get? maintenance-records {maintenance-id: maintenance-id})
)

;; Get current counters
(define-read-only (get-drone-count)
  (var-get drone-counter)
)

(define-read-only (get-usage-count)
  (var-get usage-counter)
)

(define-read-only (get-maintenance-count)
  (var-get maintenance-counter)
)

;; Get current hourly rate
(define-read-only (get-hourly-rate)
  (var-get hourly-rate)
)

;; Check if maintenance is due
(define-read-only (is-maintenance-due (drone-id uint))
  (match (map-get? drones {drone-id: drone-id})
    drone-info
      (>= (get flight-hours drone-info) 
          (+ (get maintenance-hours drone-info) (var-get maintenance-threshold)))
    false
  )
)

;; title: drone-management
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

