;; title: delivery-coordination
;; version: 1.0.0
;; summary: Delivery request management and coordination system
;; description: Handles end-to-end delivery lifecycle from request submission to completion with escrow payments

;; Error constants
(define-constant ERR-UNAUTHORIZED u100)
(define-constant ERR-INSUFFICIENT-PAYMENT u102)
(define-constant ERR-REQUEST-NOT-FOUND u103)
(define-constant ERR-OPERATOR-NOT-AVAILABLE u104)
(define-constant ERR-INVALID-STATUS u105)
(define-constant ERR-ALREADY-ASSIGNED u106)
(define-constant ERR-DELIVERY-EXPIRED u107)
(define-constant ERR-DISPUTE-PERIOD-EXPIRED u108)
(define-constant ERR-INVALID-RATING u109)
(define-constant ERR-ALREADY-COMPLETED u110)

;; Delivery status constants
(define-constant STATUS-PENDING u0)
(define-constant STATUS-ASSIGNED u1)
(define-constant STATUS-IN-TRANSIT u2)
(define-constant STATUS-DELIVERED u3)
(define-constant STATUS-CANCELLED u4)
(define-constant STATUS-DISPUTED u5)
(define-constant STATUS-RESOLVED u6)

;; Priority levels
(define-constant PRIORITY-STANDARD u0)
(define-constant PRIORITY-EXPRESS u1)
(define-constant PRIORITY-URGENT u2)

;; Data variables
(define-data-var next-request-id uint u1)
(define-data-var platform-fee-rate uint u250) ;; 2.5% in basis points
(define-data-var dispute-period uint u4320) ;; 30 days in blocks
(define-data-var delivery-timeout uint u1440) ;; 10 days in blocks

;; Data maps for delivery requests
(define-map delivery-requests
  uint ;; request-id
  {
    customer: principal,
    pickup-location: (string-ascii 100),
    delivery-location: (string-ascii 100),
    package-weight: uint, ;; in grams
    package-description: (string-ascii 200),
    priority-level: uint,
    delivery-fee: uint,
    platform-fee: uint,
    deadline: uint, ;; block height
    status: uint,
    created-at: uint,
    special-instructions: (string-ascii 300)
  }
)

;; Map for delivery assignments
(define-map delivery-assignments
  uint ;; request-id
  {
    operator: principal,
    drone-id: uint,
    assigned-at: uint,
    estimated-delivery: uint,
    pickup-confirmed: bool,
    delivery-confirmed: bool,
    customer-rating: (optional uint),
    operator-rating: (optional uint),
    completion-notes: (optional (string-ascii 200))
  }
)

;; Map for payment escrow
(define-map payment-escrow
  uint ;; request-id
  {
    total-amount: uint,
    operator-amount: uint,
    platform-amount: uint,
    released: bool,
    dispute-raised: bool,
    dispute-deadline: uint
  }
)

;; Map for dispute management
(define-map delivery-disputes
  uint ;; request-id
  {
    raised-by: principal,
    dispute-reason: (string-ascii 300),
    evidence-hash: (optional (buff 32)),
    resolution: (optional (string-ascii 200)),
    resolved: bool,
    resolution-block: (optional uint),
    awarded-to: (optional principal)
  }
)

;; Track customer's active requests
(define-map customer-requests
  principal
  (list 50 uint) ;; List of request IDs
)

;; Track operator's active deliveries
(define-map operator-deliveries
  principal
  (list 30 uint) ;; List of request IDs
)

;; Public functions

;; Submit a new delivery request
(define-public (submit-delivery-request
  (pickup-location (string-ascii 100))
  (delivery-location (string-ascii 100))
  (package-weight uint)
  (package-description (string-ascii 200))
  (priority-level uint)
  (deadline uint)
  (special-instructions (string-ascii 300))
  (delivery-fee uint)
)
  (let (
    (request-id (var-get next-request-id))
    (customer tx-sender)
    (platform-fee (/ (* delivery-fee (var-get platform-fee-rate)) u10000))
    (total-payment (+ delivery-fee platform-fee))
    (current-requests (default-to (list) (map-get? customer-requests customer)))
  )
    ;; Validate inputs
    (asserts! (<= priority-level PRIORITY-URGENT) (err ERR-INVALID-STATUS))
    (asserts! (> package-weight u0) (err ERR-INVALID-STATUS))
    (asserts! (> deadline stacks-block-height) (err ERR-DELIVERY-EXPIRED))
    
    ;; Check payment (in real implementation, would handle STX transfer)
    (asserts! (>= delivery-fee u1000) (err ERR-INSUFFICIENT-PAYMENT)) ;; Minimum 0.001 STX
    
    ;; Create delivery request
    (map-set delivery-requests request-id {
      customer: customer,
      pickup-location: pickup-location,
      delivery-location: delivery-location,
      package-weight: package-weight,
      package-description: package-description,
      priority-level: priority-level,
      delivery-fee: delivery-fee,
      platform-fee: platform-fee,
      deadline: deadline,
      status: STATUS-PENDING,
      created-at: stacks-block-height,
      special-instructions: special-instructions
    })
    
    ;; Initialize payment escrow
    (map-set payment-escrow request-id {
      total-amount: total-payment,
      operator-amount: delivery-fee,
      platform-amount: platform-fee,
      released: false,
      dispute-raised: false,
      dispute-deadline: (+ stacks-block-height (var-get dispute-period))
    })
    
    ;; Add to customer's request list
    (map-set customer-requests customer (unwrap! (as-max-len? (append current-requests request-id) u50) (err ERR-INVALID-STATUS)))
    
    ;; Increment request ID
    (var-set next-request-id (+ request-id u1))
    
    (ok request-id)
  )
)

;; Operator accepts a delivery request
(define-public (accept-delivery-request 
  (request-id uint)
  (drone-id uint)
  (estimated-delivery uint)
)
  (let (
    (operator tx-sender)
    (request-data (unwrap! (map-get? delivery-requests request-id) (err ERR-REQUEST-NOT-FOUND)))
    (current-deliveries (default-to (list) (map-get? operator-deliveries operator)))
  )
    ;; Validate request status
    (asserts! (is-eq (get status request-data) STATUS-PENDING) (err ERR-ALREADY-ASSIGNED))
    
    ;; Check deadline hasn't passed
    (asserts! (< stacks-block-height (get deadline request-data)) (err ERR-DELIVERY-EXPIRED))
    
    ;; Create assignment
    (map-set delivery-assignments request-id {
      operator: operator,
      drone-id: drone-id,
      assigned-at: stacks-block-height,
      estimated-delivery: estimated-delivery,
      pickup-confirmed: false,
      delivery-confirmed: false,
      customer-rating: none,
      operator-rating: none,
      completion-notes: none
    })
    
    ;; Update request status
    (map-set delivery-requests request-id (merge request-data { status: STATUS-ASSIGNED }))
    
    ;; Add to operator's delivery list
    (map-set operator-deliveries operator (unwrap! (as-max-len? (append current-deliveries request-id) u30) (err ERR-INVALID-STATUS)))
    
    (ok true)
  )
)

;; Confirm package pickup
(define-public (confirm-pickup (request-id uint))
  (let (
    (operator tx-sender)
    (assignment-data (unwrap! (map-get? delivery-assignments request-id) (err ERR-REQUEST-NOT-FOUND)))
    (request-data (unwrap! (map-get? delivery-requests request-id) (err ERR-REQUEST-NOT-FOUND)))
  )
    ;; Only assigned operator can confirm pickup
    (asserts! (is-eq (get operator assignment-data) operator) (err ERR-UNAUTHORIZED))
    
    ;; Update assignment
    (map-set delivery-assignments request-id (merge assignment-data { pickup-confirmed: true }))
    
    ;; Update request status
    (map-set delivery-requests request-id (merge request-data { status: STATUS-IN-TRANSIT }))
    
    (ok true)
  )
)

;; Confirm package delivery
(define-public (confirm-delivery (request-id uint) (completion-notes (string-ascii 200)))
  (let (
    (operator tx-sender)
    (assignment-data (unwrap! (map-get? delivery-assignments request-id) (err ERR-REQUEST-NOT-FOUND)))
    (request-data (unwrap! (map-get? delivery-requests request-id) (err ERR-REQUEST-NOT-FOUND)))
  )
    ;; Only assigned operator can confirm delivery
    (asserts! (is-eq (get operator assignment-data) operator) (err ERR-UNAUTHORIZED))
    
    ;; Must have confirmed pickup first
    (asserts! (get pickup-confirmed assignment-data) (err ERR-INVALID-STATUS))
    
    ;; Update assignment
    (map-set delivery-assignments request-id (merge assignment-data {
      delivery-confirmed: true,
      completion-notes: (some completion-notes)
    }))
    
    ;; Update request status
    (map-set delivery-requests request-id (merge request-data { status: STATUS-DELIVERED }))
    
    (ok true)
  )
)

;; Customer confirms receipt and rates the service
(define-public (confirm-receipt-and-rate (request-id uint) (rating uint))
  (let (
    (customer tx-sender)
    (request-data (unwrap! (map-get? delivery-requests request-id) (err ERR-REQUEST-NOT-FOUND)))
    (assignment-data (unwrap! (map-get? delivery-assignments request-id) (err ERR-REQUEST-NOT-FOUND)))
    (escrow-data (unwrap! (map-get? payment-escrow request-id) (err ERR-REQUEST-NOT-FOUND)))
  )
    ;; Only customer can confirm receipt
    (asserts! (is-eq (get customer request-data) customer) (err ERR-UNAUTHORIZED))
    
    ;; Validate rating
    (asserts! (and (>= rating u1) (<= rating u10)) (err ERR-INVALID-RATING))
    
    ;; Must be delivered status
    (asserts! (is-eq (get status request-data) STATUS-DELIVERED) (err ERR-INVALID-STATUS))
    
    ;; Payment must not be already released
    (asserts! (not (get released escrow-data)) (err ERR-ALREADY-COMPLETED))
    
    ;; Update assignment with rating
    (map-set delivery-assignments request-id (merge assignment-data { customer-rating: (some rating) }))
    
    ;; Release payment to operator
    (map-set payment-escrow request-id (merge escrow-data { released: true }))
    
    (ok true)
  )
)

;; Raise a dispute
(define-public (raise-dispute 
  (request-id uint)
  (dispute-reason (string-ascii 300))
  (evidence-hash (optional (buff 32)))
)
  (let (
    (disputer tx-sender)
    (request-data (unwrap! (map-get? delivery-requests request-id) (err ERR-REQUEST-NOT-FOUND)))
    (assignment-data (unwrap! (map-get? delivery-assignments request-id) (err ERR-REQUEST-NOT-FOUND)))
    (escrow-data (unwrap! (map-get? payment-escrow request-id) (err ERR-REQUEST-NOT-FOUND)))
  )
    ;; Only customer or operator can raise dispute
    (asserts! (or (is-eq disputer (get customer request-data)) 
                  (is-eq disputer (get operator assignment-data))) (err ERR-UNAUTHORIZED))
    
    ;; Check dispute period hasn't expired
    (asserts! (< stacks-block-height (get dispute-deadline escrow-data)) (err ERR-DISPUTE-PERIOD-EXPIRED))
    
    ;; Payment must not be released yet
    (asserts! (not (get released escrow-data)) (err ERR-ALREADY-COMPLETED))
    
    ;; Create dispute record
    (map-set delivery-disputes request-id {
      raised-by: disputer,
      dispute-reason: dispute-reason,
      evidence-hash: evidence-hash,
      resolution: none,
      resolved: false,
      resolution-block: none,
      awarded-to: none
    })
    
    ;; Update escrow to reflect dispute
    (map-set payment-escrow request-id (merge escrow-data { dispute-raised: true }))
    
    ;; Update request status
    (map-set delivery-requests request-id (merge request-data { status: STATUS-DISPUTED }))
    
    (ok true)
  )
)

;; Cancel a delivery request (only if pending)
(define-public (cancel-delivery-request (request-id uint))
  (let (
    (customer tx-sender)
    (request-data (unwrap! (map-get? delivery-requests request-id) (err ERR-REQUEST-NOT-FOUND)))
    (escrow-data (unwrap! (map-get? payment-escrow request-id) (err ERR-REQUEST-NOT-FOUND)))
  )
    ;; Only customer can cancel
    (asserts! (is-eq (get customer request-data) customer) (err ERR-UNAUTHORIZED))
    
    ;; Can only cancel if pending
    (asserts! (is-eq (get status request-data) STATUS-PENDING) (err ERR-INVALID-STATUS))
    
    ;; Update request status
    (map-set delivery-requests request-id (merge request-data { status: STATUS-CANCELLED }))
    
    ;; Release payment back to customer (in real implementation)
    (map-set payment-escrow request-id (merge escrow-data { released: true }))
    
    (ok true)
  )
)

;; Read-only functions

;; Get delivery request details
(define-read-only (get-delivery-request (request-id uint))
  (map-get? delivery-requests request-id)
)

;; Get delivery assignment details
(define-read-only (get-delivery-assignment (request-id uint))
  (map-get? delivery-assignments request-id)
)

;; Get payment escrow details
(define-read-only (get-payment-escrow (request-id uint))
  (map-get? payment-escrow request-id)
)

;; Get dispute details
(define-read-only (get-dispute-details (request-id uint))
  (map-get? delivery-disputes request-id)
)

;; Get customer's requests
(define-read-only (get-customer-requests (customer principal))
  (map-get? customer-requests customer)
)

;; Get operator's deliveries
(define-read-only (get-operator-deliveries (operator principal))
  (map-get? operator-deliveries operator)
)

;; Get full delivery information
(define-read-only (get-delivery-info (request-id uint))
  (let (
    (request (map-get? delivery-requests request-id))
    (assignment (map-get? delivery-assignments request-id))
    (escrow (map-get? payment-escrow request-id))
    (dispute (map-get? delivery-disputes request-id))
  )
    {
      request: request,
      assignment: assignment,
      escrow: escrow,
      dispute: dispute
    }
  )
)

;; Get platform statistics
(define-read-only (get-platform-delivery-stats)
  {
    total-requests: (- (var-get next-request-id) u1),
    platform-fee-rate: (var-get platform-fee-rate),
    dispute-period: (var-get dispute-period),
    delivery-timeout: (var-get delivery-timeout)
  }
)

;; Check if request is eligible for auto-completion (no disputes after timeout)
(define-read-only (is-eligible-for-auto-complete (request-id uint))
  (match (map-get? payment-escrow request-id)
    escrow-data
    (and 
      (not (get released escrow-data))
      (not (get dispute-raised escrow-data))
      (> stacks-block-height (get dispute-deadline escrow-data))
    )
    false
  )
)

;; Calculate delivery statistics for an operator
(define-read-only (get-operator-delivery-stats (operator principal))
  (let (
    (deliveries (default-to (list) (map-get? operator-deliveries operator)))
  )
    {
      active-deliveries: (len deliveries),
      operator: operator
    }
  )
)

