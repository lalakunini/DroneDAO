;; Farm Drone DAO - Governance Contract
;; This contract handles member management, voting, fund allocation, and DAO governance

;; Constants for error handling
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-ALREADY-MEMBER (err u201))
(define-constant ERR-NOT-MEMBER (err u202))
(define-constant ERR-INSUFFICIENT-STAKE (err u203))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u204))
(define-constant ERR-PROPOSAL-EXPIRED (err u205))
(define-constant ERR-ALREADY-VOTED (err u206))
(define-constant ERR-PROPOSAL-NOT-ACTIVE (err u207))
(define-constant ERR-INSUFFICIENT-FUNDS (err u208))
(define-constant ERR-INVALID-PROPOSAL-TYPE (err u209))
(define-constant ERR-QUORUM-NOT-MET (err u210))
(define-constant ERR-PROPOSAL-REJECTED (err u211))
(define-constant ERR-INVALID-STAKE-AMOUNT (err u212))
(define-constant ERR-MEMBER-HAS-ACTIVE-STAKE (err u213))

;; Contract deployer (DAO founder)
(define-constant DAO-FOUNDER tx-sender)

;; Governance constants
(define-constant MIN-MEMBER-STAKE u5000000) ;; 5 STX minimum stake
(define-constant PROPOSAL-DURATION u144) ;; 144 blocks (~24 hours)
(define-constant QUORUM-THRESHOLD u60) ;; 60% of total voting power
(define-constant APPROVAL-THRESHOLD u51) ;; 51% approval needed

;; Proposal types
(define-constant PROPOSAL-DRONE-PURCHASE u1)
(define-constant PROPOSAL-FUND-ALLOCATION u2)
(define-constant PROPOSAL-GOVERNANCE-CHANGE u3)
(define-constant PROPOSAL-MEMBER-REMOVAL u4)
(define-constant PROPOSAL-MAINTENANCE-FUND u5)

;; Member status constants
(define-constant MEMBER-ACTIVE u1)
(define-constant MEMBER-INACTIVE u2)
(define-constant MEMBER-SUSPENDED u3)

;; Data structures

;; DAO member information
(define-map members
  { member: principal }
  {
    stake-amount: uint,
    voting-power: uint,
    joined-at: uint,
    status: uint,
    proposals-created: uint,
    votes-cast: uint,
    total-contributions: uint,
    farm-location: (string-ascii 100),
    farm-size: uint
  }
)

;; Governance proposals
(define-map proposals
  { proposal-id: uint }
  {
    proposer: principal,
    proposal-type: uint,
    title: (string-ascii 100),
    description: (string-ascii 500),
    funding-amount: uint,
    target-address: (optional principal),
    created-at: uint,
    voting-ends-at: uint,
    votes-for: uint,
    votes-against: uint,
    total-voters: uint,
    executed: bool,
    approved: bool
  }
)

;; Vote tracking
(define-map votes
  { proposal-id: uint, voter: principal }
  {
    vote-power: uint,
    vote-choice: bool, ;; true = for, false = against
    voted-at: uint
  }
)

;; Fund allocation tracking
(define-map fund-allocations
  { allocation-id: uint }
  {
    purpose: (string-ascii 100),
    amount: uint,
    allocated-to: principal,
    proposal-id: uint,
    allocated-at: uint,
    claimed: bool
  }
)

;; Member contributions tracking
(define-map contributions
  { contribution-id: uint }
  {
    member: principal,
    amount: uint,
    contribution-type: (string-ascii 50),
    contributed-at: uint,
    proposal-related: (optional uint)
  }
)

;; Counter variables
(define-data-var member-counter uint u0)
(define-data-var proposal-counter uint u0)
(define-data-var allocation-counter uint u0)
(define-data-var contribution-counter uint u0)

;; DAO treasury and governance variables
(define-data-var total-treasury uint u0)
(define-data-var total-voting-power uint u0)
(define-data-var dao-active bool true)

;; Public functions

;; Join the DAO as a new member
(define-public (join-dao (stake-amount uint) (farm-location (string-ascii 100)) (farm-size uint))
  (let
    (
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
      (voting-power (/ stake-amount MIN-MEMBER-STAKE)) ;; 1 vote per minimum stake unit
    )
    (asserts! (>= stake-amount MIN-MEMBER-STAKE) ERR-INSUFFICIENT-STAKE)
    (asserts! (is-none (map-get? members {member: tx-sender})) ERR-ALREADY-MEMBER)
    (asserts! (var-get dao-active) ERR-NOT-AUTHORIZED)
    
    ;; Transfer stake to contract (simplified - in practice would use STX transfer)
    ;; (unwrap! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)) ERR-INSUFFICIENT-FUNDS)
    
    ;; Register member
    (map-set members
      {member: tx-sender}
      {
        stake-amount: stake-amount,
        voting-power: voting-power,
        joined-at: current-time,
        status: MEMBER-ACTIVE,
        proposals-created: u0,
        votes-cast: u0,
        total-contributions: stake-amount,
        farm-location: farm-location,
        farm-size: farm-size
      }
    )
    
    ;; Update DAO totals
    (var-set member-counter (+ (var-get member-counter) u1))
    (var-set total-treasury (+ (var-get total-treasury) stake-amount))
    (var-set total-voting-power (+ (var-get total-voting-power) voting-power))
    
    (ok true)
  )
)

;; Create a new governance proposal
(define-public (create-proposal (proposal-type uint) (title (string-ascii 100)) 
                               (description (string-ascii 500)) (funding-amount uint) 
                               (target-address (optional principal)))
  (let
    (
      (new-proposal-id (+ (var-get proposal-counter) u1))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
      (member-info (unwrap! (map-get? members {member: tx-sender}) ERR-NOT-MEMBER))
    )
    (asserts! (is-eq (get status member-info) MEMBER-ACTIVE) ERR-NOT-AUTHORIZED)
    (asserts! (<= proposal-type PROPOSAL-MAINTENANCE-FUND) ERR-INVALID-PROPOSAL-TYPE)
    (asserts! (var-get dao-active) ERR-NOT-AUTHORIZED)
    
    ;; Create proposal
    (map-set proposals
      {proposal-id: new-proposal-id}
      {
        proposer: tx-sender,
        proposal-type: proposal-type,
        title: title,
        description: description,
        funding-amount: funding-amount,
        target-address: target-address,
        created-at: current-time,
        voting-ends-at: (+ current-time PROPOSAL-DURATION),
        votes-for: u0,
        votes-against: u0,
        total-voters: u0,
        executed: false,
        approved: false
      }
    )
    
    ;; Update member proposal count
    (map-set members
      {member: tx-sender}
      (merge member-info {proposals-created: (+ (get proposals-created member-info) u1)})
    )
    
    ;; Increment counter
    (var-set proposal-counter new-proposal-id)
    
    (ok new-proposal-id)
  )
)

;; Vote on a proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
  (let
    (
      (proposal-info (unwrap! (map-get? proposals {proposal-id: proposal-id}) ERR-PROPOSAL-NOT-FOUND))
      (member-info (unwrap! (map-get? members {member: tx-sender}) ERR-NOT-MEMBER))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
      (vote-power (get voting-power member-info))
    )
    (asserts! (is-eq (get status member-info) MEMBER-ACTIVE) ERR-NOT-AUTHORIZED)
    (asserts! (< current-time (get voting-ends-at proposal-info)) ERR-PROPOSAL-EXPIRED)
    (asserts! (not (get executed proposal-info)) ERR-PROPOSAL-NOT-ACTIVE)
    (asserts! (is-none (map-get? votes {proposal-id: proposal-id, voter: tx-sender})) ERR-ALREADY-VOTED)
    
    ;; Record vote
    (map-set votes
      {proposal-id: proposal-id, voter: tx-sender}
      {
        vote-power: vote-power,
        vote-choice: vote-for,
        voted-at: current-time
      }
    )
    
    ;; Update proposal vote tallies
    (map-set proposals
      {proposal-id: proposal-id}
      (merge proposal-info {
        votes-for: (if vote-for 
                      (+ (get votes-for proposal-info) vote-power) 
                      (get votes-for proposal-info)),
        votes-against: (if vote-for 
                          (get votes-against proposal-info) 
                          (+ (get votes-against proposal-info) vote-power)),
        total-voters: (+ (get total-voters proposal-info) u1)
      })
    )
    
    ;; Update member vote count
    (map-set members
      {member: tx-sender}
      (merge member-info {votes-cast: (+ (get votes-cast member-info) u1)})
    )
    
    (ok true)
  )
)

;; Execute a proposal after voting period ends
(define-public (execute-proposal (proposal-id uint))
  (let
    (
      (proposal-info (unwrap! (map-get? proposals {proposal-id: proposal-id}) ERR-PROPOSAL-NOT-FOUND))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
      (total-votes (+ (get votes-for proposal-info) (get votes-against proposal-info)))
      (approval-percentage (if (> total-votes u0) 
                             (* (/ (get votes-for proposal-info) total-votes) u100) 
                             u0))
      (quorum-percentage (if (> (var-get total-voting-power) u0) 
                           (* (/ total-votes (var-get total-voting-power)) u100) 
                           u0))
    )
    (asserts! (>= current-time (get voting-ends-at proposal-info)) ERR-PROPOSAL-NOT-ACTIVE)
    (asserts! (not (get executed proposal-info)) ERR-PROPOSAL-NOT-ACTIVE)
    (asserts! (>= quorum-percentage QUORUM-THRESHOLD) ERR-QUORUM-NOT-MET)
    
    ;; Check if proposal is approved
    (let ((proposal-approved (>= approval-percentage APPROVAL-THRESHOLD)))
      ;; Mark proposal as executed
      (map-set proposals
        {proposal-id: proposal-id}
        (merge proposal-info {
          executed: true,
          approved: proposal-approved
        })
      )
      
      ;; Execute proposal logic based on type if approved
      (if proposal-approved
        (match (execute-proposal-action proposal-id proposal-info)
          success (ok true)
          error (ok false)
        )
        (ok false) ;; Proposal rejected
      )
    )
  )
)

;; Execute specific proposal actions (helper function)
(define-private (execute-proposal-action (proposal-id uint) (proposal-info {proposer: principal, proposal-type: uint, title: (string-ascii 100), description: (string-ascii 500), funding-amount: uint, target-address: (optional principal), created-at: uint, voting-ends-at: uint, votes-for: uint, votes-against: uint, total-voters: uint, executed: bool, approved: bool}))
  (let
    (
      (proposal-type (get proposal-type proposal-info))
      (funding-amount (get funding-amount proposal-info))
    )
    (if (is-eq proposal-type PROPOSAL-FUND-ALLOCATION)
      (allocate-funds proposal-id funding-amount (get target-address proposal-info))
      (if (is-eq proposal-type PROPOSAL-DRONE-PURCHASE)
        (allocate-drone-purchase-funds proposal-id funding-amount)
        (if (is-eq proposal-type PROPOSAL-MAINTENANCE-FUND)
          (allocate-maintenance-funds proposal-id funding-amount)
          (ok u0) ;; Other proposal types don't require fund allocation, return uint
        )
      )
    )
  )
)

;; Allocate funds for approved proposals
(define-private (allocate-funds (proposal-id uint) (amount uint) (target (optional principal)))
  (let
    (
      (new-allocation-id (+ (var-get allocation-counter) u1))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
      (recipient (default-to DAO-FOUNDER target))
    )
    (asserts! (>= (var-get total-treasury) amount) ERR-INSUFFICIENT-FUNDS)
    
    ;; Create allocation record
    (map-set fund-allocations
      {allocation-id: new-allocation-id}
      {
        purpose: "General Fund Allocation",
        amount: amount,
        allocated-to: recipient,
        proposal-id: proposal-id,
        allocated-at: current-time,
        claimed: false
      }
    )
    
    ;; Update treasury
    (var-set total-treasury (- (var-get total-treasury) amount))
    (var-set allocation-counter new-allocation-id)
    
    (ok new-allocation-id)
  )
)

;; Allocate funds for drone purchase
(define-private (allocate-drone-purchase-funds (proposal-id uint) (amount uint))
  (let
    (
      (new-allocation-id (+ (var-get allocation-counter) u1))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
    )
    (asserts! (>= (var-get total-treasury) amount) ERR-INSUFFICIENT-FUNDS)
    
    (map-set fund-allocations
      {allocation-id: new-allocation-id}
      {
        purpose: "Drone Purchase",
        amount: amount,
        allocated-to: DAO-FOUNDER,
        proposal-id: proposal-id,
        allocated-at: current-time,
        claimed: false
      }
    )
    
    (var-set total-treasury (- (var-get total-treasury) amount))
    (var-set allocation-counter new-allocation-id)
    
    (ok new-allocation-id)
  )
)

;; Allocate funds for maintenance
(define-private (allocate-maintenance-funds (proposal-id uint) (amount uint))
  (let
    (
      (new-allocation-id (+ (var-get allocation-counter) u1))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
    )
    (asserts! (>= (var-get total-treasury) amount) ERR-INSUFFICIENT-FUNDS)
    
    (map-set fund-allocations
      {allocation-id: new-allocation-id}
      {
        purpose: "Maintenance Fund",
        amount: amount,
        allocated-to: DAO-FOUNDER,
        proposal-id: proposal-id,
        allocated-at: current-time,
        claimed: false
      }
    )
    
    (var-set total-treasury (- (var-get total-treasury) amount))
    (var-set allocation-counter new-allocation-id)
    
    (ok new-allocation-id)
  )
)

;; Contribute additional funds to the DAO
(define-public (contribute-funds (amount uint) (contribution-type (string-ascii 50)))
  (let
    (
      (member-info (unwrap! (map-get? members {member: tx-sender}) ERR-NOT-MEMBER))
      (new-contribution-id (+ (var-get contribution-counter) u1))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
    )
    (asserts! (is-eq (get status member-info) MEMBER-ACTIVE) ERR-NOT-AUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-STAKE-AMOUNT)
    
    ;; Record contribution
    (map-set contributions
      {contribution-id: new-contribution-id}
      {
        member: tx-sender,
        amount: amount,
        contribution-type: contribution-type,
        contributed-at: current-time,
        proposal-related: none
      }
    )
    
    ;; Update member total contributions
    (map-set members
      {member: tx-sender}
      (merge member-info {
        total-contributions: (+ (get total-contributions member-info) amount)
      })
    )
    
    ;; Update DAO treasury
    (var-set total-treasury (+ (var-get total-treasury) amount))
    (var-set contribution-counter new-contribution-id)
    
    (ok new-contribution-id)
  )
)

;; Update member status (admin function)
(define-public (update-member-status (member principal) (new-status uint))
  (let
    (
      (member-info (unwrap! (map-get? members {member: member}) ERR-NOT-MEMBER))
    )
    (asserts! (is-eq tx-sender DAO-FOUNDER) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-status MEMBER-SUSPENDED) ERR-NOT-AUTHORIZED)
    
    (map-set members
      {member: member}
      (merge member-info {status: new-status})
    )
    
    (ok true)
  )
)

;; Read-only functions

;; Get member information
(define-read-only (get-member-info (member principal))
  (map-get? members {member: member})
)

;; Get proposal information
(define-read-only (get-proposal-info (proposal-id uint))
  (map-get? proposals {proposal-id: proposal-id})
)

;; Get vote information
(define-read-only (get-vote-info (proposal-id uint) (voter principal))
  (map-get? votes {proposal-id: proposal-id, voter: voter})
)

;; Get fund allocation information
(define-read-only (get-allocation-info (allocation-id uint))
  (map-get? fund-allocations {allocation-id: allocation-id})
)

;; Get contribution information
(define-read-only (get-contribution-info (contribution-id uint))
  (map-get? contributions {contribution-id: contribution-id})
)

;; Get DAO statistics
(define-read-only (get-dao-stats)
  {
    total-members: (var-get member-counter),
    total-proposals: (var-get proposal-counter),
    total-treasury: (var-get total-treasury),
    total-voting-power: (var-get total-voting-power),
    dao-active: (var-get dao-active)
  }
)

;; Get current counters
(define-read-only (get-member-count)
  (var-get member-counter)
)

(define-read-only (get-proposal-count)
  (var-get proposal-counter)
)

(define-read-only (get-treasury-balance)
  (var-get total-treasury)
)

;; Check if member can vote
(define-read-only (can-member-vote (member principal) (proposal-id uint))
  (match (map-get? members {member: member})
    member-info
      (and 
        (is-eq (get status member-info) MEMBER-ACTIVE)
        (is-none (map-get? votes {proposal-id: proposal-id, voter: member}))
      )
    false
  )
)

;; title: dao-governance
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

