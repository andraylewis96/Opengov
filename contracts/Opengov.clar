;; title: Opengov
;; version: 1.0.0
;; summary: Transparency Tracker DAO for government project milestones
;; description: A decentralized system to track and vote on government project progress

;; traits

;; token definitions

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-milestone (err u104))
(define-constant err-voting-closed (err u105))
(define-constant err-already-voted (err u106))
(define-constant err-insufficient-stake (err u107))
(define-constant err-insufficient-funds (err u108))
(define-constant err-payment-not-due (err u109))
(define-constant err-payment-already-made (err u110))
(define-constant err-invalid-payment-type (err u111))
(define-constant err-budget-exceeded (err u112))
(define-constant err-contractor-not-found (err u113))
(define-constant err-contractor-blacklisted (err u114))
(define-constant err-bid-not-found (err u115))
(define-constant err-contractor-exists (err u116))
(define-constant err-invalid-rating (err u117))
(define-constant err-bid-expired (err u118))
(define-constant err-not-qualified (err u119))

(define-constant min-stake u1000000)
(define-constant voting-period u1008)
(define-constant milestone-statuses (list "pending" "in-progress" "completed" "delayed" "cancelled"))
(define-constant payment-types (list "milestone" "recurring" "upfront" "final"))
(define-constant payment-intervals (list "weekly" "monthly" "quarterly" "annual"))
(define-constant contractor-statuses (list "pending" "verified" "active" "suspended" "blacklisted"))
(define-constant qualification-types (list "construction" "consulting" "technology" "legal" "engineering" "design"))

;; data vars
(define-data-var next-project-id uint u1)
(define-data-var next-milestone-id uint u1)
(define-data-var next-vote-id uint u1)
(define-data-var next-payment-id uint u1)
(define-data-var next-budget-id uint u1)
(define-data-var next-contractor-id uint u1)
(define-data-var next-bid-id uint u1)
(define-data-var dao-treasury uint u0)

;; data maps
(define-map projects
  { project-id: uint }
  {
    name: (string-ascii 100),
    description: (string-ascii 500),
    budget: uint,
    start-block: uint,
    end-block: uint,
    status: (string-ascii 20),
    creator: principal,
    total-milestones: uint
  }
)

(define-map milestones
  { milestone-id: uint }
  {
    project-id: uint,
    name: (string-ascii 100),
    description: (string-ascii 300),
    target-block: uint,
    status: (string-ascii 20),
    completion-block: (optional uint),
    budget-allocated: uint,
    evidence-hash: (optional (buff 32))
  }
)

(define-map votes
  { vote-id: uint }
  {
    milestone-id: uint,
    vote-type: (string-ascii 20),
    start-block: uint,
    end-block: uint,
    yes-votes: uint,
    no-votes: uint,
    total-voters: uint,
    status: (string-ascii 20)
  }
)

(define-map user-votes
  { vote-id: uint, voter: principal }
  {
    vote-choice: bool,
    stake-amount: uint,
    vote-block: uint
  }
)

(define-map user-stakes
  { user: principal }
  {
    total-staked: uint,
    locked-until: uint,
    reputation: uint
  }
)

(define-map project-watchers
  { project-id: uint, watcher: principal }
  { watching: bool }
)

(define-map budget-allocations
  { budget-id: uint }
  {
    project-id: uint,
    recipient: principal,
    total-amount: uint,
    allocated-amount: uint,
    remaining-amount: uint,
    payment-type: (string-ascii 9),
    payment-interval: (string-ascii 9),
    next-payment-block: uint,
    status: (string-ascii 20),
    created-block: uint
  }
)

(define-map payment-schedules
  { payment-id: uint }
  {
    budget-id: uint,
    amount: uint,
    due-block: uint,
    paid-block: (optional uint),
    status: (string-ascii 20),
    payment-type: (string-ascii 9)
  }
)

(define-map budget-expenditures
  { project-id: uint }
  {
    total-budget: uint,
    allocated-budget: uint,
    spent-budget: uint,
    remaining-budget: uint,
    last-updated: uint
  }
)

(define-map contractors
  { contractor-id: uint }
  {
    name: (string-ascii 100),
    business-address: (string-ascii 200),
    contact-info: (string-ascii 150),
    license-number: (string-ascii 50),
    qualification-type: (string-ascii 12),
    registration-block: uint,
    status: (string-ascii 11),
    total-rating: uint,
    rating-count: uint,
    completed-projects: uint,
    owner: principal
  }
)

(define-map contractor-bids
  { bid-id: uint }
  {
    project-id: uint,
    contractor-id: uint,
    bid-amount: uint,
    proposal-description: (string-ascii 500),
    estimated-completion: uint,
    submission-block: uint,
    expiry-block: uint,
    status: (string-ascii 10),
    selected: bool
  }
)

(define-map contractor-ratings
  { project-id: uint, contractor-id: uint }
  {
    rating: uint,
    feedback: (string-ascii 300),
    completion-time: uint,
    quality-score: uint,
    rated-by: principal,
    rating-block: uint
  }
)

(define-map contractor-qualifications
  { contractor-id: uint, qualification: (string-ascii 12) }
  {
    verified: bool,
    verification-date: uint,
    expiry-date: uint,
    verification-authority: principal
  }
)

;; public functions

(define-public (create-project (name (string-ascii 100)) (description (string-ascii 500)) (budget uint) (duration uint))
  (let
    (
      (project-id (var-get next-project-id))
      (start-block stacks-block-height)
      (end-block (+ stacks-block-height duration))
    )
    (map-set projects
      { project-id: project-id }
      {
        name: name,
        description: description,
        budget: budget,
        start-block: start-block,
        end-block: end-block,
        status: "active",
        creator: tx-sender,
        total-milestones: u0
      }
    )
    (map-set budget-expenditures
      { project-id: project-id }
      {
        total-budget: budget,
        allocated-budget: u0,
        spent-budget: u0,
        remaining-budget: budget,
        last-updated: stacks-block-height
      }
    )
    (var-set next-project-id (+ project-id u1))
    (ok project-id)
  )
)

(define-public (add-milestone (project-id uint) (name (string-ascii 100)) (description (string-ascii 300)) (target-block uint) (budget-allocated uint))
  (let
    (
      (milestone-id (var-get next-milestone-id))
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
    )
    (asserts! (is-eq (get creator project) tx-sender) err-unauthorized)
    (map-set milestones
      { milestone-id: milestone-id }
      {
        project-id: project-id,
        name: name,
        description: description,
        target-block: target-block,
        status: "pending",
        completion-block: none,
        budget-allocated: budget-allocated,
        evidence-hash: none
      }
    )
    (map-set projects
      { project-id: project-id }
      (merge project { total-milestones: (+ (get total-milestones project) u1) })
    )
    (var-set next-milestone-id (+ milestone-id u1))
    (ok milestone-id)
  )
)

(define-public (stake-tokens (amount uint))
  (let
    (
      (current-stake (default-to { total-staked: u0, locked-until: u0, reputation: u0 } 
                                 (map-get? user-stakes { user: tx-sender })))
    )
    (asserts! (>= amount min-stake) err-insufficient-stake)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set user-stakes
      { user: tx-sender }
      {
        total-staked: (+ (get total-staked current-stake) amount),
        locked-until: (+ stacks-block-height voting-period),
        reputation: (get reputation current-stake)
      }
    )
    (var-set dao-treasury (+ (var-get dao-treasury) amount))
    (ok true)
  )
)

(define-public (create-milestone-vote (milestone-id uint) (vote-type (string-ascii 20)))
  (let
    (
      (vote-id (var-get next-vote-id))
      (milestone (unwrap! (map-get? milestones { milestone-id: milestone-id }) err-not-found))
      (user-stake (unwrap! (map-get? user-stakes { user: tx-sender }) err-insufficient-stake))
    )
    (asserts! (>= (get total-staked user-stake) min-stake) err-insufficient-stake)
    (map-set votes
      { vote-id: vote-id }
      {
        milestone-id: milestone-id,
        vote-type: vote-type,
        start-block: stacks-block-height,
        end-block: (+ stacks-block-height voting-period),
        yes-votes: u0,
        no-votes: u0,
        total-voters: u0,
        status: "active"
      }
    )
    (var-set next-vote-id (+ vote-id u1))
    (ok vote-id)
  )
)

(define-public (cast-vote (vote-id uint) (vote-choice bool))
  (let
    (
      (vote (unwrap! (map-get? votes { vote-id: vote-id }) err-not-found))
      (user-stake (unwrap! (map-get? user-stakes { user: tx-sender }) err-insufficient-stake))
      (stake-amount (get total-staked user-stake))
    )
    (asserts! (>= stake-amount min-stake) err-insufficient-stake)
    (asserts! (<= stacks-block-height (get end-block vote)) err-voting-closed)
    (asserts! (is-none (map-get? user-votes { vote-id: vote-id, voter: tx-sender })) err-already-voted)
    
    (map-set user-votes
      { vote-id: vote-id, voter: tx-sender }
      {
        vote-choice: vote-choice,
        stake-amount: stake-amount,
        vote-block: stacks-block-height
      }
    )
    
    (map-set votes
      { vote-id: vote-id }
      (merge vote {
        yes-votes: (if vote-choice (+ (get yes-votes vote) stake-amount) (get yes-votes vote)),
        no-votes: (if vote-choice (get no-votes vote) (+ (get no-votes vote) stake-amount)),
        total-voters: (+ (get total-voters vote) u1)
      })
    )
    (ok true)
  )
)

(define-public (update-milestone-status (milestone-id uint) (new-status (string-ascii 20)) (evidence-hash (optional (buff 32))))
  (let
    (
      (milestone (unwrap! (map-get? milestones { milestone-id: milestone-id }) err-not-found))
      (project (unwrap! (map-get? projects { project-id: (get project-id milestone) }) err-not-found))
    )
    (asserts! (is-eq (get creator project) tx-sender) err-unauthorized)
    (map-set milestones
      { milestone-id: milestone-id }
      (merge milestone {
        status: new-status,
        completion-block: (if (is-eq new-status "completed") (some stacks-block-height) none),
        evidence-hash: evidence-hash
      })
    )
    (ok true)
  )
)

(define-public (watch-project (project-id uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
    )
    (map-set project-watchers
      { project-id: project-id, watcher: tx-sender }
      { watching: true }
    )
    (ok true)
  )
)

(define-public (unstake-tokens (amount uint))
  (let
    (
      (user-stake (unwrap! (map-get? user-stakes { user: tx-sender }) err-not-found))
    )
    (asserts! (> stacks-block-height (get locked-until user-stake)) err-unauthorized)
    (asserts! (>= (get total-staked user-stake) amount) err-insufficient-stake)
    
    (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
    (map-set user-stakes
      { user: tx-sender }
      (merge user-stake { total-staked: (- (get total-staked user-stake) amount) })
    )
    (var-set dao-treasury (- (var-get dao-treasury) amount))
    (ok true)
  )
)

(define-public (allocate-budget (project-id uint) (recipient principal) (amount uint) (payment-type (string-ascii 9)) (payment-interval (string-ascii 9)))
  (let
    (
      (budget-id (var-get next-budget-id))
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (expenditures (unwrap! (map-get? budget-expenditures { project-id: project-id }) err-not-found))
      (new-allocated (+ (get allocated-budget expenditures) amount))
    )
    (asserts! (is-eq (get creator project) tx-sender) err-unauthorized)
    (asserts! (<= new-allocated (get total-budget expenditures)) err-budget-exceeded)
    (asserts! (is-some (index-of payment-types payment-type)) err-invalid-payment-type)
    
    (map-set budget-allocations
      { budget-id: budget-id }
      {
        project-id: project-id,
        recipient: recipient,
        total-amount: amount,
        allocated-amount: amount,
        remaining-amount: amount,
        payment-type: payment-type,
        payment-interval: payment-interval,
        next-payment-block: (calculate-next-payment-block payment-interval),
        status: "active",
        created-block: stacks-block-height
      }
    )
    
    (map-set budget-expenditures
      { project-id: project-id }
      (merge expenditures {
        allocated-budget: new-allocated,
        remaining-budget: (- (get total-budget expenditures) new-allocated),
        last-updated: stacks-block-height
      })
    )
    
    (var-set next-budget-id (+ budget-id u1))
    (ok budget-id)
  )
)

(define-public (create-payment-schedule (budget-id uint) (amount uint) (due-block uint))
  (let
    (
      (payment-id (var-get next-payment-id))
      (budget-allocation (unwrap! (map-get? budget-allocations { budget-id: budget-id }) err-not-found))
    )
    (asserts! (is-eq (get recipient budget-allocation) tx-sender) err-unauthorized)
    (asserts! (<= amount (get remaining-amount budget-allocation)) err-insufficient-funds)
    
    (map-set payment-schedules
      { payment-id: payment-id }
      {
        budget-id: budget-id,
        amount: amount,
        due-block: due-block,
        paid-block: none,
        status: "pending",
        payment-type: (get payment-type budget-allocation)
      }
    )
    
    (var-set next-payment-id (+ payment-id u1))
    (ok payment-id)
  )
)

(define-public (process-payment (payment-id uint))
  (let
    (
      (payment (unwrap! (map-get? payment-schedules { payment-id: payment-id }) err-not-found))
      (budget-allocation (unwrap! (map-get? budget-allocations { budget-id: (get budget-id payment) }) err-not-found))
      (expenditures (unwrap! (map-get? budget-expenditures { project-id: (get project-id budget-allocation) }) err-not-found))
      (payment-amount (get amount payment))
    )
    (asserts! (>= stacks-block-height (get due-block payment)) err-payment-not-due)
    (asserts! (is-eq (get status payment) "pending") err-payment-already-made)
    (asserts! (>= (var-get dao-treasury) payment-amount) err-insufficient-funds)
    
    (try! (as-contract (stx-transfer? payment-amount tx-sender (get recipient budget-allocation))))
    
    (map-set payment-schedules
      { payment-id: payment-id }
      (merge payment {
        paid-block: (some stacks-block-height),
        status: "completed"
      })
    )
    
    (map-set budget-allocations
      { budget-id: (get budget-id payment) }
      (merge budget-allocation {
        remaining-amount: (- (get remaining-amount budget-allocation) payment-amount)
      })
    )
    
    (map-set budget-expenditures
      { project-id: (get project-id budget-allocation) }
      (merge expenditures {
        spent-budget: (+ (get spent-budget expenditures) payment-amount),
        remaining-budget: (- (get remaining-budget expenditures) payment-amount),
        last-updated: stacks-block-height
      })
    )
    
    (var-set dao-treasury (- (var-get dao-treasury) payment-amount))
    (ok true)
  )
)

(define-public (withdraw-unallocated-budget (project-id uint) (amount uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (expenditures (unwrap! (map-get? budget-expenditures { project-id: project-id }) err-not-found))
    )
    (asserts! (is-eq (get creator project) tx-sender) err-unauthorized)
    (asserts! (<= amount (get remaining-budget expenditures)) err-insufficient-funds)
    
    (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
    
    (map-set budget-expenditures
      { project-id: project-id }
      (merge expenditures {
        total-budget: (- (get total-budget expenditures) amount),
        remaining-budget: (- (get remaining-budget expenditures) amount),
        last-updated: stacks-block-height
      })
    )
    
    (var-set dao-treasury (- (var-get dao-treasury) amount))
    (ok true)
  )
)

(define-public (register-contractor (name (string-ascii 100)) (business-address (string-ascii 200)) (contact-info (string-ascii 150)) (license-number (string-ascii 50)) (qualification-type (string-ascii 12)))
  (let
    (
      (contractor-id (var-get next-contractor-id))
    )
    (asserts! (is-some (index-of qualification-types qualification-type)) err-not-qualified)
    (asserts! (is-none (map-get? contractors { contractor-id: contractor-id })) err-contractor-exists)
    
    (map-set contractors
      { contractor-id: contractor-id }
      {
        name: name,
        business-address: business-address,
        contact-info: contact-info,
        license-number: license-number,
        qualification-type: qualification-type,
        registration-block: stacks-block-height,
        status: "pending",
        total-rating: u0,
        rating-count: u0,
        completed-projects: u0,
        owner: tx-sender
      }
    )
    
    (var-set next-contractor-id (+ contractor-id u1))
    (ok contractor-id)
  )
)

(define-public (submit-bid (project-id uint) (contractor-id uint) (bid-amount uint) (proposal-description (string-ascii 500)) (estimated-completion uint))
  (let
    (
      (bid-id (var-get next-bid-id))
      (contractor (unwrap! (map-get? contractors { contractor-id: contractor-id }) err-contractor-not-found))
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (expiry-block (+ stacks-block-height u1440))
    )
    (asserts! (is-eq (get owner contractor) tx-sender) err-unauthorized)
    (asserts! (not (is-eq (get status contractor) "blacklisted")) err-contractor-blacklisted)
    (asserts! (not (is-eq (get status contractor) "suspended")) err-contractor-blacklisted)
    
    (map-set contractor-bids
      { bid-id: bid-id }
      {
        project-id: project-id,
        contractor-id: contractor-id,
        bid-amount: bid-amount,
        proposal-description: proposal-description,
        estimated-completion: estimated-completion,
        submission-block: stacks-block-height,
        expiry-block: expiry-block,
        status: "submitted",
        selected: false
      }
    )
    
    (var-set next-bid-id (+ bid-id u1))
    (ok bid-id)
  )
)

(define-public (select-contractor-bid (bid-id uint))
  (let
    (
      (bid (unwrap! (map-get? contractor-bids { bid-id: bid-id }) err-bid-not-found))
      (project (unwrap! (map-get? projects { project-id: (get project-id bid) }) err-not-found))
    )
    (asserts! (is-eq (get creator project) tx-sender) err-unauthorized)
    (asserts! (< stacks-block-height (get expiry-block bid)) err-bid-expired)
    (asserts! (is-eq (get status bid) "submitted") err-bid-not-found)
    
    (map-set contractor-bids
      { bid-id: bid-id }
      (merge bid {
        status: "accepted",
        selected: true
      })
    )
    (ok true)
  )
)

(define-public (rate-contractor (project-id uint) (contractor-id uint) (rating uint) (feedback (string-ascii 300)) (completion-time uint) (quality-score uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (contractor (unwrap! (map-get? contractors { contractor-id: contractor-id }) err-contractor-not-found))
      (new-total-rating (+ (get total-rating contractor) rating))
      (new-rating-count (+ (get rating-count contractor) u1))
    )
    (asserts! (is-eq (get creator project) tx-sender) err-unauthorized)
    (asserts! (and (>= rating u1) (<= rating u5)) err-invalid-rating)
    (asserts! (and (>= quality-score u1) (<= quality-score u5)) err-invalid-rating)
    (asserts! (is-none (map-get? contractor-ratings { project-id: project-id, contractor-id: contractor-id })) err-already-exists)
    
    (map-set contractor-ratings
      { project-id: project-id, contractor-id: contractor-id }
      {
        rating: rating,
        feedback: feedback,
        completion-time: completion-time,
        quality-score: quality-score,
        rated-by: tx-sender,
        rating-block: stacks-block-height
      }
    )
    
    (map-set contractors
      { contractor-id: contractor-id }
      (merge contractor {
        total-rating: new-total-rating,
        rating-count: new-rating-count,
        completed-projects: (+ (get completed-projects contractor) u1)
      })
    )
    (ok true)
  )
)

(define-public (update-contractor-status (contractor-id uint) (new-status (string-ascii 11)))
  (let
    (
      (contractor (unwrap! (map-get? contractors { contractor-id: contractor-id }) err-contractor-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-some (index-of contractor-statuses new-status)) err-invalid-rating)
    
    (map-set contractors
      { contractor-id: contractor-id }
      (merge contractor { status: new-status })
    )
    (ok true)
  )
)

(define-public (verify-contractor-qualification (contractor-id uint) (qualification (string-ascii 12)) (expiry-date uint))
  (let
    (
      (contractor (unwrap! (map-get? contractors { contractor-id: contractor-id }) err-contractor-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-some (index-of qualification-types qualification)) err-not-qualified)
    
    (map-set contractor-qualifications
      { contractor-id: contractor-id, qualification: qualification }
      {
        verified: true,
        verification-date: stacks-block-height,
        expiry-date: expiry-date,
        verification-authority: tx-sender
      }
    )
    (ok true)
  )
)

;; read only functions

(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-milestone (milestone-id uint))
  (map-get? milestones { milestone-id: milestone-id })
)

(define-read-only (get-vote (vote-id uint))
  (map-get? votes { vote-id: vote-id })
)

(define-read-only (get-user-stake (user principal))
  (map-get? user-stakes { user: user })
)

(define-read-only (get-user-vote (vote-id uint) (voter principal))
  (map-get? user-votes { vote-id: vote-id, voter: voter })
)

(define-read-only (is-watching-project (project-id uint) (watcher principal))
  (default-to false (get watching (map-get? project-watchers { project-id: project-id, watcher: watcher })))
)

(define-read-only (get-dao-treasury)
  (var-get dao-treasury)
)

(define-read-only (get-next-project-id)
  (var-get next-project-id)
)

(define-read-only (get-next-milestone-id)
  (var-get next-milestone-id)
)

(define-read-only (get-next-vote-id)
  (var-get next-vote-id)
)

(define-read-only (get-budget-allocation (budget-id uint))
  (map-get? budget-allocations { budget-id: budget-id })
)

(define-read-only (get-payment-schedule (payment-id uint))
  (map-get? payment-schedules { payment-id: payment-id })
)

(define-read-only (get-budget-expenditures (project-id uint))
  (map-get? budget-expenditures { project-id: project-id })
)

(define-read-only (get-next-payment-id)
  (var-get next-payment-id)
)

(define-read-only (get-next-budget-id)
  (var-get next-budget-id)
)

(define-read-only (get-contractor (contractor-id uint))
  (map-get? contractors { contractor-id: contractor-id })
)

(define-read-only (get-contractor-bid (bid-id uint))
  (map-get? contractor-bids { bid-id: bid-id })
)

(define-read-only (get-contractor-rating (project-id uint) (contractor-id uint))
  (map-get? contractor-ratings { project-id: project-id, contractor-id: contractor-id })
)

(define-read-only (get-contractor-qualification (contractor-id uint) (qualification (string-ascii 12)))
  (map-get? contractor-qualifications { contractor-id: contractor-id, qualification: qualification })
)

(define-read-only (get-next-contractor-id)
  (var-get next-contractor-id)
)

(define-read-only (get-next-bid-id)
  (var-get next-bid-id)
)

(define-read-only (calculate-contractor-average-rating (contractor-id uint))
  (let
    (
      (contractor (unwrap! (map-get? contractors { contractor-id: contractor-id }) err-contractor-not-found))
      (total-rating (get total-rating contractor))
      (rating-count (get rating-count contractor))
    )
    (if (> rating-count u0)
      (ok (/ total-rating rating-count))
      (ok u0))
  )
)

(define-read-only (calculate-vote-result (vote-id uint))
  (let
    (
      (vote (unwrap! (map-get? votes { vote-id: vote-id }) err-not-found))
      (yes-votes (get yes-votes vote))
      (no-votes (get no-votes vote))
      (total-votes (+ yes-votes no-votes))
    )
    (ok {
      vote-id: vote-id,
      yes-votes: yes-votes,
      no-votes: no-votes,
      total-votes: total-votes,
      result: (if (> yes-votes no-votes) "approved" "rejected"),
      participation: (get total-voters vote)
    })
  )
)

;; private functions

(define-private (is-valid-status (status (string-ascii 11)))
  (is-some (index-of milestone-statuses status))
)

(define-private (calculate-next-payment-block (interval (string-ascii 9)))
  (+ stacks-block-height
    (if (is-eq interval "weekly") u1008
    (if (is-eq interval "monthly") u4320
    (if (is-eq interval "quarterly") u12960
    (if (is-eq interval "annual") u52560
    u1008)))))
)

(define-private (is-valid-payment-type (payment-type (string-ascii 9)))
  (is-some (index-of payment-types payment-type))
)

(define-private (is-valid-payment-interval (interval (string-ascii 9)))
  (is-some (index-of payment-intervals interval))
)

(define-private (is-valid-contractor-status (status (string-ascii 11)))
  (is-some (index-of contractor-statuses status))
)

(define-private (is-valid-qualification-type (qualification (string-ascii 12)))
  (is-some (index-of qualification-types qualification))
)

(define-private (is-contractor-qualified (contractor-id uint) (qualification (string-ascii 12)))
  (let
    (
      (contractor-qual (map-get? contractor-qualifications { contractor-id: contractor-id, qualification: qualification }))
    )
    (match contractor-qual
      qual (and (get verified qual) (> (get expiry-date qual) stacks-block-height))
      false
    )
  )
)


