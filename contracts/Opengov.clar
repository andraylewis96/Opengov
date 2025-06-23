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

(define-constant min-stake u1000000)
(define-constant voting-period u1008)
(define-constant milestone-statuses (list "pending" "in-progress" "completed" "delayed" "cancelled"))

;; data vars
(define-data-var next-project-id uint u1)
(define-data-var next-milestone-id uint u1)
(define-data-var next-vote-id uint u1)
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