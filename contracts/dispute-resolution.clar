;; title: Dispute Resolution System
;; version: 1.0.0
;; summary: Community-driven dispute resolution for Opengov DAO
;; description: Allows stakeholders to raise and resolve disputes through arbitration

;; constants
(define-constant err-not-found (err u201))
(define-constant err-unauthorized (err u202))
(define-constant err-dispute-closed (err u203))
(define-constant err-already-responded (err u204))
(define-constant err-insufficient-stake (err u205))
(define-constant err-invalid-dispute-type (err u206))
(define-constant err-already-arbitrator (err u207))
(define-constant err-self-arbitration (err u208))

(define-constant min-arbitrator-stake u5000000) ;; 5 STX minimum to arbitrate
(define-constant dispute-duration u2016) ;; ~2 weeks in blocks
(define-constant min-dispute-stake u1000000) ;; 1 STX to file dispute
(define-constant dispute-types (list "milestone" "budget" "contractor" "governance"))

;; data vars
(define-data-var next-dispute-id uint u1)

;; data maps
(define-map disputes
  { dispute-id: uint }
  {
    type: (string-ascii 10),
    target-id: uint, ;; project-id, milestone-id, etc.
    plaintiff: principal,
    defendant: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    evidence-hash: (optional (buff 32)),
    stake-amount: uint,
    status: (string-ascii 15),
    created-block: uint,
    resolution-deadline: uint,
    arbitrator: (optional principal),
    resolution: (optional (string-ascii 300))
  }
)

(define-map dispute-responses
  { dispute-id: uint }
  {
    defendant-response: (string-ascii 500),
    response-evidence: (optional (buff 32)),
    response-block: uint,
    counter-stake: uint
  }
)

(define-map arbitrator-assignments
  { dispute-id: uint, arbitrator: principal }
  {
    assigned-block: uint,
    decision: (optional bool), ;; true = plaintiff wins, false = defendant wins
    reasoning: (optional (string-ascii 300)),
    resolved-block: (optional uint)
  }
)

(define-map arbitrator-reputation
  { arbitrator: principal }
  {
    total-cases: uint,
    successful-resolutions: uint,
    reputation-score: uint,
    last-activity: uint
  }
)

;; public functions

(define-public (file-dispute (dispute-type (string-ascii 10)) (target-id uint) (defendant principal) (title (string-ascii 100)) (description (string-ascii 500)) (evidence-hash (optional (buff 32))) (stake-amount uint))
  (let
    (
      (dispute-id (var-get next-dispute-id))
      (user-stake (contract-call? .Opengov get-user-stake tx-sender))
    )
    ;; Validate dispute type
    (asserts! (is-some (index-of dispute-types dispute-type)) err-invalid-dispute-type)
    ;; Check minimum stake
    (asserts! (>= stake-amount min-dispute-stake) err-insufficient-stake)
    ;; Verify user has sufficient stake in main contract
    (asserts! (is-some user-stake) err-insufficient-stake)
    ;; Cannot dispute against yourself
    (asserts! (not (is-eq tx-sender defendant)) err-self-arbitration)
    
    ;; Transfer dispute stake
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    (map-set disputes
      { dispute-id: dispute-id }
      {
        type: dispute-type,
        target-id: target-id,
        plaintiff: tx-sender,
        defendant: defendant,
        title: title,
        description: description,
        evidence-hash: evidence-hash,
        stake-amount: stake-amount,
        status: "open",
        created-block: stacks-block-height,
        resolution-deadline: (+ stacks-block-height dispute-duration),
        arbitrator: none,
        resolution: none
      }
    )
    
    (var-set next-dispute-id (+ dispute-id u1))
    (ok dispute-id)
  )
)

(define-public (respond-to-dispute (dispute-id uint) (response (string-ascii 500)) (evidence-hash (optional (buff 32))) (counter-stake uint))
  (let
    (
      (dispute (unwrap! (map-get? disputes { dispute-id: dispute-id }) err-not-found))
    )
    ;; Only defendant can respond
    (asserts! (is-eq tx-sender (get defendant dispute)) err-unauthorized)
    ;; Dispute must still be open
    (asserts! (is-eq (get status dispute) "open") err-dispute-closed)
    ;; Cannot respond twice
    (asserts! (is-none (map-get? dispute-responses { dispute-id: dispute-id })) err-already-responded)
    ;; Check deadline
    (asserts! (< stacks-block-height (get resolution-deadline dispute)) err-dispute-closed)
    
    ;; Transfer counter-stake if provided
    (if (> counter-stake u0)
      (try! (stx-transfer? counter-stake tx-sender (as-contract tx-sender)))
      true
    )
    
    (map-set dispute-responses
      { dispute-id: dispute-id }
      {
        defendant-response: response,
        response-evidence: evidence-hash,
        response-block: stacks-block-height,
        counter-stake: counter-stake
      }
    )
    
    ;; Mark dispute as responded
    (map-set disputes
      { dispute-id: dispute-id }
      (merge dispute { status: "responded" })
    )
    
    (ok true)
  )
)

(define-public (volunteer-as-arbitrator (dispute-id uint))
  (let
    (
      (dispute (unwrap! (map-get? disputes { dispute-id: dispute-id }) err-not-found))
      (user-stake (contract-call? .Opengov get-user-stake tx-sender))
      (current-reputation (default-to { total-cases: u0, successful-resolutions: u0, reputation-score: u0, last-activity: u0 }
                                     (map-get? arbitrator-reputation { arbitrator: tx-sender })))
    )
    ;; Check user has sufficient stake
    (asserts! (is-some user-stake) err-insufficient-stake)
    (asserts! (>= (get total-staked (unwrap! user-stake err-insufficient-stake)) min-arbitrator-stake) err-insufficient-stake)
    ;; Dispute must be in responded status
    (asserts! (is-eq (get status dispute) "responded") err-unauthorized)
    ;; No arbitrator assigned yet
    (asserts! (is-none (get arbitrator dispute)) err-already-arbitrator)
    ;; Cannot arbitrate own disputes
    (asserts! (and (not (is-eq tx-sender (get plaintiff dispute))) 
                   (not (is-eq tx-sender (get defendant dispute)))) err-self-arbitration)
    ;; Check deadline
    (asserts! (< stacks-block-height (get resolution-deadline dispute)) err-dispute-closed)
    
    ;; Assign arbitrator
    (map-set disputes
      { dispute-id: dispute-id }
      (merge dispute { 
        arbitrator: (some tx-sender),
        status: "arbitration"
      })
    )
    
    (map-set arbitrator-assignments
      { dispute-id: dispute-id, arbitrator: tx-sender }
      {
        assigned-block: stacks-block-height,
        decision: none,
        reasoning: none,
        resolved-block: none
      }
    )
    
    (ok true)
  )
)

(define-public (resolve-dispute (dispute-id uint) (decision bool) (reasoning (string-ascii 300)))
  (let
    (
      (dispute (unwrap! (map-get? disputes { dispute-id: dispute-id }) err-not-found))
      (assignment (unwrap! (map-get? arbitrator-assignments { dispute-id: dispute-id, arbitrator: tx-sender }) err-unauthorized))
      (current-reputation (default-to { total-cases: u0, successful-resolutions: u0, reputation-score: u0, last-activity: u0 }
                                     (map-get? arbitrator-reputation { arbitrator: tx-sender })))
      (stake-to-return (get stake-amount dispute))
      (response (map-get? dispute-responses { dispute-id: dispute-id }))
      (counter-stake (match response resp (get counter-stake resp) u0))
      (total-stakes (+ stake-to-return counter-stake))
    )
    ;; Only assigned arbitrator can resolve
    (asserts! (is-eq (some tx-sender) (get arbitrator dispute)) err-unauthorized)
    ;; Dispute must be in arbitration
    (asserts! (is-eq (get status dispute) "arbitration") err-dispute-closed)
    ;; Check deadline
    (asserts! (< stacks-block-height (get resolution-deadline dispute)) err-dispute-closed)
    
    ;; Update arbitrator assignment
    (map-set arbitrator-assignments
      { dispute-id: dispute-id, arbitrator: tx-sender }
      (merge assignment {
        decision: (some decision),
        reasoning: (some reasoning),
        resolved-block: (some stacks-block-height)
      })
    )
    
    ;; Update dispute status
    (map-set disputes
      { dispute-id: dispute-id }
      (merge dispute { 
        status: "resolved",
        resolution: (some reasoning)
      })
    )
    
    ;; Handle stake redistribution
    (if decision
      ;; Plaintiff wins - return stake + counter-stake to plaintiff
      (try! (as-contract (stx-transfer? total-stakes tx-sender (get plaintiff dispute))))
      ;; Defendant wins - return both stakes to defendant
      (try! (as-contract (stx-transfer? total-stakes tx-sender (get defendant dispute))))
    )
    
    ;; Update arbitrator reputation
    (map-set arbitrator-reputation
      { arbitrator: tx-sender }
      {
        total-cases: (+ (get total-cases current-reputation) u1),
        successful-resolutions: (+ (get successful-resolutions current-reputation) u1),
        reputation-score: (+ (get reputation-score current-reputation) u10),
        last-activity: stacks-block-height
      }
    )
    
    (ok true)
  )
)

(define-public (escalate-unresolved-dispute (dispute-id uint))
  (let
    (
      (dispute (unwrap! (map-get? disputes { dispute-id: dispute-id }) err-not-found))
    )
    ;; Only plaintiff can escalate
    (asserts! (is-eq tx-sender (get plaintiff dispute)) err-unauthorized)
    ;; Dispute deadline must have passed
    (asserts! (> stacks-block-height (get resolution-deadline dispute)) err-unauthorized)
    ;; Must be in arbitration status
    (asserts! (is-eq (get status dispute) "arbitration") err-dispute-closed)
    
    ;; Mark as escalated and extend deadline
    (map-set disputes
      { dispute-id: dispute-id }
      (merge dispute { 
        status: "escalated",
        resolution-deadline: (+ stacks-block-height dispute-duration),
        arbitrator: none
      })
    )
    
    (ok true)
  )
)

;; read-only functions

(define-read-only (get-dispute (dispute-id uint))
  (map-get? disputes { dispute-id: dispute-id })
)

(define-read-only (get-dispute-response (dispute-id uint))
  (map-get? dispute-responses { dispute-id: dispute-id })
)

(define-read-only (get-arbitrator-assignment (dispute-id uint) (arbitrator principal))
  (map-get? arbitrator-assignments { dispute-id: dispute-id, arbitrator: arbitrator })
)

(define-read-only (get-arbitrator-reputation (arbitrator principal))
  (map-get? arbitrator-reputation { arbitrator: arbitrator })
)

(define-read-only (get-next-dispute-id)
  (var-get next-dispute-id)
)

(define-read-only (calculate-arbitrator-success-rate (arbitrator principal))
  (let
    (
      (reputation (map-get? arbitrator-reputation { arbitrator: arbitrator }))
    )
    (match reputation
      rep (if (> (get total-cases rep) u0)
            (ok (/ (* (get successful-resolutions rep) u100) (get total-cases rep)))
            (ok u0))
      (ok u0)
    )
  )
)

(define-read-only (is-dispute-deadline-passed (dispute-id uint))
  (let
    (
      (dispute (map-get? disputes { dispute-id: dispute-id }))
    )
    (match dispute
      disp (ok (> stacks-block-height (get resolution-deadline disp)))
      err-not-found
    )
  )
)

;; private functions

(define-private (is-valid-dispute-type (dispute-type (string-ascii 10)))
  (is-some (index-of dispute-types dispute-type))
)
