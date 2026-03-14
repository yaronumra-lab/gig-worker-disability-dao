;; Gig Worker Disability Insurance DAO
;; Community-provided insurance for informal workers and gig economy participants

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-member (err u101))
(define-constant err-already-member (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-claim-not-found (err u104))
(define-constant err-already-voted (err u105))
(define-constant err-claim-not-active (err u106))
(define-constant err-member-not-eligible (err u107))
(define-constant err-invalid-amount (err u108))
(define-constant err-contract-paused (err u109))
(define-constant err-claim-already-processed (err u110))
(define-constant err-voting-ended (err u111))
(define-constant err-insufficient-pool (err u112))
(define-constant err-grace-period-expired (err u113))
(define-constant err-proposal-not-found (err u114))
(define-constant err-already-claimed-this-period (err u115))

;; Configuration Constants
(define-constant minimum-stake u1000000) ;; 1 STX in microSTX
(define-constant monthly-premium u100000) ;; 0.1 STX
(define-constant base-coverage-amount u5000000) ;; 5 STX
(define-constant voting-period u1440) ;; blocks (~10 days)
(define-constant grace-period-blocks u144) ;; blocks (~1 day)
(define-constant claim-cooldown-period u4320) ;; blocks (~30 days)
(define-constant minimum-votes-required u3)
(define-constant approval-threshold u66) ;; 66% approval needed

;; Data Variables
(define-data-var total-pool-balance uint u0)
(define-data-var total-members uint u0)
(define-data-var claim-counter uint u0)
(define-data-var proposal-counter uint u0)
(define-data-var contract-paused bool false)
(define-data-var premium-rate uint monthly-premium)
(define-data-var coverage-multiplier uint u100)

;; Data Maps
(define-map members
  principal
  {
    stake-amount: uint,
    total-contributed: uint,
    join-block: uint,
    last-premium-block: uint,
    active: bool,
    claim-count: uint,
    last-claim-block: uint
  }
)

(define-map claims
  uint
  {
    claimant: principal,
    amount-requested: uint,
    description: (string-ascii 256),
    submission-block: uint,
    voting-end-block: uint,
    votes-for: uint,
    votes-against: uint,
    total-voters: uint,
    status: (string-ascii 20),
    processed: bool
  }
)

(define-map claim-votes
  { claim-id: uint, voter: principal }
  { vote: bool, weight: uint }
)

(define-map proposals
  uint
  {
    proposer: principal,
    proposal-type: (string-ascii 50),
    new-value: uint,
    description: (string-ascii 256),
    submission-block: uint,
    voting-end-block: uint,
    votes-for: uint,
    votes-against: uint,
    executed: bool
  }
)

(define-map proposal-votes
  { proposal-id: uint, voter: principal }
  bool
)

(define-map member-contributions
  { member: principal, block-height: uint }
  uint
)

;; Private Functions

(define-private (calculate-member-voting-weight (member principal))
  (let
    (
      (member-data (unwrap! (map-get? members member) u0))
      (months-active (/ (- stacks-block-height (get join-block member-data)) u4320))
      (contribution-factor (/ (get total-contributed member-data) u100000))
    )
    (+ u1 (+ months-active contribution-factor))
  )
)

(define-private (is-member-eligible (member principal))
  (match (map-get? members member)
    member-data
      (and
        (get active member-data)
        (<= (- stacks-block-height (get last-premium-block member-data)) (+ u4320 grace-period-blocks))
      )
    false
  )
)

(define-private (calculate-coverage-amount (member principal))
  (let
    (
      (member-data (unwrap! (map-get? members member) u0))
      (months-member (/ (- stacks-block-height (get join-block member-data)) u4320))
      (multiplier (if (> months-member u12) u150 (if (> months-member u6) u125 u100)))
    )
    (/ (* base-coverage-amount multiplier) u100)
  )
)

(define-private (transfer-from-pool (recipient principal) (amount uint))
  (begin
    (asserts! (>= (var-get total-pool-balance) amount) err-insufficient-pool)
    (try! (as-contract (stx-transfer? amount tx-sender recipient)))
    (var-set total-pool-balance (- (var-get total-pool-balance) amount))
    (ok true)
  )
)

;; Public Functions

(define-public (register-member (stake uint))
  (let
    (
      (sender tx-sender)
    )
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (asserts! (is-none (map-get? members sender)) err-already-member)
    (asserts! (>= stake minimum-stake) err-invalid-amount)
    (try! (stx-transfer? stake sender (as-contract tx-sender)))
    (map-set members sender {
      stake-amount: stake,
      total-contributed: stake,
      join-block: stacks-block-height,
      last-premium-block: stacks-block-height,
      active: true,
      claim-count: u0,
      last-claim-block: u0
    })
    (var-set total-pool-balance (+ (var-get total-pool-balance) stake))
    (var-set total-members (+ (var-get total-members) u1))
    (ok true)
  )
)

(define-public (pay-premium)
  (let
    (
      (sender tx-sender)
      (member-data (unwrap! (map-get? members sender) err-not-member))
      (premium-amount (var-get premium-rate))
    )
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (asserts! (get active member-data) err-member-not-eligible)
    (try! (stx-transfer? premium-amount sender (as-contract tx-sender)))
    (map-set members sender (merge member-data {
      last-premium-block: stacks-block-height,
      total-contributed: (+ (get total-contributed member-data) premium-amount)
    }))
    (var-set total-pool-balance (+ (var-get total-pool-balance) premium-amount))
    (map-set member-contributions
      { member: sender, block-height: stacks-block-height }
      premium-amount
    )
    (ok true)
  )
)

(define-public (submit-claim (description (string-ascii 256)) (amount uint))
  (let
    (
      (sender tx-sender)
      (member-data (unwrap! (map-get? members sender) err-not-member))
      (new-claim-id (+ (var-get claim-counter) u1))
      (max-coverage (calculate-coverage-amount sender))
    )
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (asserts! (is-member-eligible sender) err-member-not-eligible)
    (asserts! (<= amount max-coverage) err-invalid-amount)
    (asserts! 
      (or 
        (is-eq (get last-claim-block member-data) u0)
        (>= (- stacks-block-height (get last-claim-block member-data)) claim-cooldown-period)
      )
      err-already-claimed-this-period
    )
    (map-set claims new-claim-id {
      claimant: sender,
      amount-requested: amount,
      description: description,
      submission-block: stacks-block-height,
      voting-end-block: (+ stacks-block-height voting-period),
      votes-for: u0,
      votes-against: u0,
      total-voters: u0,
      status: "active",
      processed: false
    })
    (var-set claim-counter new-claim-id)
    (ok new-claim-id)
  )
)

(define-public (vote-on-claim (claim-id uint) (vote-for bool))
  (let
    (
      (sender tx-sender)
      (claim-data (unwrap! (map-get? claims claim-id) err-claim-not-found))
      (member-data (unwrap! (map-get? members sender) err-not-member))
      (voting-weight (calculate-member-voting-weight sender))
    )
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (asserts! (is-member-eligible sender) err-member-not-eligible)
    (asserts! (not (is-eq sender (get claimant claim-data))) err-not-member)
    (asserts! (is-eq (get status claim-data) "active") err-claim-not-active)
    (asserts! (<= stacks-block-height (get voting-end-block claim-data)) err-voting-ended)
    (asserts! (is-none (map-get? claim-votes { claim-id: claim-id, voter: sender })) err-already-voted)
    (map-set claim-votes
      { claim-id: claim-id, voter: sender }
      { vote: vote-for, weight: voting-weight }
    )
    (map-set claims claim-id (merge claim-data {
      votes-for: (if vote-for (+ (get votes-for claim-data) voting-weight) (get votes-for claim-data)),
      votes-against: (if vote-for (get votes-against claim-data) (+ (get votes-against claim-data) voting-weight)),
      total-voters: (+ (get total-voters claim-data) u1)
    }))
    (ok true)
  )
)

(define-public (finalize-claim (claim-id uint))
  (let
    (
      (claim-data (unwrap! (map-get? claims claim-id) err-claim-not-found))
      (claimant (get claimant claim-data))
      (member-data (unwrap! (map-get? members claimant) err-not-member))
      (total-votes (+ (get votes-for claim-data) (get votes-against claim-data)))
      (approval-rate (if (> total-votes u0) (/ (* (get votes-for claim-data) u100) total-votes) u0))
    )
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (asserts! (not (get processed claim-data)) err-claim-already-processed)
    (asserts! (> stacks-block-height (get voting-end-block claim-data)) err-claim-not-active)
    (asserts! (>= (get total-voters claim-data) minimum-votes-required) err-claim-not-active)
    (if (>= approval-rate approval-threshold)
      (begin
        (try! (transfer-from-pool claimant (get amount-requested claim-data)))
        (map-set claims claim-id (merge claim-data {
          status: "approved",
          processed: true
        }))
        (map-set members claimant (merge member-data {
          claim-count: (+ (get claim-count member-data) u1),
          last-claim-block: stacks-block-height
        }))
        (ok "approved")
      )
      (begin
        (map-set claims claim-id (merge claim-data {
          status: "rejected",
          processed: true
        }))
        (ok "rejected")
      )
    )
  )
)

(define-public (submit-proposal (proposal-type (string-ascii 50)) (new-value uint) (description (string-ascii 256)))
  (let
    (
      (sender tx-sender)
      (new-proposal-id (+ (var-get proposal-counter) u1))
    )
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (asserts! (is-member-eligible sender) err-member-not-eligible)
    (map-set proposals new-proposal-id {
      proposer: sender,
      proposal-type: proposal-type,
      new-value: new-value,
      description: description,
      submission-block: stacks-block-height,
      voting-end-block: (+ stacks-block-height voting-period),
      votes-for: u0,
      votes-against: u0,
      executed: false
    })
    (var-set proposal-counter new-proposal-id)
    (ok new-proposal-id)
  )
)

(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
  (let
    (
      (sender tx-sender)
      (proposal-data (unwrap! (map-get? proposals proposal-id) err-proposal-not-found))
      (voting-weight (calculate-member-voting-weight sender))
    )
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (asserts! (is-member-eligible sender) err-member-not-eligible)
    (asserts! (<= stacks-block-height (get voting-end-block proposal-data)) err-voting-ended)
    (asserts! (is-none (map-get? proposal-votes { proposal-id: proposal-id, voter: sender })) err-already-voted)
    (map-set proposal-votes
      { proposal-id: proposal-id, voter: sender }
      vote-for
    )
    (map-set proposals proposal-id (merge proposal-data {
      votes-for: (if vote-for (+ (get votes-for proposal-data) voting-weight) (get votes-for proposal-data)),
      votes-against: (if vote-for (get votes-against proposal-data) (+ (get votes-against proposal-data) voting-weight))
    }))
    (ok true)
  )
)

(define-public (execute-proposal (proposal-id uint))
  (let
    (
      (proposal-data (unwrap! (map-get? proposals proposal-id) err-proposal-not-found))
      (total-votes (+ (get votes-for proposal-data) (get votes-against proposal-data)))
      (approval-rate (if (> total-votes u0) (/ (* (get votes-for proposal-data) u100) total-votes) u0))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (not (get executed proposal-data)) err-claim-already-processed)
    (asserts! (> stacks-block-height (get voting-end-block proposal-data)) err-claim-not-active)
    (asserts! (>= approval-rate approval-threshold) err-claim-not-active)
    (if (is-eq (get proposal-type proposal-data) "premium-rate")
      (var-set premium-rate (get new-value proposal-data))
      (if (is-eq (get proposal-type proposal-data) "coverage-multiplier")
        (var-set coverage-multiplier (get new-value proposal-data))
        false
      )
    )
    (map-set proposals proposal-id (merge proposal-data { executed: true }))
    (ok true)
  )
)

(define-public (deactivate-membership)
  (let
    (
      (sender tx-sender)
      (member-data (unwrap! (map-get? members sender) err-not-member))
    )
    (asserts! (get active member-data) err-member-not-eligible)
    (map-set members sender (merge member-data { active: false }))
    (var-set total-members (- (var-get total-members) u1))
    (ok true)
  )
)

(define-public (reactivate-membership)
  (let
    (
      (sender tx-sender)
      (member-data (unwrap! (map-get? members sender) err-not-member))
    )
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (asserts! (not (get active member-data)) err-already-member)
    (asserts! (<= (- stacks-block-height (get last-premium-block member-data)) (+ u4320 grace-period-blocks)) err-grace-period-expired)
    (try! (pay-premium))
    (map-set members sender (merge member-data { active: true }))
    (var-set total-members (+ (var-get total-members) u1))
    (ok true)
  )
)

(define-public (emergency-pause)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set contract-paused true)
    (ok true)
  )
)

(define-public (emergency-unpause)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set contract-paused false)
    (ok true)
  )
)

;; Read-Only Functions

(define-read-only (get-member-info (member principal))
  (map-get? members member)
)

(define-read-only (get-claim-info (claim-id uint))
  (map-get? claims claim-id)
)

(define-read-only (get-proposal-info (proposal-id uint))
  (map-get? proposals proposal-id)
)

(define-read-only (get-pool-balance)
  (ok (var-get total-pool-balance))
)

(define-read-only (get-total-members)
  (ok (var-get total-members))
)

(define-read-only (get-member-eligibility (member principal))
  (ok (is-member-eligible member))
)

(define-read-only (get-member-coverage (member principal))
  (ok (calculate-coverage-amount member))
)

(define-read-only (get-member-voting-weight (member principal))
  (ok (calculate-member-voting-weight member))
)

(define-read-only (get-claim-vote (claim-id uint) (voter principal))
  (map-get? claim-votes { claim-id: claim-id, voter: voter })
)

(define-read-only (get-proposal-vote (proposal-id uint) (voter principal))
  (map-get? proposal-votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-contract-status)
  (ok {
    paused: (var-get contract-paused),
    total-pool: (var-get total-pool-balance),
    total-members: (var-get total-members),
    premium-rate: (var-get premium-rate),
    coverage-multiplier: (var-get coverage-multiplier)
  })
)

(define-read-only (get-claim-counter)
  (ok (var-get claim-counter))
)

(define-read-only (get-proposal-counter)
  (ok (var-get proposal-counter))
)

;; title: gig-worker-insurance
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

