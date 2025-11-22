;; title: InitiDerivs
;; version: 1.0.0
;; summary: Decentralized voting protocol for citizen-initiated legislation
;; description: A protocol enabling citizens to propose initiatives, vote with stake-weighted power,
;;              and execute approved proposals using treasury funds

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-PROPOSAL (err u101))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u102))
(define-constant ERR-ALREADY-VOTED (err u103))
(define-constant ERR-VOTING-CLOSED (err u104))
(define-constant ERR-VOTING-STILL-ACTIVE (err u105))
(define-constant ERR-PROPOSAL-NOT-PASSED (err u106))
(define-constant ERR-ALREADY-EXECUTED (err u107))
(define-constant ERR-INSUFFICIENT-STAKE (err u108))
(define-constant ERR-INSUFFICIENT-TREASURY (err u109))
(define-constant ERR-INVALID-AMOUNT (err u110))

;; Minimum stake required to create a proposal (in microSTX)
(define-constant MIN-PROPOSAL-STAKE u1000000) ;; 1 STX
;; Voting period in blocks (~10 days assuming 10 min blocks)
(define-constant VOTING-PERIOD u1440)
;; Quorum percentage (30%)
(define-constant QUORUM-PERCENTAGE u30)
;; Approval threshold (60%)
(define-constant APPROVAL-THRESHOLD u60)

;; data vars
(define-data-var proposal-nonce uint u0)
(define-data-var treasury-balance uint u0)

;; data maps
(define-map proposals
  uint
  {
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    funding-amount: uint,
    recipient: principal,
    start-block: uint,
    end-block: uint,
    yes-votes: uint,
    no-votes: uint,
    total-stake-snapshot: uint,
    executed: bool,
    passed: bool
  }
)

(define-map votes
  { proposal-id: uint, voter: principal }
  { vote: bool, stake: uint }
)

(define-map user-stakes
  principal
  uint
)

;; private functions

(define-private (calculate-percentage (amount uint) (total uint))
  (if (is-eq total u0)
    u0
    (/ (* amount u100) total)
  )
)

;; read only functions

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-user-stake (user principal))
  (default-to u0 (map-get? user-stakes user))
)

(define-read-only (get-treasury-balance)
  (ok (var-get treasury-balance))
)

(define-read-only (get-proposal-status (proposal-id uint))
  (match (get-proposal proposal-id)
    proposal
    (let
      (
        (voting-ended (>= stacks-block-height (get end-block proposal)))
        (total-votes (+ (get yes-votes proposal) (get no-votes proposal)))
        (quorum-met (>= (calculate-percentage total-votes (get total-stake-snapshot proposal)) QUORUM-PERCENTAGE))
        (approval-met (>= (calculate-percentage (get yes-votes proposal) total-votes) APPROVAL-THRESHOLD))
      )
      (ok {
        proposal-id: proposal-id,
        active: (not voting-ended),
        quorum-met: quorum-met,
        approval-met: approval-met,
        can-execute: (and voting-ended quorum-met approval-met (not (get executed proposal))),
        yes-votes: (get yes-votes proposal),
        no-votes: (get no-votes proposal),
        turnout-percentage: (calculate-percentage total-votes (get total-stake-snapshot proposal))
      })
    )
    ERR-PROPOSAL-NOT-FOUND
  )
)

(define-read-only (get-total-staked)
  ;; This is a simplified version - in production, iterate through all user stakes
  (ok u0)
)

;; public functions

(define-public (deposit-stake (amount uint))
  (let
    (
      (current-stake (get-user-stake tx-sender))
    )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set user-stakes tx-sender (+ current-stake amount))
    (ok (+ current-stake amount))
  )
)

(define-public (withdraw-stake (amount uint))
  (let
    (
      (current-stake (get-user-stake tx-sender))
    )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (>= current-stake amount) ERR-INSUFFICIENT-STAKE)
    (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
    (map-set user-stakes tx-sender (- current-stake amount))
    (ok (- current-stake amount))
  )
)

(define-public (fund-treasury (amount uint))
  (begin
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set treasury-balance (+ (var-get treasury-balance) amount))
    (ok (var-get treasury-balance))
  )
)

(define-public (create-proposal
  (title (string-ascii 100))
  (description (string-ascii 500))
  (funding-amount uint)
  (recipient principal)
)
  (let
    (
      (proposer-stake (get-user-stake tx-sender))
      (proposal-id (+ (var-get proposal-nonce) u1))
      (start-block stacks-block-height)
      (end-block (+ stacks-block-height VOTING-PERIOD))
      (total-staked u0) ;; In production, this should calculate actual total stake
    )
    (asserts! (>= proposer-stake MIN-PROPOSAL-STAKE) ERR-INSUFFICIENT-STAKE)
    (asserts! (> funding-amount u0) ERR-INVALID-AMOUNT)

    (map-set proposals proposal-id {
      proposer: tx-sender,
      title: title,
      description: description,
      funding-amount: funding-amount,
      recipient: recipient,
      start-block: start-block,
      end-block: end-block,
      yes-votes: u0,
      no-votes: u0,
      total-stake-snapshot: (+ proposer-stake u1000000), ;; Simplified total stake calculation
      executed: false,
      passed: false
    })

    (var-set proposal-nonce proposal-id)
    (ok proposal-id)
  )
)

(define-public (vote (proposal-id uint) (vote-yes bool))
  (let
    (
      (proposal (unwrap! (get-proposal proposal-id) ERR-PROPOSAL-NOT-FOUND))
      (voter-stake (get-user-stake tx-sender))
      (current-block stacks-block-height)
    )
    (asserts! (> voter-stake u0) ERR-INSUFFICIENT-STAKE)
    (asserts! (is-none (get-vote proposal-id tx-sender)) ERR-ALREADY-VOTED)
    (asserts! (>= current-block (get start-block proposal)) ERR-VOTING-CLOSED)
    (asserts! (< current-block (get end-block proposal)) ERR-VOTING-CLOSED)

    ;; Record the vote
    (map-set votes
      { proposal-id: proposal-id, voter: tx-sender }
      { vote: vote-yes, stake: voter-stake }
    )

    ;; Update vote counts
    (map-set proposals proposal-id
      (merge proposal {
        yes-votes: (if vote-yes (+ (get yes-votes proposal) voter-stake) (get yes-votes proposal)),
        no-votes: (if vote-yes (get no-votes proposal) (+ (get no-votes proposal) voter-stake))
      })
    )

    (ok true)
  )
)

(define-public (execute-proposal (proposal-id uint))
  (let
    (
      (proposal (unwrap! (get-proposal proposal-id) ERR-PROPOSAL-NOT-FOUND))
      (current-block stacks-block-height)
      (total-votes (+ (get yes-votes proposal) (get no-votes proposal)))
      (quorum-met (>= (calculate-percentage total-votes (get total-stake-snapshot proposal)) QUORUM-PERCENTAGE))
      (approval-met (>= (calculate-percentage (get yes-votes proposal) total-votes) APPROVAL-THRESHOLD))
    )
    ;; Verify voting has ended
    (asserts! (>= current-block (get end-block proposal)) ERR-VOTING-STILL-ACTIVE)

    ;; Verify not already executed
    (asserts! (not (get executed proposal)) ERR-ALREADY-EXECUTED)

    ;; Verify quorum and approval thresholds met
    (asserts! quorum-met ERR-PROPOSAL-NOT-PASSED)
    (asserts! approval-met ERR-PROPOSAL-NOT-PASSED)

    ;; Verify treasury has sufficient funds
    (asserts! (>= (var-get treasury-balance) (get funding-amount proposal)) ERR-INSUFFICIENT-TREASURY)

    ;; Transfer funds from treasury to recipient
    (try! (as-contract (stx-transfer? (get funding-amount proposal) tx-sender (get recipient proposal))))

    ;; Update treasury balance
    (var-set treasury-balance (- (var-get treasury-balance) (get funding-amount proposal)))

    ;; Mark proposal as executed and passed
    (map-set proposals proposal-id
      (merge proposal {
        executed: true,
        passed: true
      })
    )

    (ok true)
  )
)

(define-public (cancel-proposal (proposal-id uint))
  (let
    (
      (proposal (unwrap! (get-proposal proposal-id) ERR-PROPOSAL-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get proposer proposal)) ERR-NOT-AUTHORIZED)
    (asserts! (< stacks-block-height (get end-block proposal)) ERR-VOTING-CLOSED)
    (asserts! (not (get executed proposal)) ERR-ALREADY-EXECUTED)

    ;; Mark proposal as executed (cancelled) without passing
    (map-set proposals proposal-id
      (merge proposal {
        executed: true,
        passed: false
      })
    )

    (ok true)
  )
)
