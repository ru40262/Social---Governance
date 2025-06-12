(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u101))
(define-constant ERR_PROPOSAL_ENDED (err u102))
(define-constant ERR_ALREADY_VOTED (err u103))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u104))
(define-constant ERR_PROPOSAL_ACTIVE (err u105))
(define-constant ERR_INVALID_VOTES (err u106))

(define-data-var proposal-counter uint u0)

(define-map proposals
  uint
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    creator: principal,
    end-block: uint,
    total-votes: uint,
    total-cost: uint,
    executed: bool
  }
)

(define-map votes
  { proposal-id: uint, voter: principal }
  { vote-count: uint, cost-paid: uint }
)

(define-map proposal-results
  uint
  { yes-votes: uint, no-votes: uint, yes-cost: uint, no-cost: uint }
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-proposal-results (proposal-id uint))
  (map-get? proposal-results proposal-id)
)

(define-read-only (get-proposal-counter)
  (var-get proposal-counter)
)

(define-read-only (calculate-vote-cost (vote-count uint))
  (if (is-eq vote-count u0)
    u0
    (* vote-count vote-count)
  )
)

(define-read-only (get-quadratic-strength (cost uint))
  (if (is-eq cost u0)
    u0
    (sqrti cost)
  )
)

(define-read-only (is-proposal-active (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal (< stacks-block-height (get end-block proposal))
    false
  )
)

(define-public (create-proposal (title (string-ascii 100)) (description (string-ascii 500)) (duration uint))
  (let
    (
      (proposal-id (+ (var-get proposal-counter) u1))
      (end-block (+ stacks-block-height duration))
    )
    (map-set proposals proposal-id
      {
        title: title,
        description: description,
        creator: tx-sender,
        end-block: end-block,
        total-votes: u0,
        total-cost: u0,
        executed: false
      }
    )
    (map-set proposal-results proposal-id
      {
        yes-votes: u0,
        no-votes: u0,
        yes-cost: u0,
        no-cost: u0
      }
    )
    (var-set proposal-counter proposal-id)
    (ok proposal-id)
  )
)

(define-public (vote (proposal-id uint) (support bool) (vote-strength uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals proposal-id) ERR_PROPOSAL_NOT_FOUND))
      (vote-cost (calculate-vote-cost vote-strength))
      (existing-vote (map-get? votes { proposal-id: proposal-id, voter: tx-sender }))
      (current-results (unwrap! (map-get? proposal-results proposal-id) ERR_PROPOSAL_NOT_FOUND))
    )
    (asserts! (> vote-strength u0) ERR_INVALID_VOTES)
    (asserts! (< stacks-block-height (get end-block proposal)) ERR_PROPOSAL_ENDED)
    (asserts! (is-none existing-vote) ERR_ALREADY_VOTED)
    (asserts! (>= (stx-get-balance tx-sender) vote-cost) ERR_INSUFFICIENT_PAYMENT)
    
    (try! (stx-transfer? vote-cost tx-sender (as-contract tx-sender)))
    
    (map-set votes { proposal-id: proposal-id, voter: tx-sender }
      {
        vote-count: vote-strength,
        cost-paid: vote-cost
      }
    )
    
    (map-set proposals proposal-id
      (merge proposal
        {
          total-votes: (+ (get total-votes proposal) vote-strength),
          total-cost: (+ (get total-cost proposal) vote-cost)
        }
      )
    )
    
    (if support
      (map-set proposal-results proposal-id
        (merge current-results
          {
            yes-votes: (+ (get yes-votes current-results) vote-strength),
            yes-cost: (+ (get yes-cost current-results) vote-cost)
          }
        )
      )
      (map-set proposal-results proposal-id
        (merge current-results
          {
            no-votes: (+ (get no-votes current-results) vote-strength),
            no-cost: (+ (get no-cost current-results) vote-cost)
          }
        )
      )
    )
    
    (ok true)
  )
)

(define-public (execute-proposal (proposal-id uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals proposal-id) ERR_PROPOSAL_NOT_FOUND))
      (results (unwrap! (map-get? proposal-results proposal-id) ERR_PROPOSAL_NOT_FOUND))
    )
    (asserts! (>= stacks-block-height (get end-block proposal)) ERR_PROPOSAL_ACTIVE)
    (asserts! (not (get executed proposal)) ERR_PROPOSAL_ENDED)
    
    (map-set proposals proposal-id
      (merge proposal { executed: true })
    )
    
    (ok (> (get yes-votes results) (get no-votes results)))
  )
)

(define-public (withdraw-funds (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (as-contract (stx-transfer? amount tx-sender CONTRACT_OWNER))
  )
)

(define-read-only (get-contract-balance)
  (stx-get-balance (as-contract tx-sender))
)

(define-read-only (calculate-voting-power (stx-amount uint))
  (sqrti stx-amount)
)

(define-read-only (get-proposal-status (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal
    (let
      (
        (results (unwrap-panic (map-get? proposal-results proposal-id)))
        (is-active (< stacks-block-height (get end-block proposal)))
        (is-executed (get executed proposal))
      )
      (ok {
        active: is-active,
        executed: is-executed,
        yes-votes: (get yes-votes results),
        no-votes: (get no-votes results),
        total-participants: (+ (get yes-votes results) (get no-votes results)),
        end-block: (get end-block proposal)
      })
    )
    ERR_PROPOSAL_NOT_FOUND
  )
)

(define-read-only (simulate-vote-cost (desired-votes uint))
  (calculate-vote-cost desired-votes)
)

(define-read-only (get-voter-history (voter principal) (proposal-id uint))
  (map-get? votes { proposal-id: proposal-id, voter: voter })
)