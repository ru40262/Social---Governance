(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u101))
(define-constant ERR_PROPOSAL_ENDED (err u102))
(define-constant ERR_ALREADY_VOTED (err u103))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u104))
(define-constant ERR_PROPOSAL_ACTIVE (err u105))
(define-constant ERR_INVALID_VOTES (err u106))
(define-constant ERR_INVALID_TIME_WEIGHT (err u107))

(define-data-var proposal-counter uint u0)

(define-constant ERR_USER_NOT_FOUND (err u201))
(define-constant ERR_INSUFFICIENT_REPUTATION (err u202))
(define-constant ERR_INVALID_AMOUNT (err u203))

(define-data-var reputation-threshold uint u100)
(define-data-var decay-rate uint u5)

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
  { vote-count: uint, cost-paid: uint, time-weight: uint, vote-block: uint }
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

(define-read-only (calculate-time-weight (proposal-id uint) (current-block uint))
  (match (map-get? proposals proposal-id)
    proposal
    (let
      (
        (proposal-start (- (get end-block proposal) u144))
        (proposal-duration u144)
        (blocks-elapsed (- current-block proposal-start))
        (time-factor (if (>= blocks-elapsed proposal-duration) 
                      proposal-duration 
                      blocks-elapsed))
        (weight-multiplier (- u200 (/ (* time-factor u100) proposal-duration)))
      )
      (if (< weight-multiplier u100) u100 weight-multiplier)
    )
    u100
  )
)

(define-read-only (get-voting-phase (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal
    (let
      (
        (proposal-start (- (get end-block proposal) u144))
        (proposal-duration u144)
        (current-progress (- stacks-block-height proposal-start))
        (progress-percentage (/ (* current-progress u100) proposal-duration))
      )
      (if (<= progress-percentage u25)
        "early"
        (if (<= progress-percentage u75)
          "middle"
          "late"
        )
      )
    )
    "unknown"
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
      (time-weight (calculate-time-weight proposal-id stacks-block-height))
      (weighted-vote-strength (/ (* vote-strength time-weight) u100))
    )
    (asserts! (> vote-strength u0) ERR_INVALID_VOTES)
    (asserts! (< stacks-block-height (get end-block proposal)) ERR_PROPOSAL_ENDED)
    (asserts! (is-none existing-vote) ERR_ALREADY_VOTED)
    (asserts! (>= (stx-get-balance tx-sender) vote-cost) ERR_INSUFFICIENT_PAYMENT)
    (asserts! (>= time-weight u100) ERR_INVALID_TIME_WEIGHT)
    
    (try! (stx-transfer? vote-cost tx-sender (as-contract tx-sender)))
    
    (map-set votes { proposal-id: proposal-id, voter: tx-sender }
      {
        vote-count: vote-strength,
        cost-paid: vote-cost,
        time-weight: time-weight,
        vote-block: stacks-block-height
      }
    )
    
    (map-set proposals proposal-id
      (merge proposal
        {
          total-votes: (+ (get total-votes proposal) weighted-vote-strength),
          total-cost: (+ (get total-cost proposal) vote-cost)
        }
      )
    )
    
    (if support
      (map-set proposal-results proposal-id
        (merge current-results
          {
            yes-votes: (+ (get yes-votes current-results) weighted-vote-strength),
            yes-cost: (+ (get yes-cost current-results) vote-cost)
          }
        )
      )
      (map-set proposal-results proposal-id
        (merge current-results
          {
            no-votes: (+ (get no-votes current-results) weighted-vote-strength),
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

(define-read-only (get-time-weighted-vote-info (proposal-id uint) (voter principal))
  (match (map-get? votes { proposal-id: proposal-id, voter: voter })
    vote-info
    (ok {
      original-strength: (get vote-count vote-info),
      time-weight: (get time-weight vote-info),
      effective-strength: (/ (* (get vote-count vote-info) (get time-weight vote-info)) u100),
      vote-block: (get vote-block vote-info),
      voting-phase: (get-voting-phase proposal-id)
    })
    ERR_PROPOSAL_NOT_FOUND
  )
)

(define-read-only (calculate-early-voter-bonus (proposal-id uint))
  (let
    (
      (current-weight (calculate-time-weight proposal-id stacks-block-height))
    )
    (if (> current-weight u150)
      (- current-weight u100)
      u0
    )
  )
)




(define-map user-reputation
  principal
  {
    score: uint,
    participation-count: uint,
    successful-proposals: uint,
    last-activity: uint
  }
)

(define-map reputation-history
  { user: principal, activity-id: uint }
  {
    activity-type: (string-ascii 20),
    score-change: int,
    block-height: uint
  }
)

(define-data-var activity-counter uint u0)

(define-read-only (get-reputation (user principal))
  (match (map-get? user-reputation user)
    reputation (ok reputation)
    (ok { score: u0, participation-count: u0, successful-proposals: u0, last-activity: u0 })
  )
)

(define-read-only (get-reputation-score (user principal))
  (match (map-get? user-reputation user)
    reputation (get score reputation)
    u0
  )
)

(define-read-only (calculate-voting-weight (user principal))
  (let
    (
      (base-weight u100)
      (reputation-score (get-reputation-score user))
      (reputation-bonus (/ reputation-score u10))
    )
    (+ base-weight reputation-bonus)
  )
)

(define-read-only (is-trusted-user (user principal))
  (>= (get-reputation-score user) (var-get reputation-threshold))
)

(define-read-only (get-activity-history (user principal) (activity-id uint))
  (map-get? reputation-history { user: user, activity-id: activity-id })
)

(define-public (record-participation (user principal) (activity-type (string-ascii 20)))
  (let
    (
      (current-reputation (unwrap! (get-reputation user) ERR_USER_NOT_FOUND))
      (activity-id (+ (var-get activity-counter) u1))
      (score-increase u10)
    )
    (map-set user-reputation user
      {
        score: (+ (get score current-reputation) score-increase),
        participation-count: (+ (get participation-count current-reputation) u1),
        successful-proposals: (get successful-proposals current-reputation),
        last-activity: stacks-block-height
      }
    )
    (map-set reputation-history { user: user, activity-id: activity-id }
      {
        activity-type: activity-type,
        score-change: (to-int score-increase),
        block-height: stacks-block-height
      }
    )
    (var-set activity-counter activity-id)
    (ok true)
  )
)

(define-public (record-successful-proposal (user principal))
  (let
    (
      (current-reputation (unwrap! (get-reputation user) ERR_USER_NOT_FOUND))
      (activity-id (+ (var-get activity-counter) u1))
      (score-increase u50)
    )
    (map-set user-reputation user
      {
        score: (+ (get score current-reputation) score-increase),
        participation-count: (get participation-count current-reputation),
        successful-proposals: (+ (get successful-proposals current-reputation) u1),
        last-activity: stacks-block-height
      }
    )
    (map-set reputation-history { user: user, activity-id: activity-id }
      {
        activity-type: "successful-proposal",
        score-change: (to-int score-increase),
        block-height: stacks-block-height
      }
    )
    (var-set activity-counter activity-id)
    (ok true)
  )
)

(define-public (penalize-user (user principal) (penalty uint))
  (let
    (
      (current-reputation (unwrap! (get-reputation user) ERR_USER_NOT_FOUND))
      (activity-id (+ (var-get activity-counter) u1))
      (new-score (if (>= (get score current-reputation) penalty)
                   (- (get score current-reputation) penalty)
                   u0))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-set user-reputation user
      {
        score: new-score,
        participation-count: (get participation-count current-reputation),
        successful-proposals: (get successful-proposals current-reputation),
        last-activity: stacks-block-height
      }
    )
    (map-set reputation-history { user: user, activity-id: activity-id }
      {
        activity-type: "penalty",
        score-change: (to-int (- penalty)),
        block-height: stacks-block-height
      }
    )
    (var-set activity-counter activity-id)
    (ok true)
  )
)

(define-public (apply-decay)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (ok true)
  )
)

(define-public (set-reputation-threshold (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set reputation-threshold new-threshold)
    (ok true)
  )
)

(define-read-only (get-user-tier (user principal))
  (let
    (
      (reputation-score (get-reputation-score user))
    )
    (if (>= reputation-score u500)
      "expert"
      (if (>= reputation-score u200)
        "experienced"
        (if (>= reputation-score u50)
          "active"
          "newcomer"
        )
      )
    )
  )
)
