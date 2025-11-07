(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u101))
(define-constant ERR_PROPOSAL_ENDED (err u102))
(define-constant ERR_ALREADY_VOTED (err u103))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u104))
(define-constant ERR_PROPOSAL_ACTIVE (err u105))
(define-constant ERR_INVALID_VOTES (err u106))
(define-constant ERR_INVALID_TIME_WEIGHT (err u107))
(define-constant ERR_INSUFFICIENT_TREASURY (err u108))
(define-constant ERR_FUNDING_LIMIT_EXCEEDED (err u109))
(define-constant ERR_INVALID_RECIPIENT (err u110))
(define-constant ERR_QUORUM_NOT_MET (err u111))
(define-constant ERR_INVALID_QUORUM (err u112))

(define-constant ERR_ALLOCATION_NOT_FOUND (err u113))
(define-constant ERR_ALREADY_CLAIMED (err u114))
(define-constant ERR_NOT_RECIPIENT (err u115))

(define-data-var proposal-counter uint u0)

(define-constant ERR_USER_NOT_FOUND (err u201))
(define-constant ERR_INSUFFICIENT_REPUTATION (err u202))
(define-constant ERR_INVALID_AMOUNT (err u203))

(define-data-var reputation-threshold uint u100)
(define-data-var decay-rate uint u5)
(define-data-var treasury-balance uint u0)
(define-data-var max-funding-per-proposal uint u1000000)
(define-data-var total-allocated uint u0)
(define-data-var minimum-quorum-percentage uint u10)
(define-data-var total-registered-voters uint u0)
(define-data-var quorum-enabled bool true)

(define-map proposals
  uint
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    creator: principal,
    end-block: uint,
    total-votes: uint,
    total-cost: uint,
    executed: bool,
    funding-request: uint,
    funding-recipient: (optional principal),
    funded: bool,
    participant-count: uint,
    quorum-required: uint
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

(define-map treasury-allocations
  uint
  {
    proposal-id: uint,
    amount: uint,
    recipient: principal,
    allocated-at: uint,
    claimed: bool
  }
)

(define-map funding-history
  principal
  {
    total-received: uint,
    proposals-funded: uint,
    last-funding: uint
  }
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
      (required-quorum (calculate-required-quorum))
    )
    (map-set proposals proposal-id
      {
        title: title,
        description: description,
        creator: tx-sender,
        end-block: end-block,
        total-votes: u0,
        total-cost: u0,
        executed: false,
        funding-request: u0,
        funding-recipient: none,
        funded: false,
        participant-count: u0,
        quorum-required: required-quorum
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

(define-public (create-funding-proposal (title (string-ascii 100)) (description (string-ascii 500)) (duration uint) (funding-amount uint) (recipient principal))
  (let
    (
      (proposal-id (+ (var-get proposal-counter) u1))
      (end-block (+ stacks-block-height duration))
      (current-treasury (var-get treasury-balance))
      (required-quorum (calculate-required-quorum))
    )
    (asserts! (<= funding-amount (var-get max-funding-per-proposal)) ERR_FUNDING_LIMIT_EXCEEDED)
    (asserts! (<= funding-amount current-treasury) ERR_INSUFFICIENT_TREASURY)
    (asserts! (not (is-eq recipient (as-contract tx-sender))) ERR_INVALID_RECIPIENT)
    
    (map-set proposals proposal-id
      {
        title: title,
        description: description,
        creator: tx-sender,
        end-block: end-block,
        total-votes: u0,
        total-cost: u0,
        executed: false,
        funding-request: funding-amount,
        funding-recipient: (some recipient),
        funded: false,
        participant-count: u0,
        quorum-required: required-quorum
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
          total-cost: (+ (get total-cost proposal) vote-cost),
          participant-count: (+ (get participant-count proposal) u1)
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
      (proposal-passed (> (get yes-votes results) (get no-votes results)))
      (funding-amount (get funding-request proposal))
      (funding-recipient (get funding-recipient proposal))
      (quorum-met (check-quorum-met proposal-id))
    )
    (asserts! (>= stacks-block-height (get end-block proposal)) ERR_PROPOSAL_ACTIVE)
    (asserts! (not (get executed proposal)) ERR_PROPOSAL_ENDED)
    (asserts! quorum-met ERR_QUORUM_NOT_MET)
    
    (map-set proposals proposal-id
      (merge proposal { executed: true })
    )
    
    (if (and proposal-passed (> funding-amount u0) (is-some funding-recipient))
      (begin
        (try! (allocate-funds proposal-id funding-amount (unwrap-panic funding-recipient)))
        (map-set proposals proposal-id
          (merge proposal { executed: true, funded: true })
        )
      )
      true
    )
    
    (ok proposal-passed)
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

(define-read-only (get-treasury-balance)
  (var-get treasury-balance)
)

(define-read-only (get-available-treasury)
  (let
    (
      (total-balance (var-get treasury-balance))
      (allocated-amount (var-get total-allocated))
    )
    (if (>= total-balance allocated-amount)
      (- total-balance allocated-amount)
      u0
    )
  )
)

(define-read-only (get-funding-history (recipient principal))
  (match (map-get? funding-history recipient)
    history (ok history)
    (ok { total-received: u0, proposals-funded: u0, last-funding: u0 })
  )
)

(define-read-only (get-treasury-allocation (allocation-id uint))
  (map-get? treasury-allocations allocation-id)
)

(define-private (allocate-funds (proposal-id uint) (amount uint) (recipient principal))
  (let
    (
      (allocation-id proposal-id)
    )
    (asserts! (<= amount (get-available-treasury)) ERR_INSUFFICIENT_TREASURY)
    
    (map-set treasury-allocations allocation-id
      {
        proposal-id: proposal-id,
        amount: amount,
        recipient: recipient,
        allocated-at: stacks-block-height,
        claimed: false
      }
    )
    (var-set total-allocated (+ (var-get total-allocated) amount))
    (ok true)
  )
)

(define-read-only (get-claimable-amount (proposal-id uint))
  (match (map-get? treasury-allocations proposal-id)
    allocation
    (if (and (not (get claimed allocation)) (is-eq (get recipient allocation) tx-sender))
      (get amount allocation)
      u0
    )
    u0
  )
)

(define-public (claim-allocation (proposal-id uint))
  (let
    (
      (allocation (unwrap! (map-get? treasury-allocations proposal-id) ERR_ALLOCATION_NOT_FOUND))
      (amount (get amount allocation))
      (recipient (get recipient allocation))
      (claimed (get claimed allocation))
      (contract-principal (as-contract tx-sender))
      (current-history (unwrap! (get-funding-history tx-sender) ERR_USER_NOT_FOUND))
    )
    (asserts! (not claimed) ERR_ALREADY_CLAIMED)
    (asserts! (is-eq tx-sender recipient) ERR_NOT_RECIPIENT)
    (asserts! (<= amount (var-get treasury-balance)) ERR_INSUFFICIENT_TREASURY)
    (try! (stx-transfer? amount contract-principal tx-sender))
    (map-set treasury-allocations proposal-id (merge allocation { claimed: true }))
    (map-set funding-history tx-sender
      {
        total-received: (+ (get total-received current-history) amount),
        proposals-funded: (+ (get proposals-funded current-history) u1),
        last-funding: stacks-block-height
      }
    )
    (var-set total-allocated (- (var-get total-allocated) amount))
    (var-set treasury-balance (- (var-get treasury-balance) amount))
    (ok amount)
  )
)

(define-public (deposit-treasury (amount uint))
  (begin
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set treasury-balance (+ (var-get treasury-balance) amount))
    (ok amount)
  )
)

(define-public (set-max-funding (new-max uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set max-funding-per-proposal new-max)
    (ok new-max)
  )
)

(define-read-only (calculate-required-quorum)
  (let
    (
      (total-voters (var-get total-registered-voters))
      (quorum-percentage (var-get minimum-quorum-percentage))
    )
    (if (> total-voters u0)
      (/ (* total-voters quorum-percentage) u100)
      u1
    )
  )
)

(define-read-only (check-quorum-met (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal
    (let
      (
        (participants (get participant-count proposal))
        (required (get quorum-required proposal))
        (quorum-active (var-get quorum-enabled))
      )
      (if quorum-active
        (>= participants required)
        true
      )
    )
    false
  )
)

(define-read-only (get-quorum-status (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal
    (ok {
      participant-count: (get participant-count proposal),
      quorum-required: (get quorum-required proposal),
      quorum-met: (check-quorum-met proposal-id),
      quorum-percentage: (if (> (get quorum-required proposal) u0)
                           (/ (* (get participant-count proposal) u100) (get quorum-required proposal))
                           u0)
    })
    ERR_PROPOSAL_NOT_FOUND
  )
)

(define-read-only (get-participation-rate (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal
    (let
      (
        (participants (get participant-count proposal))
        (total-voters (var-get total-registered-voters))
      )
      (if (> total-voters u0)
        (/ (* participants u100) total-voters)
        u0
      )
    )
    u0
  )
)

(define-public (register-voter)
  (begin
    (var-set total-registered-voters (+ (var-get total-registered-voters) u1))
    (ok (var-get total-registered-voters))
  )
)

(define-public (set-quorum-percentage (new-percentage uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (and (>= new-percentage u1) (<= new-percentage u100)) ERR_INVALID_QUORUM)
    (var-set minimum-quorum-percentage new-percentage)
    (ok new-percentage)
  )
)

(define-public (toggle-quorum)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set quorum-enabled (not (var-get quorum-enabled)))
    (ok (var-get quorum-enabled))
  )
)

(define-read-only (get-quorum-settings)
  {
    enabled: (var-get quorum-enabled),
    minimum-percentage: (var-get minimum-quorum-percentage),
    total-registered-voters: (var-get total-registered-voters),
    current-required-quorum: (calculate-required-quorum)
  }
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
