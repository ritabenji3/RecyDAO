;; RecyDAO - Community Recycling Plant DAO Smart Contract
;; A decentralized autonomous organization for managing community-owned recycling plants
;; Features: DAO governance, recycling tracking, reward distribution, and plant management

;; ===========================================
;; CONSTANTS AND ERROR CODES
;; ===========================================

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u1001))
(define-constant ERR_INVALID_MEMBER (err u1002))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u1003))
(define-constant ERR_VOTING_ENDED (err u1004))
(define-constant ERR_ALREADY_VOTED (err u1005))
(define-constant ERR_INSUFFICIENT_STAKE (err u1006))
(define-constant ERR_INVALID_MATERIAL_TYPE (err u1007))
(define-constant ERR_INVALID_AMOUNT (err u1008))
(define-constant ERR_PLANT_NOT_OPERATIONAL (err u1009))
(define-constant ERR_PROPOSAL_ACTIVE (err u1010))
(define-constant ERR_INVALID_PLANT_ID (err u1011))
(define-constant ERR_ALREADY_CLAIMED (err u1012))

;; Material type constants
(define-constant MATERIAL_PLASTIC u1)
(define-constant MATERIAL_PAPER u2)
(define-constant MATERIAL_METAL u3)
(define-constant MATERIAL_GLASS u4)
(define-constant MATERIAL_ORGANIC u5)

;; Proposal type constants
(define-constant PROPOSAL_PLANT_UPGRADE u1)
(define-constant PROPOSAL_POLICY_CHANGE u2)
(define-constant PROPOSAL_BUDGET_ALLOCATION u3)
(define-constant PROPOSAL_MEMBER_REMOVAL u4)

;; Voting and staking constants
(define-constant MIN_STAKE_FOR_PROPOSAL u1000)
(define-constant VOTING_PERIOD u144) ;; blocks (~24 hours)
(define-constant MIN_QUORUM u51) ;; 51% participation required

;; ===========================================
;; DATA VARIABLES
;; ===========================================

(define-data-var next-proposal-id uint u1)
(define-data-var next-plant-id uint u1)
(define-data-var next-submission-id uint u1)
(define-data-var total-members uint u0)
(define-data-var total-recycled-weight uint u0)
(define-data-var total-rewards-distributed uint u0)

;; ===========================================
;; DATA MAPS
;; ===========================================

;; Member management
(define-map members 
  { member: principal }
  { 
    joined-at: uint,
    stake: uint,
    reputation-score: uint,
    total-contributions: uint,
    is-operator: bool,
    is-active: bool
  }
)

;; DAO Governance - Proposals
(define-map proposals 
  { proposal-id: uint }
  {
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    proposal-type: uint,
    target-value: uint,
    created-at: uint,
    voting-ends-at: uint,
    yes-votes: uint,
    no-votes: uint,
    total-voters: uint,
    executed: bool,
    passed: bool
  }
)

;; Voting records
(define-map votes 
  { proposal-id: uint, voter: principal }
  { vote: bool, stake-weight: uint }
)

;; Recycling Plants
(define-map recycling-plants 
  { plant-id: uint }
  {
    name: (string-ascii 50),
    location: (string-ascii 100),
    operator: principal,
    capacity: uint,
    current-load: uint,
    operational: bool,
    efficiency-rating: uint,
    total-processed: uint,
    created-at: uint
  }
)

;; Recycling Submissions
(define-map recycling-submissions 
  { submission-id: uint }
  {
    contributor: principal,
    plant-id: uint,
    material-type: uint,
    weight: uint,
    quality-score: uint,
    verified: bool,
    verifier: (optional principal),
    timestamp: uint,
    reward-calculated: bool
  }
)

;; Material Processing Rates (rewards per unit weight)
(define-map material-rates 
  { material-type: uint }
  { rate-per-kg: uint }
)

;; Member reward claims tracking
(define-map reward-claims 
  { member: principal, period: uint }
  { claimed: bool, amount: uint }
)

;; ===========================================
;; PRIVATE HELPER FUNCTIONS
;; ===========================================

(define-private (is-member (account principal))
  (is-some (map-get? members { member: account }))
)

(define-private (is-operator (account principal))
  (match (map-get? members { member: account })
    member-data (get is-operator member-data)
    false
  )
)

(define-private (get-member-stake (account principal))
  (match (map-get? members { member: account })
    member-data (get stake member-data)
    u0
  )
)

(define-private (is-valid-material-type (material-type uint))
  (and (>= material-type u1) (<= material-type u5))
)

(define-private (calculate-voting-weight (stake uint))
  (+ stake (/ (* stake u10) u100)) ;; 10% bonus on stake for voting weight
)

(define-private (calculate-reward (material-type uint) (weight uint) (quality-score uint))
  (let (
    (base-rate (default-to u10 (get rate-per-kg (map-get? material-rates { material-type: material-type }))))
    (quality-multiplier (/ quality-score u100))
  )
    (/ (* (* base-rate weight) quality-multiplier) u1000)
  )
)

;; ===========================================
;; PUBLIC MEMBER FUNCTIONS
;; ===========================================

;; Join the DAO as a member
(define-public (join-dao (initial-stake uint))
  (let (
    (sender tx-sender)
  )
    (asserts! (not (is-member sender)) ERR_INVALID_MEMBER)
    (asserts! (> initial-stake u0) ERR_INSUFFICIENT_STAKE)
    
    (map-set members 
      { member: sender }
      {
        joined-at: stacks-block-height,
        stake: initial-stake,
        reputation-score: u100,
        total-contributions: u0,
        is-operator: false,
        is-active: true
      }
    )
    (var-set total-members (+ (var-get total-members) u1))
    (ok true)
  )
)

;; Increase member stake
(define-public (increase-stake (additional-stake uint))
  (let (
    (sender tx-sender)
    (current-member (unwrap! (map-get? members { member: sender }) ERR_INVALID_MEMBER))
  )
    (asserts! (> additional-stake u0) ERR_INVALID_AMOUNT)
    
    (map-set members 
      { member: sender }
      (merge current-member { stake: (+ (get stake current-member) additional-stake) })
    )
    (ok true)
  )
)

;; ===========================================
;; DAO GOVERNANCE FUNCTIONS
;; ===========================================

;; Create a new proposal
(define-public (create-proposal 
    (title (string-ascii 100)) 
    (description (string-ascii 500)) 
    (proposal-type uint) 
    (target-value uint)
  )
  (let (
    (sender tx-sender)
    (proposal-id (var-get next-proposal-id))
    (member-stake (get-member-stake sender))
  )
    (asserts! (is-member sender) ERR_NOT_AUTHORIZED)
    (asserts! (>= member-stake MIN_STAKE_FOR_PROPOSAL) ERR_INSUFFICIENT_STAKE)
    
    (map-set proposals 
      { proposal-id: proposal-id }
      {
        proposer: sender,
        title: title,
        description: description,
        proposal-type: proposal-type,
        target-value: target-value,
        created-at: stacks-block-height,
        voting-ends-at: (+ stacks-block-height VOTING_PERIOD),
        yes-votes: u0,
        no-votes: u0,
        total-voters: u0,
        executed: false,
        passed: false
      }
    )
    
    (var-set next-proposal-id (+ proposal-id u1))
    (ok proposal-id)
  )
)

;; Vote on a proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-yes bool))
  (let (
    (sender tx-sender)
    (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND))
    (member-stake (get-member-stake sender))
    (voting-weight (calculate-voting-weight member-stake))
  )
    (asserts! (is-member sender) ERR_NOT_AUTHORIZED)
    (asserts! (<= stacks-block-height (get voting-ends-at proposal)) ERR_VOTING_ENDED)
    (asserts! (is-none (map-get? votes { proposal-id: proposal-id, voter: sender })) ERR_ALREADY_VOTED)
    
    ;; Record the vote
    (map-set votes 
      { proposal-id: proposal-id, voter: sender }
      { vote: vote-yes, stake-weight: voting-weight }
    )
    
    ;; Update proposal vote counts
    (map-set proposals 
      { proposal-id: proposal-id }
      (merge proposal {
        yes-votes: (if vote-yes (+ (get yes-votes proposal) voting-weight) (get yes-votes proposal)),
        no-votes: (if vote-yes (get no-votes proposal) (+ (get no-votes proposal) voting-weight)),
        total-voters: (+ (get total-voters proposal) u1)
      })
    )
    
    (ok true)
  )
)

;; Execute a passed proposal
(define-public (execute-proposal (proposal-id uint))
  (let (
    (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND))
    (total-votes (+ (get yes-votes proposal) (get no-votes proposal)))
    (required-quorum (/ (* (var-get total-members) MIN_QUORUM) u100))
  )
    (asserts! (> stacks-block-height (get voting-ends-at proposal)) ERR_PROPOSAL_ACTIVE)
    (asserts! (not (get executed proposal)) ERR_ALREADY_CLAIMED)
    (asserts! (>= (get total-voters proposal) required-quorum) ERR_INSUFFICIENT_STAKE)
    
    (let (
      (passed (> (get yes-votes proposal) (get no-votes proposal)))
    )
      (map-set proposals 
        { proposal-id: proposal-id }
        (merge proposal { executed: true, passed: passed })
      )
      (ok passed)
    )
  )
)

;; ===========================================
;; RECYCLING PLANT MANAGEMENT
;; ===========================================

;; Register a new recycling plant
(define-public (register-plant 
    (name (string-ascii 50)) 
    (location (string-ascii 100)) 
    (capacity uint)
  )
  (let (
    (sender tx-sender)
    (plant-id (var-get next-plant-id))
  )
    (asserts! (is-operator sender) ERR_NOT_AUTHORIZED)
    
    (map-set recycling-plants 
      { plant-id: plant-id }
      {
        name: name,
        location: location,
        operator: sender,
        capacity: capacity,
        current-load: u0,
        operational: true,
        efficiency-rating: u100,
        total-processed: u0,
        created-at: stacks-block-height
      }
    )
    
    (var-set next-plant-id (+ plant-id u1))
    (ok plant-id)
  )
)

;; Update plant operational status
(define-public (update-plant-status (plant-id uint) (operational bool))
  (let (
    (sender tx-sender)
    (plant (unwrap! (map-get? recycling-plants { plant-id: plant-id }) ERR_INVALID_PLANT_ID))
  )
    (asserts! (is-eq sender (get operator plant)) ERR_NOT_AUTHORIZED)
    
    (map-set recycling-plants 
      { plant-id: plant-id }
      (merge plant { operational: operational })
    )
    (ok true)
  )
)

;; ===========================================
;; RECYCLING SUBMISSION FUNCTIONS
;; ===========================================

;; Submit recycling contribution
(define-public (submit-recycling 
    (plant-id uint) 
    (material-type uint) 
    (weight uint)
  )
  (let (
    (sender tx-sender)
    (submission-id (var-get next-submission-id))
    (plant (unwrap! (map-get? recycling-plants { plant-id: plant-id }) ERR_INVALID_PLANT_ID))
  )
    (asserts! (is-member sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-valid-material-type material-type) ERR_INVALID_MATERIAL_TYPE)
    (asserts! (> weight u0) ERR_INVALID_AMOUNT)
    (asserts! (get operational plant) ERR_PLANT_NOT_OPERATIONAL)
    
    ;; Create submission record
    (map-set recycling-submissions 
      { submission-id: submission-id }
      {
        contributor: sender,
        plant-id: plant-id,
        material-type: material-type,
        weight: weight,
        quality-score: u80, ;; Default quality score
        verified: false,
        verifier: none,
        timestamp: stacks-block-height,
        reward-calculated: false
      }
    )
    
    ;; Update plant load and member contributions
    (map-set recycling-plants 
      { plant-id: plant-id }
      (merge plant { 
        current-load: (+ (get current-load plant) weight),
        total-processed: (+ (get total-processed plant) weight)
      })
    )
    
    ;; Update member contributions
    (let (
      (member-data (unwrap! (map-get? members { member: sender }) ERR_INVALID_MEMBER))
    )
      (map-set members 
        { member: sender }
        (merge member-data { 
          total-contributions: (+ (get total-contributions member-data) weight)
        })
      )
    )
    
    (var-set next-submission-id (+ submission-id u1))
    (var-set total-recycled-weight (+ (var-get total-recycled-weight) weight))
    (ok submission-id)
  )
)

;; Verify recycling submission (operators only)
(define-public (verify-submission (submission-id uint) (quality-score uint))
  (let (
    (sender tx-sender)
    (submission (unwrap! (map-get? recycling-submissions { submission-id: submission-id }) ERR_PROPOSAL_NOT_FOUND))
  )
    (asserts! (is-operator sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (get verified submission)) ERR_ALREADY_CLAIMED)
    (asserts! (<= quality-score u100) ERR_INVALID_AMOUNT)
    
    (map-set recycling-submissions 
      { submission-id: submission-id }
      (merge submission { 
        verified: true, 
        verifier: (some sender),
        quality-score: quality-score,
        reward-calculated: true
      })
    )
    (ok true)
  )
)

;; ===========================================
;; REWARD SYSTEM FUNCTIONS
;; ===========================================

;; Set material processing rates (operators only)
(define-public (set-material-rate (material-type uint) (rate-per-kg uint))
  (begin
    (asserts! (is-operator tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-valid-material-type material-type) ERR_INVALID_MATERIAL_TYPE)
    (asserts! (> rate-per-kg u0) ERR_INVALID_AMOUNT)
    
    (map-set material-rates 
      { material-type: material-type }
      { rate-per-kg: rate-per-kg }
    )
    (ok true)
  )
)

;; Calculate rewards for verified submission
(define-public (calculate-submission-reward (submission-id uint))
  (let (
    (submission (unwrap! (map-get? recycling-submissions { submission-id: submission-id }) ERR_PROPOSAL_NOT_FOUND))
  )
    (asserts! (get verified submission) ERR_NOT_AUTHORIZED)
    (asserts! (not (get reward-calculated submission)) ERR_ALREADY_CLAIMED)
    
    (let (
      (reward (calculate-reward 
        (get material-type submission) 
        (get weight submission) 
        (get quality-score submission)
      ))
    )
      (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) reward))
      (ok reward)
    )
  )
)

;; Grant operator privileges (contract owner only)
(define-public (grant-operator-privileges (member principal))
  (let (
    (member-data (unwrap! (map-get? members { member: member }) ERR_INVALID_MEMBER))
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    
    (map-set members 
      { member: member }
      (merge member-data { is-operator: true })
    )
    (ok true)
  )
)

;; ===========================================
;; READ-ONLY FUNCTIONS
;; ===========================================

;; Get member information
(define-read-only (get-member (member principal))
  (map-get? members { member: member })
)

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

;; Get plant information
(define-read-only (get-plant (plant-id uint))
  (map-get? recycling-plants { plant-id: plant-id })
)

;; Get submission details
(define-read-only (get-submission (submission-id uint))
  (map-get? recycling-submissions { submission-id: submission-id })
)

;; Get DAO statistics
(define-read-only (get-dao-stats)
  {
    total-members: (var-get total-members),
    total-recycled-weight: (var-get total-recycled-weight),
    total-rewards-distributed: (var-get total-rewards-distributed),
    next-proposal-id: (var-get next-proposal-id),
    next-plant-id: (var-get next-plant-id)
  }
)

;; Get material rate
(define-read-only (get-material-rate (material-type uint))
  (map-get? material-rates { material-type: material-type })
)

;; Check if user has voted on proposal
(define-read-only (has-voted (proposal-id uint) (voter principal))
  (is-some (map-get? votes { proposal-id: proposal-id, voter: voter }))
)

;; Initialize material rates (called once during deployment)
(define-private (initialize-material-rates)
  (begin
    (map-set material-rates { material-type: MATERIAL_PLASTIC } { rate-per-kg: u15 })
    (map-set material-rates { material-type: MATERIAL_PAPER } { rate-per-kg: u10 })
    (map-set material-rates { material-type: MATERIAL_METAL } { rate-per-kg: u25 })
    (map-set material-rates { material-type: MATERIAL_GLASS } { rate-per-kg: u12 })
    (map-set material-rates { material-type: MATERIAL_ORGANIC } { rate-per-kg: u8 })
  )
)

;; Initialize the contract
(initialize-material-rates)
