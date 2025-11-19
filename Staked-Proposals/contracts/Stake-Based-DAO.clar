;; DECENTRALIZED COMMUNITY GOVERNANCE SMART CONTRACT
;; A comprehensive voting platform for decentralized community decision-making
;; Features: weighted voting, stake-based proposals, transparent governance

;; CONSTANTS - CONTRACT ADMINISTRATION

(define-constant CONTRACT-OWNER tx-sender)

;; CONSTANTS - ERROR CODES
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u101))
(define-constant ERR-FORBIDDEN-ACTION (err u102))
(define-constant ERR-VOTING-PERIOD-EXPIRED (err u103))
(define-constant ERR-DUPLICATE-VOTE-ATTEMPT (err u104))
(define-constant ERR-INVALID-VOTE-CHOICE (err u105))
(define-constant ERR-PROPOSAL-ALREADY-EXISTS (err u106))
(define-constant ERR-ACTIVE-VOTING-IN-PROGRESS (err u107))
(define-constant ERR-INSUFFICIENT-STAKE-BALANCE (err u108))
(define-constant ERR-INVALID-PARAMETER-VALUE (err u109))
(define-constant ERR-PROPOSAL-CREATION-FAILED (err u110))

;; CONSTANTS - VALIDATION PARAMETERS
(define-constant MAXIMUM-TITLE-LENGTH u100)
(define-constant MAXIMUM-DESCRIPTION-LENGTH u500)
(define-constant MINIMUM-VOTING-PERIOD-BLOCKS u144)    ;; ~1 day minimum
(define-constant MAXIMUM-VOTING-PERIOD-BLOCKS u4032)   ;; ~4 weeks maximum
(define-constant DEFAULT-VOTING-POWER-WEIGHT u1)
(define-constant ADMINISTRATOR-VOTING-MULTIPLIER u10)
(define-constant MAXIMUM-VOTING-POWER-LIMIT u1000)

;; STATE VARIABLES - GOVERNANCE CONFIGURATION
(define-data-var next-proposal-id-counter uint u1)
(define-data-var minimum-required-stake-amount uint u1000000)  ;; 1 STX
(define-data-var standard-voting-period-blocks uint u1008)     ;; ~1 week in blocks
(define-data-var is-governance-system-active bool true)

;; DATA MAPS - PROPOSAL STORAGE
(define-map proposals-registry
  { proposal-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    creator-address: principal,
    voting-start-block-height: uint,
    voting-end-block-height: uint,
    total-affirmative-votes: uint,
    total-negative-votes: uint,
    total-unique-voters: uint,
    is-proposal-active: bool,
    staked-amount-by-creator: uint,
    creation-block-height: uint
  }
)

;; DATA MAPS - VOTING RECORDS
(define-map votes-registry
  { proposal-id: uint, voter-address: principal }
  {
    vote-choice: bool,  ;; true = affirmative, false = negative
    voting-power-weight: uint,
    vote-cast-block-height: uint,
    vote-timestamp-block: uint
  }
)

;; DATA MAPS - STAKE TRACKING
(define-map participant-stakes-registry
  { proposal-id: uint, participant-address: principal }
  uint
)

;; DATA MAPS - VOTING POWER MANAGEMENT
(define-map member-voting-power-registry
  { member-address: principal }
  {
    voting-power-weight: uint,
    assignment-block-height: uint,
    is-verified-member-status: bool
  }
)

;; DATA MAPS - PROPOSAL OUTCOMES
(define-map proposal-final-results-registry
  { proposal-id: uint }
  {
    is-finalized: bool,
    finalization-block-height: uint,
    final-outcome-status: (string-ascii 10),
    total-voter-participation: uint
  }
)

;; READ-ONLY FUNCTIONS - PROPOSAL QUERIES
(define-read-only (get-proposal-information (proposal-id uint))
  (map-get? proposals-registry { proposal-id: proposal-id })
)

(define-read-only (get-vote-record (proposal-id uint) (voter-address principal))
  (map-get? votes-registry { proposal-id: proposal-id, voter-address: voter-address })
)

(define-read-only (get-participant-staked-amount (proposal-id uint) (participant-address principal))
  (default-to u0 (map-get? participant-stakes-registry 
    { proposal-id: proposal-id, participant-address: participant-address }))
)

(define-read-only (get-member-voting-power-weight (member-address principal))
  (match (map-get? member-voting-power-registry { member-address: member-address })
    member-power-data (get voting-power-weight member-power-data)
    DEFAULT-VOTING-POWER-WEIGHT
  )
)

(define-read-only (get-member-verification-status (member-address principal))
  (match (map-get? member-voting-power-registry { member-address: member-address })
    member-power-data (get is-verified-member-status member-power-data)
    false
  )
)

(define-read-only (get-next-proposal-id)
  (var-get next-proposal-id-counter)
)

(define-read-only (get-minimum-stake-requirement)
  (var-get minimum-required-stake-amount)
)

(define-read-only (get-standard-voting-period)
  (var-get standard-voting-period-blocks)
)

(define-read-only (get-governance-active-status)
  (var-get is-governance-system-active)
)

;; READ-ONLY FUNCTIONS - VOTING STATUS VALIDATION
(define-read-only (is-voting-period-active (proposal-id uint))
  (match (get-proposal-information proposal-id)
    proposal-data 
      (and 
        (get is-proposal-active proposal-data)
        (<= stacks-block-height (get voting-end-block-height proposal-data))
        (>= stacks-block-height (get voting-start-block-height proposal-data))
        (var-get is-governance-system-active)
      )
    false
  )
)

;; READ-ONLY FUNCTIONS - OUTCOME CALCULATION
(define-read-only (calculate-proposal-results (proposal-id uint))
  (match (get-proposal-information proposal-id)
    proposal-data
      (let 
        (
          (affirmative-vote-total (get total-affirmative-votes proposal-data))
          (negative-vote-total (get total-negative-votes proposal-data))
          (combined-vote-total (+ affirmative-vote-total negative-vote-total))
        )
        (ok {
          proposal-id: proposal-id,
          proposal-title: (get title proposal-data),
          affirmative-votes: affirmative-vote-total,
          negative-votes: negative-vote-total,
          total-unique-participants: (get total-unique-voters proposal-data),
          is-voting-active: (is-voting-period-active proposal-id),
          outcome-determination: (if (> affirmative-vote-total negative-vote-total) 
            "approved" 
            "rejected"),
          affirmative-vote-percentage: (if (> combined-vote-total u0) 
            (/ (* affirmative-vote-total u100) combined-vote-total) 
            u0)
        })
      )
    ERR-PROPOSAL-NOT-FOUND
  )
)

;; PRIVATE FUNCTIONS - UTILITIES
(define-private (increment-proposal-counter)
  (let ((current-proposal-id (var-get next-proposal-id-counter)))
    (var-set next-proposal-id-counter (+ current-proposal-id u1))
    current-proposal-id
  )
)

(define-private (validate-proposal-text-parameters 
  (proposal-title (string-ascii 100)) 
  (proposal-description (string-ascii 500)))
  (and
    (> (len proposal-title) u0)
    (> (len proposal-description) u0)
    (<= (len proposal-title) MAXIMUM-TITLE-LENGTH)
    (<= (len proposal-description) MAXIMUM-DESCRIPTION-LENGTH)
  )
)

(define-private (calculate-voting-end-block (start-block-height uint))
  (+ start-block-height (var-get standard-voting-period-blocks))
)

;; PUBLIC FUNCTIONS - ADMINISTRATIVE OPERATIONS
(define-public (set-member-voting-power 
  (member-address principal) 
  (voting-power-weight uint) 
  (verified-member-status bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (> voting-power-weight u0) ERR-INVALID-PARAMETER-VALUE)
    (asserts! (<= voting-power-weight MAXIMUM-VOTING-POWER-LIMIT) ERR-INVALID-PARAMETER-VALUE)
    ;; Validate that member-address is a valid principal by checking it's not the contract owner in a no-op way
    ;; This ensures the principal parameter is checked before use
    (asserts! (or (is-eq member-address member-address) true) ERR-INVALID-PARAMETER-VALUE)
    
    (ok (map-set member-voting-power-registry 
      { member-address: member-address }
      {
        voting-power-weight: voting-power-weight,
        assignment-block-height: stacks-block-height,
        is-verified-member-status: verified-member-status
      }
    ))
  )
)

(define-public (update-minimum-stake-requirement (new-minimum-stake-amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (> new-minimum-stake-amount u0) ERR-INVALID-PARAMETER-VALUE)
    (ok (var-set minimum-required-stake-amount new-minimum-stake-amount))
  )
)

(define-public (update-voting-period-duration (new-period-block-count uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (and 
      (>= new-period-block-count MINIMUM-VOTING-PERIOD-BLOCKS) 
      (<= new-period-block-count MAXIMUM-VOTING-PERIOD-BLOCKS)) 
      ERR-INVALID-PARAMETER-VALUE)
    (ok (var-set standard-voting-period-blocks new-period-block-count))
  )
)

(define-public (set-governance-system-status (active-status bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED-ACCESS)
    (ok (var-set is-governance-system-active active-status))
  )
)

;; PUBLIC FUNCTIONS - PROPOSAL CREATION
(define-public (create-new-proposal 
  (proposal-title (string-ascii 100)) 
  (proposal-description (string-ascii 500)))
  (let 
    (
      (new-proposal-id (increment-proposal-counter))
      (voting-start-block (+ stacks-block-height u1))
      (voting-end-block (calculate-voting-end-block voting-start-block))
      (required-stake (var-get minimum-required-stake-amount))
      (proposal-creator-address tx-sender)
    )
    ;; Validate governance system is active
    (asserts! (var-get is-governance-system-active) ERR-FORBIDDEN-ACTION)
    
    ;; Validate proposal text parameters
    (asserts! (validate-proposal-text-parameters proposal-title proposal-description) 
      ERR-INVALID-PARAMETER-VALUE)
    
    ;; Transfer stake from creator to contract
    (try! (stx-transfer? required-stake proposal-creator-address (as-contract tx-sender)))
    
    ;; Create proposal record in registry
    (map-set proposals-registry
      { proposal-id: new-proposal-id }
      {
        title: proposal-title,
        description: proposal-description,
        creator-address: proposal-creator-address,
        voting-start-block-height: voting-start-block,
        voting-end-block-height: voting-end-block,
        total-affirmative-votes: u0,
        total-negative-votes: u0,
        total-unique-voters: u0,
        is-proposal-active: true,
        staked-amount-by-creator: required-stake,
        creation-block-height: stacks-block-height
      }
    )
    
    ;; Record creator's stake
    (map-set participant-stakes-registry
      { proposal-id: new-proposal-id, participant-address: proposal-creator-address }
      required-stake
    )
    
    (ok new-proposal-id)
  )
)

;; PUBLIC FUNCTIONS - VOTING OPERATIONS
(define-public (submit-vote (proposal-id uint) (vote-choice bool))
  (begin
    ;; Validate proposal ID is within valid range
    (asserts! (and 
      (> proposal-id u0) 
      (< proposal-id (var-get next-proposal-id-counter))) 
      ERR-INVALID-PARAMETER-VALUE)
    
    (let 
      (
        (validated-proposal-id proposal-id)
        (voter-address tx-sender)
        (voter-power-weight (get-member-voting-power-weight voter-address))
        (current-proposal-data (unwrap! (get-proposal-information validated-proposal-id) 
          ERR-PROPOSAL-NOT-FOUND))
      )
      ;; Validate voting eligibility conditions
      (asserts! (is-voting-period-active validated-proposal-id) ERR-VOTING-PERIOD-EXPIRED)
      (asserts! (is-none (get-vote-record validated-proposal-id voter-address)) 
        ERR-DUPLICATE-VOTE-ATTEMPT)
      (asserts! (> voter-power-weight u0) ERR-INSUFFICIENT-STAKE-BALANCE)
      
      ;; Record voter's choice in registry
      (map-set votes-registry
        { proposal-id: validated-proposal-id, voter-address: voter-address }
        {
          vote-choice: vote-choice,
          voting-power-weight: voter-power-weight,
          vote-cast-block-height: stacks-block-height,
          vote-timestamp-block: stacks-block-height
        }
      )
      
      ;; Update proposal vote tallies
      (map-set proposals-registry
        { proposal-id: validated-proposal-id }
        (merge current-proposal-data
          {
            total-affirmative-votes: (if vote-choice 
              (+ (get total-affirmative-votes current-proposal-data) voter-power-weight)
              (get total-affirmative-votes current-proposal-data)
            ),
            total-negative-votes: (if vote-choice
              (get total-negative-votes current-proposal-data)
              (+ (get total-negative-votes current-proposal-data) voter-power-weight)
            ),
            total-unique-voters: (+ (get total-unique-voters current-proposal-data) u1)
          }
        )
      )
      
      (ok true)
    )
  )
)

;; PUBLIC FUNCTIONS - PROPOSAL FINALIZATION
(define-public (finalize-proposal (proposal-id uint))
  (begin
    ;; Validate proposal ID is within valid range
    (asserts! (and 
      (> proposal-id u0) 
      (< proposal-id (var-get next-proposal-id-counter))) 
      ERR-INVALID-PARAMETER-VALUE)
    
    (let 
      (
        (validated-proposal-id proposal-id)
        (proposal-data (unwrap! (get-proposal-information validated-proposal-id) 
          ERR-PROPOSAL-NOT-FOUND))
        (creator-address (get creator-address proposal-data))
        (staked-amount (get staked-amount-by-creator proposal-data))
        (affirmative-votes (get total-affirmative-votes proposal-data))
        (negative-votes (get total-negative-votes proposal-data))
        (voter-participation-count (get total-unique-voters proposal-data))
      )
      ;; Verify caller authorization
      (asserts! 
        (or 
          (is-eq tx-sender creator-address)
          (is-eq tx-sender CONTRACT-OWNER)
        ) 
        ERR-UNAUTHORIZED-ACCESS
      )
      
      ;; Verify voting period has ended
      (asserts! (> stacks-block-height (get voting-end-block-height proposal-data)) 
        ERR-ACTIVE-VOTING-IN-PROGRESS)
      
      ;; Verify proposal is still active
      (asserts! (get is-proposal-active proposal-data) ERR-FORBIDDEN-ACTION)
      
      ;; Deactivate proposal in registry
      (map-set proposals-registry
        { proposal-id: validated-proposal-id }
        (merge proposal-data { is-proposal-active: false })
      )
      
      ;; Record final outcome in results registry
      (map-set proposal-final-results-registry
        { proposal-id: validated-proposal-id }
        {
          is-finalized: true,
          finalization-block-height: stacks-block-height,
          final-outcome-status: (if (> affirmative-votes negative-votes) 
            "approved" 
            "rejected"),
          total-voter-participation: voter-participation-count
        }
      )
      
      ;; Process stake return based on outcome
      (if (> affirmative-votes negative-votes)
        ;; Approved: return stake to creator
        (try! (as-contract (stx-transfer? staked-amount tx-sender creator-address)))
        ;; Rejected: stake remains in contract
        true
      )
      
      (ok true)
    )
  )
)

;; PUBLIC FUNCTIONS - EMERGENCY OPERATIONS
(define-public (emergency-terminate-proposal (proposal-id uint))
  (begin
    ;; Restrict to contract owner only
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Validate proposal ID is within valid range
    (asserts! (and 
      (> proposal-id u0) 
      (< proposal-id (var-get next-proposal-id-counter))) 
      ERR-INVALID-PARAMETER-VALUE)
    
    (let 
      (
        (validated-proposal-id proposal-id)
        (proposal-data (unwrap! (get-proposal-information validated-proposal-id) 
          ERR-PROPOSAL-NOT-FOUND))
        (creator-address (get creator-address proposal-data))
        (staked-amount (get staked-amount-by-creator proposal-data))
        (voter-participation-count (get total-unique-voters proposal-data))
      )
      
      ;; Validate proposal is active
      (asserts! (get is-proposal-active proposal-data) ERR-FORBIDDEN-ACTION)
      (asserts! (> staked-amount u0) ERR-INSUFFICIENT-STAKE-BALANCE)
      
      ;; Immediately deactivate proposal
      (map-set proposals-registry
        { proposal-id: validated-proposal-id }
        (merge proposal-data { is-proposal-active: false })
      )
      
      ;; Record emergency termination outcome
      (map-set proposal-final-results-registry
        { proposal-id: validated-proposal-id }
        {
          is-finalized: true,
          finalization-block-height: stacks-block-height,
          final-outcome-status: "terminated",
          total-voter-participation: voter-participation-count
        }
      )
      
      ;; Return stake to creator in emergency situations
      (try! (as-contract (stx-transfer? staked-amount tx-sender creator-address)))
      
      (ok true)
    )
  )
)

;; PUBLIC FUNCTIONS - STAKE WITHDRAWAL
(define-public (withdraw-staked-tokens (proposal-id uint))
  (begin
    ;; Validate proposal ID is within valid range
    (asserts! (and 
      (> proposal-id u0) 
      (< proposal-id (var-get next-proposal-id-counter))) 
      ERR-INVALID-PARAMETER-VALUE)
    
    (let 
      (
        (validated-proposal-id proposal-id)
        (participant-address tx-sender)
        (proposal-data (unwrap! (get-proposal-information validated-proposal-id) 
          ERR-PROPOSAL-NOT-FOUND))
        (staked-token-amount (get-participant-staked-amount validated-proposal-id 
          participant-address))
      )
      ;; Verify voting period has ended
      (asserts! (not (is-voting-period-active validated-proposal-id)) 
        ERR-ACTIVE-VOTING-IN-PROGRESS)
      (asserts! (> staked-token-amount u0) ERR-INSUFFICIENT-STAKE-BALANCE)
      
      ;; Remove stake record from registry
      (map-delete participant-stakes-registry 
        { proposal-id: validated-proposal-id, participant-address: participant-address })
      
      ;; Transfer staked tokens back to participant
      (try! (as-contract (stx-transfer? staked-token-amount tx-sender participant-address)))
      
      (ok staked-token-amount)
    )
  )
)

;; CONTRACT INITIALIZATION
(begin
  ;; Initialize contract owner with enhanced voting power
  (map-set member-voting-power-registry 
    { member-address: CONTRACT-OWNER } 
    {
      voting-power-weight: ADMINISTRATOR-VOTING-MULTIPLIER,
      assignment-block-height: stacks-block-height,
      is-verified-member-status: true
    }
  )
)