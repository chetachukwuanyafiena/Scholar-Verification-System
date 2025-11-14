;; ScienceFund DAO - Decentralized Research Funding Platform
;; A comprehensive smart contract for democratizing scientific research 
;; funding through decentralized governance, milestone-based funding, 
;; and community-driven proposal evaluation

;; ERROR CONSTANTS - All validation and authorization errors
(define-constant ERR-UNAUTHORIZED-ONLY-ADMIN-ACCESS (err u100))
(define-constant ERR-RESOURCE-NOT-FOUND-IN-REGISTRY (err u101))
(define-constant ERR-UNAUTHORIZED-MEMBER-ACCESS (err u102))
(define-constant ERR-INVALID-FUNDING-AMOUNT-PROVIDED (err u103))
(define-constant ERR-VOTING-PERIOD-HAS-EXPIRED (err u104))
(define-constant ERR-VOTING-PERIOD-STILL-ACTIVE (err u105))
(define-constant ERR-DUPLICATE-VOTE-NOT-ALLOWED (err u106))
(define-constant ERR-INSUFFICIENT-TREASURY-BALANCE (err u107))
(define-constant ERR-PROPOSAL-NOT-IN-FUNDED-STATE (err u108))
(define-constant ERR-MILESTONE-NOT-FOUND-IN-PROJECT (err u109))
(define-constant ERR-MILESTONE-ALREADY-COMPLETED (err u110))
(define-constant ERR-INVALID-PROPOSAL-PARAMETERS-PROVIDED (err u111))
(define-constant ERR-MEMBER-ALREADY-REGISTERED (err u112))
(define-constant ERR-INSUFFICIENT-VOTING-POWER-AVAILABLE (err u113))
(define-constant ERR-INVALID-INPUT-DATA-FORMAT (err u114))

;; CONFIGURATION CONSTANTS
(define-constant contract-administrator-address tx-sender)
(define-constant minimum-proposal-deposit-amount-microstx u1000000) ;; 1 STX in microSTX
(define-constant default-voting-period-duration-blocks u1440) ;; ~10 days in blocks
(define-constant required-quorum-participation-percentage u51) ;; 51% participation required
(define-constant reputation-reward-for-voting-participation u10)
(define-constant reputation-reward-for-milestone-achievement u50)
(define-constant reputation-reward-for-researcher-verification u100)
(define-constant base-member-voting-power-amount u1)
(define-constant reputation-to-voting-power-conversion-ratio u100)

;; STATE VARIABLES - Global contract state management
(define-data-var next-available-proposal-id uint u1)
(define-data-var total-treasury-balance-microstx uint u0)
(define-data-var current-proposal-deposit-requirement-microstx uint minimum-proposal-deposit-amount-microstx)
(define-data-var current-voting-period-duration-blocks uint default-voting-period-duration-blocks)
(define-data-var minimum-required-quorum-participation-rate uint required-quorum-participation-percentage)

;; DATA STRUCTURES - Core contract data maps and registries
;; Research funding proposal registry with comprehensive metadata
(define-map research-proposal-registry 
  uint 
  {
    proposal-creator-address: principal,
    research-project-title-text: (string-ascii 100),
    detailed-project-description-text: (string-ascii 500),
    total-funding-requested-microstx: uint,
    scientific-category-classification: (string-ascii 50),
    proposal-creation-block-height: uint,
    voting-end-block-height: uint,
    total-yes-votes-accumulated: uint,
    total-no-votes-accumulated: uint,
    total-unique-voters-count: uint,
    proposal-current-status-text: (string-ascii 20), ;; "active", "passed", "rejected", "funded", "completed"
    milestones-completed-count: uint,
    milestones-planned-total-count: uint
  }
)

;; Individual member voting records for full transparency and accountability
(define-map member-vote-records-registry 
  {proposal-id-reference: uint, voter-principal-address: principal} 
  {vote-support-decision-boolean: bool, voting-power-weight-applied: uint}
)

;; DAO community membership profiles and reputation tracking
(define-map dao-member-profiles-registry 
  principal 
  {
    member-reputation-score-accumulated: uint,
    member-total-contributions-microstx: uint,
    member-registration-block-height: uint,
    member-verified-researcher-status-boolean: bool
  }
)

;; Project milestone tracking with funding allocation details
(define-map project-milestone-registry
  {proposal-id-reference: uint, milestone-index-number: uint}
  {
    milestone-description-text-content: (string-ascii 200),
    milestone-funding-allocation-microstx: uint,
    milestone-completed-status-boolean: bool,
    milestone-completion-block-height: uint
  }
)

;; Verified researcher profiles with institutional affiliations
(define-map verified-researcher-registry
  principal
  {
    researcher-full-name-text: (string-ascii 50),
    researcher-institution-affiliation-text: (string-ascii 100),
    researcher-specialization-domains-text: (string-ascii 200),
    researcher-publications-count-total: uint,
    institution-verified-status-boolean: bool
  }
)

;; INPUT VALIDATION FUNCTIONS - Security and data integrity checks
(define-private (validate-long-string-input (input-string-to-validate (string-ascii 500)))
  (let ((string-length-value (len input-string-to-validate)))
    (and 
      (> string-length-value u0)
      (< string-length-value u501)
      (not (is-eq input-string-to-validate ""))
    )
  )
)

(define-private (validate-short-string-input (input-string-to-validate (string-ascii 100)))
  (let ((string-length-value (len input-string-to-validate)))
    (and 
      (> string-length-value u0)
      (< string-length-value u101)
      (not (is-eq input-string-to-validate ""))
    )
  )
)

(define-private (validate-medium-string-input (input-string-to-validate (string-ascii 200)))
  (let ((string-length-value (len input-string-to-validate)))
    (and 
      (> string-length-value u0)
      (< string-length-value u201)
      (not (is-eq input-string-to-validate ""))
    )
  )
)

(define-private (validate-name-string-input (input-string-to-validate (string-ascii 50)))
  (let ((string-length-value (len input-string-to-validate)))
    (and 
      (> string-length-value u0)
      (< string-length-value u51)
      (not (is-eq input-string-to-validate ""))
    )
  )
)

(define-private (validate-uint-within-bounds (input-uint-value uint))
  (and 
    (>= input-uint-value u0)
    (<= input-uint-value u340282366920938463463374607431768211455) ;; Maximum uint value
  )
)

(define-private (validate-milestone-index-number (milestone-index-input uint) (total-milestones-planned uint))
  (and 
    (> milestone-index-input u0)
    (<= milestone-index-input total-milestones-planned)
    (validate-uint-within-bounds milestone-index-input)
  )
)

(define-private (validate-principal-address-input (principal-address-input principal))
  (not (is-eq principal-address-input 'SP000000000000000000002Q6VF78)) ;; Not null principal address
)

;; READ-ONLY QUERY FUNCTIONS - Data retrieval without state changes
(define-read-only (get-proposal-details-by-id (proposal-id-lookup uint))
  (map-get? research-proposal-registry proposal-id-lookup)
)

(define-read-only (get-member-profile-by-address (member-address-lookup principal))
  (map-get? dao-member-profiles-registry member-address-lookup)
)

(define-read-only (get-vote-record-by-proposal-and-voter (proposal-id-lookup uint) (voter-address-lookup principal))
  (map-get? member-vote-records-registry {proposal-id-reference: proposal-id-lookup, voter-principal-address: voter-address-lookup})
)

(define-read-only (get-current-treasury-balance-microstx)
  (var-get total-treasury-balance-microstx)
)

(define-read-only (get-voting-period-duration-blocks)
  (var-get current-voting-period-duration-blocks)
)

(define-read-only (get-quorum-threshold-percentage)
  (var-get minimum-required-quorum-participation-rate)
)

(define-read-only (calculate-member-voting-power-by-address (member-address-input principal))
  (let ((member-profile-data (unwrap! (map-get? dao-member-profiles-registry member-address-input) u0)))
    (+ base-member-voting-power-amount 
       (/ (get member-reputation-score-accumulated member-profile-data) 
          reputation-to-voting-power-conversion-ratio))
  )
)

(define-read-only (get-milestone-details-by-proposal-and-index (proposal-id-lookup uint) (milestone-index-lookup uint))
  (map-get? project-milestone-registry {proposal-id-reference: proposal-id-lookup, milestone-index-number: milestone-index-lookup})
)

(define-read-only (get-researcher-profile-by-address (researcher-address-lookup principal))
  (map-get? verified-researcher-registry researcher-address-lookup)
)

(define-read-only (check-if-proposal-passed-by-id (proposal-id-to-check uint))
  (let ((proposal-details-data (unwrap! (map-get? research-proposal-registry proposal-id-to-check) false)))
    (let (
      (yes-votes-total (get total-yes-votes-accumulated proposal-details-data))
      (no-votes-total (get total-no-votes-accumulated proposal-details-data))
      (total-votes-cast (+ yes-votes-total no-votes-total))
      (quorum-percentage-required (var-get minimum-required-quorum-participation-rate))
      (estimated-members-total (get-estimated-total-active-members))
    )
      (and 
        (>= total-votes-cast (/ (* estimated-members-total quorum-percentage-required) u100))
        (> yes-votes-total no-votes-total)
        (is-eq (get proposal-current-status-text proposal-details-data) "active")
        (<= (get voting-end-block-height proposal-details-data) stacks-block-height)
      )
    )
  )
)

(define-read-only (get-estimated-total-active-members)
  ;; Simplified member count estimation - production would maintain accurate counter
  u100
)

;; INTERNAL UTILITY FUNCTIONS - Private helper functions
(define-private (check-if-member-is-registered (member-address-to-check principal))
  (is-some (map-get? dao-member-profiles-registry member-address-to-check))
)

(define-private (create-new-member-profile (new-member-address principal))
  (map-set dao-member-profiles-registry new-member-address {
    member-reputation-score-accumulated: u0,
    member-total-contributions-microstx: u0,
    member-registration-block-height: stacks-block-height,
    member-verified-researcher-status-boolean: false
  })
)

(define-private (add-reputation-to-member (member-address-target principal) (reputation-points-to-add uint))
  (let ((member-profile-existing (unwrap! (map-get? dao-member-profiles-registry member-address-target) false)))
    (map-set dao-member-profiles-registry member-address-target 
      (merge member-profile-existing {
        member-reputation-score-accumulated: (+ (get member-reputation-score-accumulated member-profile-existing) 
                                                reputation-points-to-add)
      })
    )
    true
  )
)

;; CORE MEMBERSHIP FUNCTIONS - DAO participation and registration
;; Community membership registration function
(define-public (register-as-dao-member)
  (begin
    (asserts! (not (check-if-member-is-registered tx-sender)) ERR-MEMBER-ALREADY-REGISTERED)
    (create-new-member-profile tx-sender)
    (ok true)
  )
)

;; Scientific researcher profile creation and credential establishment
(define-public (create-researcher-profile 
               (researcher-full-name-input (string-ascii 50)) 
               (institution-affiliation-input (string-ascii 100)) 
               (research-domains-input (string-ascii 200)))
  (let (
    (validated-name-string researcher-full-name-input)
    (validated-institution-string institution-affiliation-input)
    (validated-domains-string research-domains-input)
  )
    (begin
      (asserts! (check-if-member-is-registered tx-sender) ERR-UNAUTHORIZED-MEMBER-ACCESS)
      
      ;; Validate all string inputs for security
      (asserts! (validate-name-string-input validated-name-string) ERR-INVALID-INPUT-DATA-FORMAT)
      (asserts! (validate-short-string-input validated-institution-string) ERR-INVALID-INPUT-DATA-FORMAT)
      (asserts! (validate-medium-string-input validated-domains-string) ERR-INVALID-INPUT-DATA-FORMAT)
      
      (map-set verified-researcher-registry tx-sender {
        researcher-full-name-text: validated-name-string,
        researcher-institution-affiliation-text: validated-institution-string,
        researcher-specialization-domains-text: validated-domains-string,
        researcher-publications-count-total: u0,
        institution-verified-status-boolean: false
      })
      
      (let ((member-profile-current (unwrap! (map-get? dao-member-profiles-registry tx-sender) ERR-RESOURCE-NOT-FOUND-IN-REGISTRY)))
        (map-set dao-member-profiles-registry tx-sender 
          (merge member-profile-current {member-verified-researcher-status-boolean: true})
        )
      )
      
      (ok true)
    )
  )
)

;; PROPOSAL MANAGEMENT FUNCTIONS - Research funding proposal lifecycle
;; Submit new research funding proposal with comprehensive details
(define-public (create-research-proposal 
               (project-title-input (string-ascii 100))
               (project-description-input (string-ascii 500))
               (funding-amount-requested-microstx uint)
               (research-category-input (string-ascii 50))
               (total-milestones-planned-count uint))
  (let (
    (new-proposal-id-value (var-get next-available-proposal-id))
    (deposit-amount-required (var-get current-proposal-deposit-requirement-microstx))
    (validated-title-string project-title-input)
    (validated-description-string project-description-input)
    (validated-category-string research-category-input)
  )
    (begin
      (asserts! (check-if-member-is-registered tx-sender) ERR-UNAUTHORIZED-MEMBER-ACCESS)
      (asserts! (> funding-amount-requested-microstx u0) ERR-INVALID-FUNDING-AMOUNT-PROVIDED)
      (asserts! (> total-milestones-planned-count u0) ERR-INVALID-PROPOSAL-PARAMETERS-PROVIDED)
      
      ;; Validate all string inputs for security
      (asserts! (validate-short-string-input validated-title-string) ERR-INVALID-INPUT-DATA-FORMAT)
      (asserts! (validate-long-string-input validated-description-string) ERR-INVALID-INPUT-DATA-FORMAT)
      (asserts! (validate-name-string-input validated-category-string) ERR-INVALID-INPUT-DATA-FORMAT)
      
      ;; Collect security deposit from proposal creator
      (try! (stx-transfer? deposit-amount-required tx-sender (as-contract tx-sender)))
      
      ;; Register new proposal in the system
      (map-set research-proposal-registry new-proposal-id-value {
        proposal-creator-address: tx-sender,
        research-project-title-text: validated-title-string,
        detailed-project-description-text: validated-description-string,
        total-funding-requested-microstx: funding-amount-requested-microstx,
        scientific-category-classification: validated-category-string,
        proposal-creation-block-height: stacks-block-height,
        voting-end-block-height: (+ stacks-block-height (var-get current-voting-period-duration-blocks)),
        total-yes-votes-accumulated: u0,
        total-no-votes-accumulated: u0,
        total-unique-voters-count: u0,
        proposal-current-status-text: "active",
        milestones-completed-count: u0,
        milestones-planned-total-count: total-milestones-planned-count
      })
      
      ;; Increment proposal ID counter for next submission
      (var-set next-available-proposal-id (+ new-proposal-id-value u1))
      
      (ok new-proposal-id-value)
    )
  )
)

;; Define specific project milestone with funding allocation
(define-public (add-project-milestone 
               (proposal-id-target uint) 
               (milestone-index-input uint) 
               (milestone-description-input (string-ascii 200)) 
               (milestone-funding-amount-microstx uint))
  (let (
    (proposal-details-current (unwrap! (map-get? research-proposal-registry proposal-id-target) ERR-RESOURCE-NOT-FOUND-IN-REGISTRY))
    (validated-description-string milestone-description-input)
    (validated-milestone-index milestone-index-input)
  )
    (begin
      (asserts! (is-eq (get proposal-creator-address proposal-details-current) tx-sender) ERR-UNAUTHORIZED-MEMBER-ACCESS)
      (asserts! (is-eq (get proposal-current-status-text proposal-details-current) "active") ERR-VOTING-PERIOD-HAS-EXPIRED)
      (asserts! (> milestone-funding-amount-microstx u0) ERR-INVALID-FUNDING-AMOUNT-PROVIDED)
      
      ;; Validate inputs for security
      (asserts! (validate-medium-string-input validated-description-string) ERR-INVALID-INPUT-DATA-FORMAT)
      (asserts! (validate-milestone-index-number validated-milestone-index 
                                                 (get milestones-planned-total-count proposal-details-current)) 
               ERR-INVALID-INPUT-DATA-FORMAT)
      
      (map-set project-milestone-registry 
               {proposal-id-reference: proposal-id-target, milestone-index-number: validated-milestone-index} 
               {
                 milestone-description-text-content: validated-description-string,
                 milestone-funding-allocation-microstx: milestone-funding-amount-microstx,
                 milestone-completed-status-boolean: false,
                 milestone-completion-block-height: u0
               })
      
      (ok true)
    )
  )
)

;; VOTING SYSTEM FUNCTIONS - Democratic proposal evaluation
;; Cast vote on active research proposal with reputation-weighted power
(define-public (submit-vote-on-proposal (proposal-id-target uint) (vote-in-favor-boolean bool))
  (let (
    (proposal-details-current (unwrap! (map-get? research-proposal-registry proposal-id-target) ERR-RESOURCE-NOT-FOUND-IN-REGISTRY))
    (voter-power-calculated (calculate-member-voting-power-by-address tx-sender))
  )
    (begin
      (asserts! (check-if-member-is-registered tx-sender) ERR-UNAUTHORIZED-MEMBER-ACCESS)
      (asserts! (> (get voting-end-block-height proposal-details-current) stacks-block-height) ERR-VOTING-PERIOD-HAS-EXPIRED)
      (asserts! (is-none (map-get? member-vote-records-registry 
                                  {proposal-id-reference: proposal-id-target, voter-principal-address: tx-sender})) 
               ERR-DUPLICATE-VOTE-NOT-ALLOWED)
      
      ;; Record individual vote for full transparency
      (map-set member-vote-records-registry 
               {proposal-id-reference: proposal-id-target, voter-principal-address: tx-sender} 
               {
                 vote-support-decision-boolean: vote-in-favor-boolean,
                 voting-power-weight-applied: voter-power-calculated
               })
      
      ;; Update aggregate proposal vote tallies
      (if vote-in-favor-boolean
        (map-set research-proposal-registry proposal-id-target 
          (merge proposal-details-current {
            total-yes-votes-accumulated: (+ (get total-yes-votes-accumulated proposal-details-current) voter-power-calculated),
            total-unique-voters-count: (+ (get total-unique-voters-count proposal-details-current) u1)
          })
        )
        (map-set research-proposal-registry proposal-id-target 
          (merge proposal-details-current {
            total-no-votes-accumulated: (+ (get total-no-votes-accumulated proposal-details-current) voter-power-calculated),
            total-unique-voters-count: (+ (get total-unique-voters-count proposal-details-current) u1)
          })
        )
      )
      
      ;; Reward active participation with reputation points
      (add-reputation-to-member tx-sender reputation-reward-for-voting-participation)
      
      (ok true)
    )
  )
)

;; Finalize proposal after voting period ends and determine outcome
(define-public (finalize-proposal-outcome (proposal-id-target uint))
  (let ((proposal-details-current (unwrap! (map-get? research-proposal-registry proposal-id-target) ERR-RESOURCE-NOT-FOUND-IN-REGISTRY)))
    (begin
      (asserts! (<= (get voting-end-block-height proposal-details-current) stacks-block-height) ERR-VOTING-PERIOD-STILL-ACTIVE)
      (asserts! (is-eq (get proposal-current-status-text proposal-details-current) "active") ERR-VOTING-PERIOD-HAS-EXPIRED)
      
      (if (check-if-proposal-passed-by-id proposal-id-target)
        (begin
          ;; Mark proposal as community-approved and ready for funding
          (map-set research-proposal-registry proposal-id-target 
            (merge proposal-details-current {proposal-current-status-text: "passed"})
          )
          (ok "passed")
        )
        (begin
          ;; Mark proposal as rejected and refund security deposit to creator
          (map-set research-proposal-registry proposal-id-target 
            (merge proposal-details-current {proposal-current-status-text: "rejected"})
          )
          (try! (as-contract (stx-transfer? (var-get current-proposal-deposit-requirement-microstx) 
                                           tx-sender 
                                           (get proposal-creator-address proposal-details-current))))
          (ok "rejected")
        )
      )
    )
  )
)

;; FUNDING DISTRIBUTION FUNCTIONS - Treasury management and allocation
;; Distribute approved funding to researcher from DAO treasury
(define-public (release-approved-funding-to-researcher (proposal-id-target uint))
  (let ((proposal-details-current (unwrap! (map-get? research-proposal-registry proposal-id-target) ERR-RESOURCE-NOT-FOUND-IN-REGISTRY)))
    (begin
      (asserts! (is-eq (get proposal-current-status-text proposal-details-current) "passed") ERR-UNAUTHORIZED-MEMBER-ACCESS)
      (asserts! (>= (var-get total-treasury-balance-microstx) (get total-funding-requested-microstx proposal-details-current)) 
               ERR-INSUFFICIENT-TREASURY-BALANCE)
      
      ;; Transfer approved funding to research proposal creator
      (try! (as-contract (stx-transfer? (get total-funding-requested-microstx proposal-details-current) 
                                       tx-sender 
                                       (get proposal-creator-address proposal-details-current))))
      
      ;; Update DAO treasury balance after funding distribution
      (var-set total-treasury-balance-microstx 
               (- (var-get total-treasury-balance-microstx) 
                  (get total-funding-requested-microstx proposal-details-current)))
      
      ;; Update proposal status to funded state
      (map-set research-proposal-registry proposal-id-target 
        (merge proposal-details-current {proposal-current-status-text: "funded"})
      )
      
      (ok true)
    )
  )
)

;; Mark research milestone as completed and update project progress
(define-public (complete-project-milestone (proposal-id-target uint) (milestone-index-input uint))
  (let (
    (proposal-details-current (unwrap! (map-get? research-proposal-registry proposal-id-target) ERR-RESOURCE-NOT-FOUND-IN-REGISTRY))
    (validated-milestone-index milestone-index-input)
    (milestone-details-current (unwrap! (map-get? project-milestone-registry 
                                                  {proposal-id-reference: proposal-id-target, 
                                                   milestone-index-number: validated-milestone-index}) 
                                       ERR-MILESTONE-NOT-FOUND-IN-PROJECT))
  )
    (begin
      (asserts! (is-eq (get proposal-creator-address proposal-details-current) tx-sender) ERR-UNAUTHORIZED-MEMBER-ACCESS)
      (asserts! (is-eq (get proposal-current-status-text proposal-details-current) "funded") ERR-PROPOSAL-NOT-IN-FUNDED-STATE)
      (asserts! (not (get milestone-completed-status-boolean milestone-details-current)) ERR-MILESTONE-ALREADY-COMPLETED)
      
      ;; Validate milestone index for security
      (asserts! (validate-milestone-index-number validated-milestone-index 
                                                 (get milestones-planned-total-count proposal-details-current)) 
               ERR-INVALID-INPUT-DATA-FORMAT)
      
      ;; Update milestone completion status and timestamp
      (map-set project-milestone-registry 
               {proposal-id-reference: proposal-id-target, milestone-index-number: validated-milestone-index}
               (merge milestone-details-current {
                 milestone-completed-status-boolean: true,
                 milestone-completion-block-height: stacks-block-height
               }))
      
      ;; Update proposal milestone progress tracking
      (let ((updated-completed-count (+ (get milestones-completed-count proposal-details-current) u1)))
        (map-set research-proposal-registry proposal-id-target 
          (merge proposal-details-current {milestones-completed-count: updated-completed-count})
        )
        
        ;; Check if all milestones are completed and mark project as complete
        (if (is-eq updated-completed-count (get milestones-planned-total-count proposal-details-current))
          (map-set research-proposal-registry proposal-id-target 
            (merge proposal-details-current {
              proposal-current-status-text: "completed",
              milestones-completed-count: updated-completed-count
            })
          )
          true
        )
      )
      
      ;; Reward researcher with reputation for milestone achievement
      (add-reputation-to-member tx-sender reputation-reward-for-milestone-achievement)
      
      (ok true)
    )
  )
)

;; Contribute funds to DAO research treasury and track member contributions
(define-public (add-funds-to-dao-treasury (contribution-amount-microstx uint))
  (begin
    (asserts! (> contribution-amount-microstx u0) ERR-INVALID-FUNDING-AMOUNT-PROVIDED)
    (try! (stx-transfer? contribution-amount-microstx tx-sender (as-contract tx-sender)))
    (var-set total-treasury-balance-microstx 
             (+ (var-get total-treasury-balance-microstx) contribution-amount-microstx))
    
    ;; Update member contribution records and award reputation
    (if (check-if-member-is-registered tx-sender)
      (let ((member-profile-current (unwrap! (map-get? dao-member-profiles-registry tx-sender) ERR-RESOURCE-NOT-FOUND-IN-REGISTRY)))
        (begin
          (map-set dao-member-profiles-registry tx-sender 
            (merge member-profile-current {
              member-total-contributions-microstx: (+ (get member-total-contributions-microstx member-profile-current) 
                                                     contribution-amount-microstx)
            })
          )
          (add-reputation-to-member tx-sender (/ contribution-amount-microstx u10000)) ;; 1 reputation per 0.01 STX
        )
      )
      (create-new-member-profile tx-sender)
    )
    
    (ok true)
  )
)

;; ADMINISTRATIVE GOVERNANCE FUNCTIONS - Contract configuration
;; Adjust proposal voting period duration (admin only)
(define-public (update-voting-period-duration (new-duration-blocks-value uint))
  (let ((validated-duration-value new-duration-blocks-value))
    (begin
      (asserts! (is-eq tx-sender contract-administrator-address) ERR-UNAUTHORIZED-ONLY-ADMIN-ACCESS)
      ;; Validate duration is reasonable (between 1 block and ~1 year)
      (asserts! (and (> validated-duration-value u0) (<= validated-duration-value u52560)) ERR-INVALID-INPUT-DATA-FORMAT)
      (var-set current-voting-period-duration-blocks validated-duration-value)
      (ok true)
    )
  )
)

;; Modify minimum proposal security deposit requirement (admin only)
(define-public (update-proposal-deposit-amount (new-deposit-amount-microstx uint))
  (let ((validated-deposit-value new-deposit-amount-microstx))
    (begin
      (asserts! (is-eq tx-sender contract-administrator-address) ERR-UNAUTHORIZED-ONLY-ADMIN-ACCESS)
      ;; Validate deposit amount is reasonable (between 0.01 STX and 100 STX)
      (asserts! (and (>= validated-deposit-value u10000) (<= validated-deposit-value u100000000)) ERR-INVALID-INPUT-DATA-FORMAT)
      (var-set current-proposal-deposit-requirement-microstx validated-deposit-value)
      (ok true)
    )
  )
)

;; Update required participation quorum threshold (admin only)
(define-public (update-quorum-threshold (new-threshold-percentage uint))
  (begin
    (asserts! (is-eq tx-sender contract-administrator-address) ERR-UNAUTHORIZED-ONLY-ADMIN-ACCESS)
    (asserts! (<= new-threshold-percentage u100) ERR-INVALID-FUNDING-AMOUNT-PROVIDED)
    (var-set minimum-required-quorum-participation-rate new-threshold-percentage)
    (ok true)
  )
)

;; Officially verify researcher institutional credentials (admin only)
(define-public (verify-researcher-credentials (researcher-address-target principal))
  (let ((validated-researcher-address researcher-address-target))
    (begin
      (asserts! (is-eq tx-sender contract-administrator-address) ERR-UNAUTHORIZED-ONLY-ADMIN-ACCESS)
      ;; Validate principal address input
      (asserts! (validate-principal-address-input validated-researcher-address) ERR-INVALID-INPUT-DATA-FORMAT)
      (let ((researcher-profile-data (unwrap! (map-get? verified-researcher-registry validated-researcher-address) 
                                              ERR-RESOURCE-NOT-FOUND-IN-REGISTRY)))
        (map-set verified-researcher-registry validated-researcher-address 
          (merge researcher-profile-data {institution-verified-status-boolean: true})
        )
        (add-reputation-to-member validated-researcher-address reputation-reward-for-researcher-verification)
        (ok true)
      )
    )
  )
)

;; Emergency treasury fund withdrawal (admin override for critical situations)
(define-public (emergency-withdraw-from-treasury (withdrawal-amount-microstx uint))
  (begin
    (asserts! (is-eq tx-sender contract-administrator-address) ERR-UNAUTHORIZED-ONLY-ADMIN-ACCESS)
    (asserts! (>= (var-get total-treasury-balance-microstx) withdrawal-amount-microstx) ERR-INSUFFICIENT-TREASURY-BALANCE)
    (try! (as-contract (stx-transfer? withdrawal-amount-microstx tx-sender contract-administrator-address)))
    (var-set total-treasury-balance-microstx (- (var-get total-treasury-balance-microstx) withdrawal-amount-microstx))
    (ok true)
  )
)