;; DECENTRALIZED OPEN HARDWARE INNOVATION PLATFORM (DOHIP)
;; 
;; A comprehensive decentralized autonomous organization (DAO) smart contract
;; designed specifically for managing open-source hardware projects, facilitating
;; community-driven funding decisions, and enabling collaborative innovation in
;; the hardware development ecosystem.
;;
;; Core Capabilities:
;; - Democratic governance for hardware project funding
;; - Community membership management with weighted voting
;; - Transparent proposal creation and execution system  
;; - Decentralized treasury management
;; - Hardware project registry and tracking
;; - Flexible voting mechanisms with customizable parameters

;; ERROR CONSTANTS - Comprehensive error handling system

(define-constant ERROR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERROR-COMMUNITY-MEMBER-NOT-FOUND (err u101))
(define-constant ERROR-GOVERNANCE-PROPOSAL-DOES-NOT-EXIST (err u102))
(define-constant ERROR-VOTING-PERIOD-HAS-EXPIRED (err u103))
(define-constant ERROR-VOTING-STILL-IN-PROGRESS (err u104))
(define-constant ERROR-DUPLICATE-VOTE-ATTEMPT (err u105))
(define-constant ERROR-INSUFFICIENT-TREASURY-BALANCE (err u106))
(define-constant ERROR-PROPOSAL-ALREADY-EXECUTED (err u107))
(define-constant ERROR-INVALID-AMOUNT-PROVIDED (err u108))
(define-constant ERROR-INVALID-DURATION-SPECIFIED (err u109))
(define-constant ERROR-QUORUM-REQUIREMENTS-NOT-MET (err u110))
(define-constant ERROR-MEMBER-ALREADY-EXISTS (err u111))
(define-constant ERROR-INVALID-PROPOSAL-TYPE (err u112))
(define-constant ERROR-HARDWARE-PROJECT-DOES-NOT-EXIST (err u113))
(define-constant ERROR-INVALID-INPUT-DATA (err u114))

;; GOVERNANCE CONSTANTS - Core system parameters

(define-constant ORIGINAL-CONTRACT-DEPLOYER tx-sender)
(define-constant DEFAULT-MINIMUM-VOTING-PERIOD-IN-BLOCKS u144) ;; ~24 hours assuming 10min blocks
(define-constant DEFAULT-REQUIRED-QUORUM-PERCENTAGE u51)       ;; 51% participation required
(define-constant DEFAULT-REQUIRED-APPROVAL-PERCENTAGE u60)     ;; 60% approval needed
(define-constant MAXIMUM-PERCENTAGE-THRESHOLD u100)
(define-constant MINIMUM-PERCENTAGE-THRESHOLD u1)
(define-constant MAXIMUM_GOVERNANCE_WEIGHT u1000000) ;; Maximum allowed governance weight
(define-constant MAXIMUM_FUNDING_AMOUNT u100000000)  ;; Maximum funding amount per proposal

;; DYNAMIC STATE VARIABLES - System configuration that can change
(define-data-var next-available-proposal-identifier uint u1)
(define-data-var next-available-project-identifier uint u1)
(define-data-var current-total-treasury-balance uint u0)
(define-data-var minimum-required-voting-duration-blocks uint DEFAULT-MINIMUM-VOTING-PERIOD-IN-BLOCKS)
(define-data-var required-participation-quorum-percentage uint DEFAULT-REQUIRED-QUORUM-PERCENTAGE)
(define-data-var required-proposal-approval-percentage uint DEFAULT-REQUIRED-APPROVAL-PERCENTAGE)

;; DATA STRUCTURES - Organized storage for all system entities
;; Community member information and governance rights
(define-map dao-community-members principal 
  {
    individual-governance-weight: uint,
    membership-registration-block-height: uint,
    current-active-member-status: bool,
    total-number-of-proposals-created: uint,
    total-number-of-votes-cast: uint
  })

;; Comprehensive governance proposal tracking system
(define-map dao-governance-proposals uint
  {
    descriptive-proposal-title: (string-ascii 100),
    comprehensive-proposal-description: (string-ascii 500),
    original-proposal-creator-address: principal,
    requested-funding-amount-in-tokens: uint,
    designated-funding-recipient-address: principal,
    proposal-creation-block-height: uint,
    voting-period-deadline-block-height: uint,
    accumulated-positive-support-votes: uint,
    accumulated-negative-opposition-votes: uint,
    proposal-execution-completed-status: bool,
    proposal-category-classification: (string-ascii 20),
    total-weighted-voter-participation: uint
  })

;; Individual member vote records with comprehensive tracking
(define-map community-member-voting-records {proposal-identifier: uint, voting-member-address: principal} 
  {
    individual-vote-support-decision: bool,
    applied-vote-weight-value: uint,
    vote-casting-timestamp-block: uint,
    optional-vote-rationale-explanation: (optional (string-ascii 200))
  })

;; Hardware project registry and comprehensive management
(define-map registered-open-hardware-projects uint
  {
    descriptive-project-name: (string-ascii 100),
    detailed-project-description: (string-ascii 500),
    designated-project-maintainer-address: principal,
    cumulative-funding-received-amount: uint,
    current-project-active-status: bool,
    project-registration-block-height: uint,
    project-category-classification: (string-ascii 50),
    completed-project-milestone-count: uint
  })

;; Project funding transaction history for complete transparency
(define-map hardware-project-funding-transaction-history {project-identifier: uint, funding-round-number: uint}
  {
    individual-funding-amount: uint,
    funding-transaction-block-height: uint,
    source-governance-proposal-identifier: uint,
    milestone-achievement-description: (string-ascii 200)
  })

;; INPUT VALIDATION FUNCTIONS - Data integrity checks
(define-private (validate-principal-input (target-principal principal))
  (and (not (is-eq target-principal 'SP000000000000000000002Q6VF78))
       (not (is-eq target-principal 'ST000000000000000000002AMW42H))))

(define-private (validate-governance-weight (weight-value uint))
  (and (> weight-value u0) 
       (<= weight-value MAXIMUM_GOVERNANCE_WEIGHT)))

(define-private (validate-funding-amount (amount uint))
  (<= amount MAXIMUM_FUNDING_AMOUNT))

(define-private (validate-string-input (input-string (string-ascii 100)))
  (and (> (len input-string) u0) 
       (<= (len input-string) u100)))

(define-private (validate-description-input (input-description (string-ascii 500)))
  (and (> (len input-description) u0) 
       (<= (len input-description) u500)))

(define-private (validate-category-input (input-category (string-ascii 20)))
  (and (> (len input-category) u0) 
       (<= (len input-category) u20)))

;; NEW: Validation function for vote rationale
(define-private (validate-vote-rationale-input (rationale-input (optional (string-ascii 200))))
  (match rationale-input
    provided-rationale (and (> (len provided-rationale) u0) (<= (len provided-rationale) u200))
    true)) ;; If none provided, it's valid

;; READ-ONLY QUERY FUNCTIONS - Information retrieval interface
(define-read-only (retrieve-community-member-complete-details (target-member-address principal))
  (map-get? dao-community-members target-member-address))

(define-read-only (retrieve-governance-proposal-complete-details (target-proposal-identifier uint))
  (map-get? dao-governance-proposals target-proposal-identifier))

(define-read-only (retrieve-member-specific-vote-record (target-proposal-identifier uint) (target-member-address principal))
  (map-get? community-member-voting-records {proposal-identifier: target-proposal-identifier, voting-member-address: target-member-address}))

(define-read-only (get-current-dao-treasury-balance)
  (var-get current-total-treasury-balance))

(define-read-only (get-next-available-proposal-identifier)
  (var-get next-available-proposal-identifier))

(define-read-only (get-current-dao-governance-configuration-parameters)
  {
    minimum-voting-duration-requirement: (var-get minimum-required-voting-duration-blocks),
    required-participation-quorum-threshold: (var-get required-participation-quorum-percentage),
    required-approval-percentage-threshold: (var-get required-proposal-approval-percentage)
  })

(define-read-only (retrieve-hardware-project-complete-details (target-project-identifier uint))
  (map-get? registered-open-hardware-projects target-project-identifier))

(define-read-only (verify-member-current-active-status (target-member-address principal))
  (match (map-get? dao-community-members target-member-address)
    retrieved-member-data (get current-active-member-status retrieved-member-data)
    false))

(define-read-only (get-member-current-governance-weight (target-member-address principal))
  (match (map-get? dao-community-members target-member-address)
    retrieved-member-data (get individual-governance-weight retrieved-member-data)
    u0))

(define-read-only (verify-if-member-has-already-voted (target-proposal-identifier uint) (target-member-address principal))
  (is-some (map-get? community-member-voting-records {proposal-identifier: target-proposal-identifier, voting-member-address: target-member-address})))

(define-read-only (calculate-proposal-total-accumulated-votes (target-proposal-identifier uint))
  (match (map-get? dao-governance-proposals target-proposal-identifier)
    retrieved-proposal-data (+ (get accumulated-positive-support-votes retrieved-proposal-data) (get accumulated-negative-opposition-votes retrieved-proposal-data))
    u0))

(define-read-only (evaluate-proposal-final-success-status (target-proposal-identifier uint))
  (match (map-get? dao-governance-proposals target-proposal-identifier)
    retrieved-proposal-data 
      (let (
        (total-weighted-participation (get total-weighted-voter-participation retrieved-proposal-data))
        (positive-support-votes (get accumulated-positive-support-votes retrieved-proposal-data))
        (calculated-approval-rate (if (> total-weighted-participation u0) 
                                    (* (/ positive-support-votes total-weighted-participation) MAXIMUM-PERCENTAGE-THRESHOLD) 
                                    u0))
        (quorum-requirement-satisfied (>= total-weighted-participation (var-get required-participation-quorum-percentage)))
        (approval-threshold-satisfied (>= calculated-approval-rate (var-get required-proposal-approval-percentage)))
      )
      (and quorum-requirement-satisfied approval-threshold-satisfied))
    false))

(define-read-only (get-project-specific-funding-transaction-details (target-project-identifier uint) (target-funding-round-number uint))
  (map-get? hardware-project-funding-transaction-history {project-identifier: target-project-identifier, funding-round-number: target-funding-round-number}))

;; INTERNAL UTILITY FUNCTIONS - Private helper functions
(define-private (determine-voting-period-expiration-status (target-proposal-identifier uint))
  (match (map-get? dao-governance-proposals target-proposal-identifier)
    retrieved-proposal-data (>= stacks-block-height (get voting-period-deadline-block-height retrieved-proposal-data))
    true))

(define-private (validate-proposal-category-classification (provided-category-name (string-ascii 20)))
  (or (is-eq provided-category-name "hardware-funding") 
      (is-eq provided-category-name "governance-change") 
      (is-eq provided-category-name "membership-update")))

(define-private (calculate-weighted-vote-impact-distribution (individual-vote-weight uint) (support-decision-boolean bool))
  (if support-decision-boolean
    {positive-support-increase: individual-vote-weight, negative-opposition-increase: u0}
    {positive-support-increase: u0, negative-opposition-increase: individual-vote-weight}))

;; MEMBERSHIP MANAGEMENT FUNCTIONS - Community building interface
(define-public (register-new-dao-community-member (initial-governance-weight-value uint))
  (let (
    (existing-member-verification (retrieve-community-member-complete-details tx-sender))
  )
  (asserts! (validate-governance-weight initial-governance-weight-value) ERROR-INVALID-AMOUNT-PROVIDED)
  (asserts! (is-none existing-member-verification) ERROR-MEMBER-ALREADY-EXISTS)
  
  (ok (map-set dao-community-members tx-sender
    {
      individual-governance-weight: initial-governance-weight-value,
      membership-registration-block-height: stacks-block-height,
      current-active-member-status: true,
      total-number-of-proposals-created: u0,
      total-number-of-votes-cast: u0
    }))))

(define-public (administrative-update-member-governance-weight (target-member-address principal) (new-governance-weight-value uint))
  (let (
    (validated-principal (validate-principal-input target-member-address))
    (validated-weight (validate-governance-weight new-governance-weight-value))
    (retrieved-member-information (unwrap! (retrieve-community-member-complete-details target-member-address) ERROR-COMMUNITY-MEMBER-NOT-FOUND))
  )
  (asserts! (is-eq tx-sender ORIGINAL-CONTRACT-DEPLOYER) ERROR-UNAUTHORIZED-ACCESS)
  (asserts! validated-principal ERROR-INVALID-INPUT-DATA)
  (asserts! validated-weight ERROR-INVALID-AMOUNT-PROVIDED)
  
  (map-set dao-community-members target-member-address
    (merge retrieved-member-information {individual-governance-weight: new-governance-weight-value}))
  (ok true)))

(define-public (administrative-deactivate-community-member (target-member-address principal))
  (let (
    (validated-principal (validate-principal-input target-member-address))
    (retrieved-member-information (unwrap! (retrieve-community-member-complete-details target-member-address) ERROR-COMMUNITY-MEMBER-NOT-FOUND))
  )
  (asserts! (is-eq tx-sender ORIGINAL-CONTRACT-DEPLOYER) ERROR-UNAUTHORIZED-ACCESS)
  (asserts! validated-principal ERROR-INVALID-INPUT-DATA)
  
  (map-set dao-community-members target-member-address
    (merge retrieved-member-information {current-active-member-status: false}))
  (ok true)))

;; PROPOSAL CREATION AND MANAGEMENT - Governance workflow functions
(define-public (submit-new-dao-governance-proposal 
  (descriptive-proposal-title (string-ascii 100))
  (comprehensive-proposal-description (string-ascii 500)) 
  (requested-funding-amount-tokens uint)
  (designated-recipient-address principal)
  (voting-period-duration-blocks uint)
  (proposal-category-classification (string-ascii 20)))
  (let (
    (new-proposal-identifier (var-get next-available-proposal-identifier))
    (submitter-member-information (unwrap! (retrieve-community-member-complete-details tx-sender) ERROR-COMMUNITY-MEMBER-NOT-FOUND))
    (validated-title (validate-string-input descriptive-proposal-title))
    (validated-description (validate-description-input comprehensive-proposal-description))
    (validated-funding (validate-funding-amount requested-funding-amount-tokens))
    (validated-recipient (validate-principal-input designated-recipient-address))
    (validated-category (validate-category-input proposal-category-classification))
  )
  (asserts! (get current-active-member-status submitter-member-information) ERROR-COMMUNITY-MEMBER-NOT-FOUND)
  (asserts! validated-title ERROR-INVALID-INPUT-DATA)
  (asserts! validated-description ERROR-INVALID-INPUT-DATA)
  (asserts! validated-funding ERROR-INVALID-AMOUNT-PROVIDED)
  (asserts! validated-recipient ERROR-INVALID-INPUT-DATA)
  (asserts! validated-category ERROR-INVALID-INPUT-DATA)
  (asserts! (>= voting-period-duration-blocks (var-get minimum-required-voting-duration-blocks)) ERROR-INVALID-DURATION-SPECIFIED)
  (asserts! (validate-proposal-category-classification proposal-category-classification) ERROR-INVALID-PROPOSAL-TYPE)
  
  (map-set dao-governance-proposals new-proposal-identifier
    {
      descriptive-proposal-title: descriptive-proposal-title,
      comprehensive-proposal-description: comprehensive-proposal-description,
      original-proposal-creator-address: tx-sender,
      requested-funding-amount-in-tokens: requested-funding-amount-tokens,
      designated-funding-recipient-address: designated-recipient-address,
      proposal-creation-block-height: stacks-block-height,
      voting-period-deadline-block-height: (+ stacks-block-height voting-period-duration-blocks),
      accumulated-positive-support-votes: u0,
      accumulated-negative-opposition-votes: u0,
      proposal-execution-completed-status: false,
      proposal-category-classification: proposal-category-classification,
      total-weighted-voter-participation: u0
    })
  
  ;; Update member proposal creation statistics
  (map-set dao-community-members tx-sender
    (merge submitter-member-information 
      {total-number-of-proposals-created: (+ (get total-number-of-proposals-created submitter-member-information) u1)}))
  
  (var-set next-available-proposal-identifier (+ new-proposal-identifier u1))
  (ok new-proposal-identifier)))

;; VOTING SYSTEM FUNCTIONS - Democratic decision making interface
(define-public (cast-weighted-governance-vote (target-proposal-identifier uint) (support-decision-boolean bool) (optional-vote-rationale (optional (string-ascii 200))))
  (let (
    (retrieved-proposal-information (unwrap! (retrieve-governance-proposal-complete-details target-proposal-identifier) ERROR-GOVERNANCE-PROPOSAL-DOES-NOT-EXIST))
    (voter-member-information (unwrap! (retrieve-community-member-complete-details tx-sender) ERROR-COMMUNITY-MEMBER-NOT-FOUND))
    (voter-governance-weight (get individual-governance-weight voter-member-information))
    (existing-vote-verification (retrieve-member-specific-vote-record target-proposal-identifier tx-sender))
    (calculated-vote-impact (calculate-weighted-vote-impact-distribution voter-governance-weight support-decision-boolean))
    (validated-rationale (validate-vote-rationale-input optional-vote-rationale))
  )
  (asserts! (get current-active-member-status voter-member-information) ERROR-COMMUNITY-MEMBER-NOT-FOUND)
  (asserts! (not (determine-voting-period-expiration-status target-proposal-identifier)) ERROR-VOTING-PERIOD-HAS-EXPIRED)
  (asserts! (is-none existing-vote-verification) ERROR-DUPLICATE-VOTE-ATTEMPT)
  (asserts! validated-rationale ERROR-INVALID-INPUT-DATA)
  
  ;; Record individual member vote with complete details
  (map-set community-member-voting-records {proposal-identifier: target-proposal-identifier, voting-member-address: tx-sender}
    {
      individual-vote-support-decision: support-decision-boolean,
      applied-vote-weight-value: voter-governance-weight,
      vote-casting-timestamp-block: stacks-block-height,
      optional-vote-rationale-explanation: optional-vote-rationale
    })
  
  ;; Update proposal vote accumulation tallies
  (map-set dao-governance-proposals target-proposal-identifier
    (merge retrieved-proposal-information
      {
        accumulated-positive-support-votes: (+ (get accumulated-positive-support-votes retrieved-proposal-information) 
                                              (get positive-support-increase calculated-vote-impact)),
        accumulated-negative-opposition-votes: (+ (get accumulated-negative-opposition-votes retrieved-proposal-information) 
                                                 (get negative-opposition-increase calculated-vote-impact)),
        total-weighted-voter-participation: (+ (get total-weighted-voter-participation retrieved-proposal-information) voter-governance-weight)
      }))
  
  ;; Update member voting activity statistics
  (map-set dao-community-members tx-sender
    (merge voter-member-information 
      {total-number-of-votes-cast: (+ (get total-number-of-votes-cast voter-member-information) u1)}))
  
  (ok true)))

;; PROPOSAL EXECUTION FUNCTIONS - Implementation of approved decisions
(define-public (execute-approved-governance-proposal (target-proposal-identifier uint))
  (let (
    (retrieved-proposal-information (unwrap! (retrieve-governance-proposal-complete-details target-proposal-identifier) ERROR-GOVERNANCE-PROPOSAL-DOES-NOT-EXIST))
  )
  (asserts! (determine-voting-period-expiration-status target-proposal-identifier) ERROR-VOTING-STILL-IN-PROGRESS)
  (asserts! (not (get proposal-execution-completed-status retrieved-proposal-information)) ERROR-PROPOSAL-ALREADY-EXECUTED)
  (asserts! (evaluate-proposal-final-success-status target-proposal-identifier) ERROR-QUORUM-REQUIREMENTS-NOT-MET)
  
  ;; Mark proposal as successfully executed
  (map-set dao-governance-proposals target-proposal-identifier
    (merge retrieved-proposal-information {proposal-execution-completed-status: true}))
  
  ;; Execute appropriate action based on proposal category
  (if (is-eq (get proposal-category-classification retrieved-proposal-information) "hardware-funding")
    (execute-hardware-project-funding-distribution 
      (get requested-funding-amount-in-tokens retrieved-proposal-information) 
      (get designated-funding-recipient-address retrieved-proposal-information)
      target-proposal-identifier)
    (ok true))))

(define-private (execute-hardware-project-funding-distribution (funding-amount-tokens uint) (recipient-address principal) (source-proposal-identifier uint))
  (let (
    (current-treasury-balance (var-get current-total-treasury-balance))
  )
  (asserts! (>= current-treasury-balance funding-amount-tokens) ERROR-INSUFFICIENT-TREASURY-BALANCE)
  (var-set current-total-treasury-balance (- current-treasury-balance funding-amount-tokens))
  ;; Note: In production deployment, this would integrate with actual token transfer mechanisms
  (ok true)))

;; TREASURY MANAGEMENT FUNCTIONS - Financial operations interface
(define-public (contribute-tokens-to-dao-treasury (contribution-amount-tokens uint))
  (begin
    (asserts! (validate-funding-amount contribution-amount-tokens) ERROR-INVALID-AMOUNT-PROVIDED)
    (asserts! (> contribution-amount-tokens u0) ERROR-INVALID-AMOUNT-PROVIDED)
    (var-set current-total-treasury-balance (+ (var-get current-total-treasury-balance) contribution-amount-tokens))
    (ok true)))

;; HARDWARE PROJECT REGISTRY - Project tracking and management
(define-public (register-new-open-hardware-project 
  (descriptive-project-name (string-ascii 100))
  (detailed-project-description (string-ascii 500))
  (project-category-classification (string-ascii 50)))
  (let (
    (new-project-identifier (var-get next-available-project-identifier))
    (registrant-member-information (unwrap! (retrieve-community-member-complete-details tx-sender) ERROR-COMMUNITY-MEMBER-NOT-FOUND))
    (validated-name (validate-string-input descriptive-project-name))
    (validated-description (validate-description-input detailed-project-description))
    (validated-category (and (> (len project-category-classification) u0) (<= (len project-category-classification) u50)))
  )
  (asserts! (get current-active-member-status registrant-member-information) ERROR-COMMUNITY-MEMBER-NOT-FOUND)
  (asserts! validated-name ERROR-INVALID-INPUT-DATA)
  (asserts! validated-description ERROR-INVALID-INPUT-DATA)
  (asserts! validated-category ERROR-INVALID-INPUT-DATA)
  
  (map-set registered-open-hardware-projects new-project-identifier
    {
      descriptive-project-name: descriptive-project-name,
      detailed-project-description: detailed-project-description,
      designated-project-maintainer-address: tx-sender,
      cumulative-funding-received-amount: u0,
      current-project-active-status: true,
      project-registration-block-height: stacks-block-height,
      project-category-classification: project-category-classification,
      completed-project-milestone-count: u0
    })
  
  (var-set next-available-project-identifier (+ new-project-identifier u1))
  (ok new-project-identifier)))

(define-public (update-hardware-project-milestone-achievement (target-project-identifier uint) (milestone-achievement-description (string-ascii 200)))
  (let (
    (retrieved-project-information (unwrap! (retrieve-hardware-project-complete-details target-project-identifier) ERROR-HARDWARE-PROJECT-DOES-NOT-EXIST))
    (validated-description (and (> (len milestone-achievement-description) u0) (<= (len milestone-achievement-description) u200)))
  )
  (asserts! validated-description ERROR-INVALID-INPUT-DATA)
  (asserts! (is-eq tx-sender (get designated-project-maintainer-address retrieved-project-information)) ERROR-UNAUTHORIZED-ACCESS)
  
  (map-set registered-open-hardware-projects target-project-identifier
    (merge retrieved-project-information 
      {completed-project-milestone-count: (+ (get completed-project-milestone-count retrieved-project-information) u1)}))
  (ok true)))

;; GOVERNANCE PARAMETER MANAGEMENT - System configuration functions
(define-public (administrative-update-participation-quorum-requirement (new-quorum-percentage-threshold uint))
  (begin
    (asserts! (is-eq tx-sender ORIGINAL-CONTRACT-DEPLOYER) ERROR-UNAUTHORIZED-ACCESS)
    (asserts! (and (>= new-quorum-percentage-threshold MINIMUM-PERCENTAGE-THRESHOLD) 
                   (<= new-quorum-percentage-threshold MAXIMUM-PERCENTAGE-THRESHOLD)) 
              ERROR-INVALID-AMOUNT-PROVIDED)
    (var-set required-participation-quorum-percentage new-quorum-percentage-threshold)
    (ok true)))

(define-public (administrative-update-proposal-approval-threshold (new-approval-percentage-threshold uint))
  (begin
    (asserts! (is-eq tx-sender ORIGINAL-CONTRACT-DEPLOYER) ERROR-UNAUTHORIZED-ACCESS)
    (asserts! (and (>= new-approval-percentage-threshold MINIMUM-PERCENTAGE-THRESHOLD) 
                   (<= new-approval-percentage-threshold MAXIMUM-PERCENTAGE-THRESHOLD)) 
              ERROR-INVALID-AMOUNT-PROVIDED)
    (var-set required-proposal-approval-percentage new-approval-percentage-threshold)
    (ok true)))

(define-public (administrative-update-minimum-voting-duration-requirement (new-minimum-duration-blocks uint))
  (begin
    (asserts! (is-eq tx-sender ORIGINAL-CONTRACT-DEPLOYER) ERROR-UNAUTHORIZED-ACCESS)
    (asserts! (>= new-minimum-duration-blocks MINIMUM-PERCENTAGE-THRESHOLD) ERROR-INVALID-AMOUNT-PROVIDED)
    (var-set minimum-required-voting-duration-blocks new-minimum-duration-blocks)
    (ok true)))