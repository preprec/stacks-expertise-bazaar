;; Blockchain Expertise Bazaar 
;; This smart contract facilitates the exchange of expertise units between individuals in a secure, trustless environment powered by Stacks blockchain technology.

;; ========================================
;; Error Code Definitions
;; ========================================
(define-constant admin-only-error (err u200))
(define-constant inadequate-resources-error (err u201))
(define-constant invalid-expertise-error (err u202))
(define-constant invalid-compensation-error (err u203))
(define-constant global-capacity-reached-error (err u204))
(define-constant operation-forbidden-error (err u205))
(define-constant fee-limit-error (err u212))
(define-constant minimal-expertise-error (err u213))
(define-constant capacity-constraint-error (err u214))
(define-constant rating-range-error (err u215))
(define-constant deposit-minimum-error (err u210))
(define-constant expertise-ceiling-error (err u211))

;; ========================================
;; Contract Administrator
;; ========================================
(define-constant protocol-administrator tx-sender)

;; ========================================
;; Protocol Configuration Parameters
;; ========================================
;; Core operational parameters that govern the marketplace dynamics
(define-data-var expertise-compensation-rate uint u10) ;; Base rate for expertise units (in microstacks)
(define-data-var expertise-ceiling-per-participant uint u100) ;; Maximum expertise units a participant can offer
(define-data-var protocol-commission-percentage uint u10) ;; Protocol usage fee (percentage basis points)
(define-data-var aggregate-available-expertise uint u0) ;; Total expertise units currently available for exchange
(define-data-var ecosystem-capacity-threshold uint u1000) ;; Maximum allowed expertise units in the ecosystem

;; ========================================
;; Data Storage Structures
;; ========================================

;; Participant expertise balances and financial records
(define-map participant-expertise-holdings principal uint) ;; Expertise units held by each participant
(define-map participant-financial-balance principal uint) ;; Financial balance of each participant
(define-map available-expertise-offerings {participant: principal} {expertise-units: uint, compensation-rate: uint})

;; Quality assurance and reputation management
(define-map expertise-quality-assessments {expert: principal, assessor: principal} uint)
(define-map expert-assessment-count principal uint)
(define-map expert-assessment-aggregate principal uint)

;; Proposal management system
(define-map expertise-exchange-proposals
  {proposal-identifier: uint}
  {
    seeker: principal,
    expert: principal,
    expertise-units: uint,
    compensation-rate: uint,
    proposal-status: uint, ;; 0=pending, 1=accepted, 2=rejected, 3=completed
    timestamp: uint
  }
)
(define-data-var proposal-sequence-counter uint u1)

;; ========================================
;; Private Utility Functions
;; ========================================

;; Calculate the protocol commission for a transaction
(define-private (determine-protocol-commission (transaction-value uint))
  (/ (* transaction-value (var-get protocol-commission-percentage)) u100))

;; Update the ecosystem's available expertise capacity
(define-private (adjust-ecosystem-capacity (adjustment-value int))
  (let (
    (current-availability (var-get aggregate-available-expertise))
    (new-availability (if (< adjustment-value 0)
                     (if (>= current-availability (to-uint (- 0 adjustment-value)))
                         (- current-availability (to-uint (- 0 adjustment-value)))
                         u0)
                     (+ current-availability (to-uint adjustment-value))))
  )
    (asserts! (<= new-availability (var-get ecosystem-capacity-threshold)) global-capacity-reached-error)
    (var-set aggregate-available-expertise new-availability)
    (ok true)))

;; ========================================
;; Participant Registration & Management
;; ========================================

;; Register new expertise units to participant's account
(define-public (register-expertise-capacity (units uint))
  (let (
    (existing-capacity (default-to u0 (map-get? participant-expertise-holdings tx-sender)))
    (maximum-allowed (var-get expertise-ceiling-per-participant))
    (updated-capacity (+ existing-capacity units))
  )
    (asserts! (> units u0) invalid-expertise-error) ;; Ensure units are greater than 0
    (asserts! (<= updated-capacity maximum-allowed) expertise-ceiling-error) ;; Enforce capacity ceiling
    (map-set participant-expertise-holdings tx-sender updated-capacity)
    (ok updated-capacity)))

;; Add financial resources to participant's account
(define-public (deposit-financial-resources (amount uint))
  (let (
    (depositor tx-sender)
    (current-resources (default-to u0 (map-get? participant-financial-balance depositor)))
    (updated-resources (+ current-resources amount))
  )
    (asserts! (> amount u0) deposit-minimum-error) ;; Ensure deposit amount is greater than 0
    (try! (stx-transfer? amount depositor (as-contract tx-sender)))
    (map-set participant-financial-balance depositor updated-resources)
    (ok updated-resources)))

;; ========================================
;; Marketplace Functionality
;; ========================================

;; Offer expertise units to the marketplace
(define-public (publish-expertise-offering (units uint) (rate uint))
  (let (
    (current-holdings (default-to u0 (map-get? participant-expertise-holdings tx-sender)))
    (current-offering (get expertise-units (default-to {expertise-units: u0, compensation-rate: u0} 
                        (map-get? available-expertise-offerings {participant: tx-sender}))))
    (updated-offering (+ units current-offering))
  )
    (asserts! (> units u0) invalid-expertise-error) ;; Ensure units are greater than 0
    (asserts! (> rate u0) invalid-compensation-error) ;; Ensure rate is greater than 0
    (asserts! (>= current-holdings updated-offering) inadequate-resources-error) ;; Validate sufficient holdings
    (try! (adjust-ecosystem-capacity (to-int units))) ;; Update ecosystem capacity
    (map-set available-expertise-offerings {participant: tx-sender} 
            {expertise-units: updated-offering, compensation-rate: rate})
    (ok true)))

;; Remove expertise units from the marketplace
(define-public (withdraw-expertise-offering (units uint))
  (let (
    (current-offering (get expertise-units (default-to {expertise-units: u0, compensation-rate: u0} 
                       (map-get? available-expertise-offerings {participant: tx-sender}))))
  )
    (asserts! (>= current-offering units) inadequate-resources-error) ;; Validate sufficient offerings
    (try! (adjust-ecosystem-capacity (to-int (- units)))) ;; Update ecosystem capacity
    (map-set available-expertise-offerings {participant: tx-sender} 
             {expertise-units: (- current-offering units), 
              compensation-rate: (get compensation-rate (default-to {expertise-units: u0, compensation-rate: u0} 
                                  (map-get? available-expertise-offerings {participant: tx-sender})))})
    (ok true)))

;; ========================================
;; Direct Exchange Mechanism
;; ========================================

;; Execute an expertise exchange between participants
(define-public (acquire-expertise (provider principal) (units uint))
  (let (
    (offering-details (default-to {expertise-units: u0, compensation-rate: u0} 
                      (map-get? available-expertise-offerings {participant: provider})))
    (transaction-value (* units (get compensation-rate offering-details)))
    (protocol-fee (determine-protocol-commission transaction-value))
    (total-cost (+ transaction-value protocol-fee))
    (provider-holdings (default-to u0 (map-get? participant-expertise-holdings provider)))
    (acquirer-balance (default-to u0 (map-get? participant-financial-balance tx-sender)))
    (provider-balance (default-to u0 (map-get? participant-financial-balance provider)))
  )
    (asserts! (not (is-eq tx-sender provider)) operation-forbidden-error) ;; Prevent self-transactions
    (asserts! (> units u0) invalid-expertise-error) ;; Ensure units are greater than 0
    (asserts! (>= (get expertise-units offering-details) units) inadequate-resources-error) ;; Validate offering
    (asserts! (>= provider-holdings units) inadequate-resources-error) ;; Validate provider holdings
    (asserts! (>= acquirer-balance total-cost) inadequate-resources-error) ;; Validate acquirer balance

    ;; Update provider's expertise holdings and available offerings
    (map-set participant-expertise-holdings provider (- provider-holdings units))
    (map-set available-expertise-offerings {participant: provider} 
             {expertise-units: (- (get expertise-units offering-details) units), 
              compensation-rate: (get compensation-rate offering-details)})

    ;; Update acquirer's financial balance and expertise holdings
    (map-set participant-financial-balance tx-sender (- acquirer-balance total-cost))
    (map-set participant-expertise-holdings tx-sender 
             (+ (default-to u0 (map-get? participant-expertise-holdings tx-sender)) units))

    ;; Update provider's financial balance
    (map-set participant-financial-balance provider (+ provider-balance transaction-value))

    ;; Allocate protocol fee to administrator
    (map-set participant-financial-balance protocol-administrator 
             (+ (default-to u0 (map-get? participant-financial-balance protocol-administrator)) protocol-fee))

    (ok true)))

;; ========================================
;; Protocol Configuration Management
;; ========================================

;; Update protocol operational parameters
;; Allows protocol administrator to adjust marketplace dynamics
;; @param new-compensation-rate: updated base rate for expertise units
;; @param new-expertise-ceiling: updated maximum expertise units per participant
;; @param new-commission-percentage: updated protocol usage fee
;; @param new-capacity-threshold: updated ecosystem capacity limit
(define-public (reconfigure-protocol-parameters 
                (new-compensation-rate uint) 
                (new-expertise-ceiling uint) 
                (new-commission-percentage uint) 
                (new-capacity-threshold uint))
  (begin
    (asserts! (is-eq tx-sender protocol-administrator) admin-only-error) ;; Admin authorization check
    (asserts! (<= new-commission-percentage u100) fee-limit-error) ;; Validate reasonable fee percentage
    (asserts! (> new-compensation-rate u0) invalid-compensation-error) ;; Ensure positive compensation rate
    (asserts! (> new-expertise-ceiling u0) minimal-expertise-error) ;; Ensure positive expertise ceiling
    (asserts! (>= new-capacity-threshold (var-get aggregate-available-expertise)) capacity-constraint-error)

    ;; Update protocol parameters
    (var-set expertise-compensation-rate new-compensation-rate)
    (var-set expertise-ceiling-per-participant new-expertise-ceiling)
    (var-set protocol-commission-percentage new-commission-percentage)
    (var-set ecosystem-capacity-threshold new-capacity-threshold)

    (ok true)))

;; ========================================
;; Quality Assurance System
;; ========================================

;; Evaluate expertise quality after exchange
;; Allows participants to rate experts after receiving expertise
;; @param expert: the principal of the expert being evaluated
;; @param quality-score: the evaluation score (1-5) given to the expert
(define-public (evaluate-expertise-quality (expert principal) (quality-score uint))
  (let (
    (evaluator tx-sender)
    (existing-evaluation (default-to u0 (map-get? expertise-quality-assessments {expert: expert, assessor: evaluator})))
    (evaluation-count (default-to u0 (map-get? expert-assessment-count expert)))
    (evaluation-total (default-to u0 (map-get? expert-assessment-aggregate expert)))
    (updated-count (if (is-eq existing-evaluation u0) (+ evaluation-count u1) evaluation-count))
    (updated-total (+ (- evaluation-total existing-evaluation) quality-score))
  )
    (asserts! (not (is-eq evaluator expert)) operation-forbidden-error) ;; Prevent self-evaluation
    (asserts! (and (>= quality-score u1) (<= quality-score u5)) rating-range-error) ;; Validate score range

    ;; Update evaluation records
    (map-set expertise-quality-assessments {expert: expert, assessor: evaluator} quality-score)
    (map-set expert-assessment-count expert updated-count)
    (map-set expert-assessment-aggregate expert updated-total)

    (ok true)))

;; ========================================
;; Proposal-Based Exchange System
;; ========================================

;; Initiate an expertise exchange proposal
;; Creates a formal request for expertise acquisition
;; @param expert: principal of the expertise provider
;; @param units: number of expertise units requested
;; @param proposed-rate: compensation rate offered for the exchange
(define-public (initiate-expertise-proposal (expert principal) (units uint) (proposed-rate uint))
  (let (
    (proposer tx-sender)
    (proposal-id (var-get proposal-sequence-counter))
    (offering-details (default-to {expertise-units: u0, compensation-rate: u0} 
                       (map-get? available-expertise-offerings {participant: expert})))
    (transaction-value (* units proposed-rate))
    (protocol-fee (determine-protocol-commission transaction-value))
    (total-cost (+ transaction-value protocol-fee))
    (proposer-balance (default-to u0 (map-get? participant-financial-balance proposer)))
  )
    (asserts! (not (is-eq proposer expert)) operation-forbidden-error) ;; Prevent self-proposals
    (asserts! (> units u0) invalid-expertise-error) ;; Ensure units are greater than 0
    (asserts! (>= (get expertise-units offering-details) units) inadequate-resources-error) ;; Validate offering
    (asserts! (> proposed-rate u0) invalid-compensation-error) ;; Ensure rate is greater than 0
    (asserts! (>= proposer-balance total-cost) inadequate-resources-error) ;; Validate proposer balance

    ;; Create proposal record
    (map-set expertise-exchange-proposals
      {proposal-identifier: proposal-id}
      {
        seeker: proposer,
        expert: expert,
        expertise-units: units,
        compensation-rate: proposed-rate,
        proposal-status: u0, ;; pending status
        timestamp: block-height
      }
    )

    ;; Reserve financial resources for the proposal
    (map-set participant-financial-balance proposer (- proposer-balance total-cost))

    ;; Increment proposal identifier counter
    (var-set proposal-sequence-counter (+ proposal-id u1))

    (ok proposal-id)))

;; ========================================
;; Response Handlers for Proposals
;; ========================================

;; Accept an expertise exchange proposal
;; Allows experts to accept pending proposals
;; @param proposal-id: the identifier of the proposal to accept
(define-public (accept-expertise-proposal (proposal-id uint))
  (let (
    (proposal-details (default-to 
                        {seeker: tx-sender, expert: tx-sender, expertise-units: u0, 
                         compensation-rate: u0, proposal-status: u0, timestamp: u0} 
                        (map-get? expertise-exchange-proposals {proposal-identifier: proposal-id})))
    (expert-principal (get expert proposal-details))
    (seeker-principal (get seeker proposal-details))
    (request-units (get expertise-units proposal-details))
    (expert-holdings (default-to u0 (map-get? participant-expertise-holdings expert-principal)))
    (offering-details (default-to {expertise-units: u0, compensation-rate: u0} 
                      (map-get? available-expertise-offerings {participant: expert-principal})))
  )
    (asserts! (is-eq tx-sender expert-principal) operation-forbidden-error) ;; Verify accepting party
    (asserts! (is-eq (get proposal-status proposal-details) u0) operation-forbidden-error) ;; Verify pending status
    (asserts! (>= expert-holdings request-units) inadequate-resources-error) ;; Verify sufficient holdings
    (asserts! (>= (get expertise-units offering-details) request-units) inadequate-resources-error) ;; Verify offering

    ;; Process the exchange
    (map-set participant-expertise-holdings expert-principal (- expert-holdings request-units))
    (map-set participant-expertise-holdings seeker-principal 
             (+ (default-to u0 (map-get? participant-expertise-holdings seeker-principal)) request-units))

    ;; Update expert's available offerings
    (map-set available-expertise-offerings {participant: expert-principal} 
             {expertise-units: (- (get expertise-units offering-details) request-units), 
              compensation-rate: (get compensation-rate offering-details)})

    ;; Transfer compensation to expert
    (let (
      (transaction-value (* request-units (get compensation-rate proposal-details)))
      (protocol-fee (determine-protocol-commission transaction-value))
      (expert-balance (default-to u0 (map-get? participant-financial-balance expert-principal)))
    )
      (map-set participant-financial-balance expert-principal (+ expert-balance transaction-value))

      ;; Allocate protocol fee to administrator
      (map-set participant-financial-balance protocol-administrator 
               (+ (default-to u0 (map-get? participant-financial-balance protocol-administrator)) protocol-fee))
    )

    (ok true)))

;; Reject an expertise exchange proposal
;; Allows experts to decline pending proposals
;; @param proposal-id: the identifier of the proposal to reject
(define-public (reject-expertise-proposal (proposal-id uint))
  (let (
    (proposal-details (default-to 
                        {seeker: tx-sender, expert: tx-sender, expertise-units: u0, 
                         compensation-rate: u0, proposal-status: u0, timestamp: u0} 
                        (map-get? expertise-exchange-proposals {proposal-identifier: proposal-id})))
    (expert-principal (get expert proposal-details))
    (seeker-principal (get seeker proposal-details))
    (request-units (get expertise-units proposal-details))
  )
    (asserts! (is-eq tx-sender expert-principal) operation-forbidden-error) ;; Verify rejecting party
    (asserts! (is-eq (get proposal-status proposal-details) u0) operation-forbidden-error) ;; Verify pending status

    ;; Refund seeker's financial resources
    (let (
      (transaction-value (* request-units (get compensation-rate proposal-details)))
      (protocol-fee (determine-protocol-commission transaction-value))
      (total-cost (+ transaction-value protocol-fee))
      (seeker-balance (default-to u0 (map-get? participant-financial-balance seeker-principal)))
    )
      (map-set participant-financial-balance seeker-principal (+ seeker-balance total-cost))
    )

    (ok true)))

;; ========================================
;; Analytics and Reporting Functions
;; ========================================

;; Retrieve expert's average quality score
;; Returns the average quality assessment for an expert
;; @param expert: the principal of the expert to query
;; @return: the average quality score (0 if no ratings)
(define-read-only (get-expert-quality-score (expert principal))
  (let (
    (assessment-count (default-to u0 (map-get? expert-assessment-count expert)))
    (assessment-total (default-to u0 (map-get? expert-assessment-aggregate expert)))
  )
    (if (> assessment-count u0)
        (/ assessment-total assessment-count)
        u0)))

;; Retrieve participant's expertise balance
;; Returns the current expertise units held by a participant
;; @param participant: the principal of the participant to query
;; @return: the expertise units balance
(define-read-only (get-expertise-balance (participant principal))
  (default-to u0 (map-get? participant-expertise-holdings participant)))

;; Retrieve participant's financial balance
;; Returns the current financial resources held by a participant
;; @param participant: the principal of the participant to query
;; @return: the financial balance
(define-read-only (get-financial-balance (participant principal))
  (default-to u0 (map-get? participant-financial-balance participant)))


;; Retrieve protocol statistics
;; Returns current operational statistics for the protocol
;; @return: a tuple containing various protocol metrics
(define-read-only (get-protocol-statistics)
  {
    available-expertise: (var-get aggregate-available-expertise),
    capacity-threshold: (var-get ecosystem-capacity-threshold),
    base-compensation-rate: (var-get expertise-compensation-rate),
    commission-percentage: (var-get protocol-commission-percentage),
    proposal-count: (- (var-get proposal-sequence-counter) u1)
  })

