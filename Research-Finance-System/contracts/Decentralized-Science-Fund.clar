;; DECENTRALIZED RESEARCH FUNDING PROTOCOL (DRFP)
;; A comprehensive smart contract system for managing scientific research grants,
;; peer review processes, and automated fund distribution with transparent
;; governance and reputation-based reviewer management.

;; ERROR CODES - ACCESS CONTROL
(define-constant ERROR-UNAUTHORIZED-ACCESS (err u200))
(define-constant ERROR-INSUFFICIENT-PRIVILEGES (err u201))
(define-constant ERROR-REVIEWER-NOT-AUTHORIZED (err u202))

;; ERROR CODES - DATA VALIDATION
(define-constant ERROR-GRANT-NOT-FOUND (err u300))
(define-constant ERROR-INVALID-FUNDING-AMOUNT (err u301))
(define-constant ERROR-INVALID-REVIEW-SCORE (err u302))
(define-constant ERROR-GRANT-ALREADY-EXISTS (err u303))
(define-constant ERROR-REVIEW-ALREADY-SUBMITTED (err u304))
(define-constant ERROR-INVALID-INPUT-DATA (err u305))

;; ERROR CODES - BUSINESS LOGIC
(define-constant ERROR-APPLICATION-DEADLINE-EXCEEDED (err u400))
(define-constant ERROR-INSUFFICIENT-CONTRACT-BALANCE (err u401))
(define-constant ERROR-INVALID-GRANT-STATUS-TRANSITION (err u402))
(define-constant ERROR-GRANT-NOT-ELIGIBLE-FOR-DISTRIBUTION (err u403))
(define-constant ERROR-FUNDS-ALREADY-DISTRIBUTED (err u404))
(define-constant ERROR-MINIMUM-REVIEWS-NOT-REACHED (err u405))

;; APPLICATION STATUS CONSTANTS
(define-constant APPLICATION-STATUS-SUBMITTED u10)
(define-constant APPLICATION-STATUS-UNDER-PEER-REVIEW u20)
(define-constant APPLICATION-STATUS-FUNDING-APPROVED u30)
(define-constant APPLICATION-STATUS-FUNDING-REJECTED u40)
(define-constant APPLICATION-STATUS-FUNDS-DISTRIBUTED u50)

;; FINANCIAL CONSTRAINTS AND LIMITS
(define-constant MINIMUM-GRANT-REQUEST-AMOUNT u1000000)        ;; 1 STX minimum
(define-constant MAXIMUM-GRANT-REQUEST-AMOUNT u500000000000)   ;; 500,000 STX maximum
(define-constant PLATFORM-FEE-PERCENTAGE u2)                   ;; 2% platform fee

;; PEER REVIEW SYSTEM PARAMETERS
(define-constant MINIMUM-REVIEW-SCORE u0)
(define-constant MAXIMUM-REVIEW-SCORE u100)
(define-constant REQUIRED-APPROVAL-THRESHOLD u75)
(define-constant MINIMUM-REQUIRED-REVIEWS u3)
(define-constant MAXIMUM-REVIEW-PERIOD-BLOCKS u4320)           ;; ~30 days

;; GOVERNANCE AND REPUTATION SETTINGS
(define-constant PROTOCOL-ADMINISTRATOR tx-sender)
(define-constant INITIAL-REVIEWER-REPUTATION u50)
(define-constant MAXIMUM-REVIEWER-REPUTATION u100)

;; DATA MAPS - RESEARCH GRANT APPLICATIONS
(define-map research-grant-applications
  { application-identifier: uint }
  {
    principal-investigator: principal,
    research-project-title: (string-ascii 250),
    detailed-project-description: (string-ascii 1500),
    requested-funding-amount: uint,
    current-application-status: uint,
    block-height-at-submission: uint,
    application-deadline-block: uint,
    accumulated-review-scores: uint,
    total-reviews-received: uint,
    actual-distributed-amount: uint,
    platform-fee-collected: uint
  }
)

;; DATA MAPS - AUTHORIZED PEER REVIEWERS
(define-map authorized-peer-reviewers
  { reviewer-principal: principal }
  {
    active-reviewer-status: bool,
    completed-review-count: uint,
    current-reputation-score: uint,
    specialization-areas: (string-ascii 200),
    reviewer-since-block: uint
  }
)

;; DATA MAPS - SUBMITTED PEER REVIEWS
(define-map submitted-peer-reviews
  { application-identifier: uint, reviewing-principal: principal }
  {
    numerical-quality-score: uint,
    detailed-review-feedback: (string-ascii 750),
    review-submission-block: uint,
    reviewer-expertise-confidence: uint
  }
)

;; DATA VARIABLES - PROTOCOL STATE MANAGEMENT
(define-data-var total-treasury-balance uint u0)
(define-data-var cumulative-distributed-funds uint u0)
(define-data-var next-application-identifier uint u1000)
(define-data-var total-platform-fees-collected uint u0)

;; PRIVATE UTILITY FUNCTIONS - ACCESS CONTROL
(define-private (verify-administrator-privileges)
  (is-eq tx-sender PROTOCOL-ADMINISTRATOR)
)

(define-private (verify-reviewer-authorization (reviewer-address principal))
  (match (map-get? authorized-peer-reviewers { reviewer-principal: reviewer-address })
    reviewer-credentials (get active-reviewer-status reviewer-credentials)
    false
  )
)

;; PRIVATE UTILITY FUNCTIONS - DATA VALIDATION
(define-private (application-exists-in-registry (application-identifier-to-check uint))
  (is-some (map-get? research-grant-applications { application-identifier: application-identifier-to-check }))
)

(define-private (validate-application-identifier (application-identifier-input uint))
  (and (> application-identifier-input u0) (<= application-identifier-input u999999999))
)

(define-private (validate-principal-input (principal-address-input principal))
  (not (is-eq principal-address-input 'SP000000000000000000002Q6VF78))  ;; Not burn address
)

(define-private (validate-string-input (string-input (string-ascii 250)))
  (> (len string-input) u0)
)

(define-private (validate-long-string-input (long-string-input (string-ascii 1500)))
  (> (len long-string-input) u0)
)

(define-private (validate-medium-string-input (medium-string-input (string-ascii 750)))
  (> (len medium-string-input) u0)
)

(define-private (validate-expertise-string-input (expertise-string-input (string-ascii 200)))
  (> (len expertise-string-input) u0)
)

;; PRIVATE UTILITY FUNCTIONS - CALCULATIONS
(define-private (calculate-weighted-average-score 
  (total-accumulated-score uint) 
  (review-count uint))
  (if (> review-count u0)
    (/ total-accumulated-score review-count)
    u0
  )
)

(define-private (compute-platform-fee (funding-amount uint))
  (/ (* funding-amount PLATFORM-FEE-PERCENTAGE) u100)
)

(define-private (calculate-net-distribution-amount (gross-amount uint))
  (- gross-amount (compute-platform-fee gross-amount))
)

(define-private (update-reviewer-reputation-score 
  (current-reputation uint) 
  (performance-bonus uint))
  (let ((new-reputation (+ current-reputation performance-bonus)))
    (if (<= new-reputation MAXIMUM-REVIEWER-REPUTATION)
      new-reputation
      MAXIMUM-REVIEWER-REPUTATION
    )
  )
)

;; PRIVATE UTILITY FUNCTIONS - BUSINESS LOGIC
(define-private (has-application-deadline-passed (deadline-block-height uint))
  (> stacks-block-height deadline-block-height)
)

;; PUBLIC FUNCTIONS - TREASURY MANAGEMENT
(define-public (deposit-funds-to-treasury (deposit-amount uint))
  (begin
    (asserts! (verify-administrator-privileges) ERROR-UNAUTHORIZED-ACCESS)
    (asserts! (> deposit-amount u0) ERROR-INVALID-FUNDING-AMOUNT)
    
    (try! (stx-transfer? deposit-amount tx-sender (as-contract tx-sender)))
    (var-set total-treasury-balance (+ (var-get total-treasury-balance) deposit-amount))
    (ok deposit-amount)
  )
)

(define-public (emergency-treasury-withdrawal (withdrawal-amount uint))
  (let
    (
      (available-treasury-balance 
        (- (var-get total-treasury-balance) 
           (var-get cumulative-distributed-funds)))
    )
    (asserts! (verify-administrator-privileges) ERROR-UNAUTHORIZED-ACCESS)
    (asserts! (<= withdrawal-amount available-treasury-balance) ERROR-INSUFFICIENT-CONTRACT-BALANCE)
    
    (try! (as-contract (stx-transfer? withdrawal-amount tx-sender PROTOCOL-ADMINISTRATOR)))
    (var-set total-treasury-balance (- (var-get total-treasury-balance) withdrawal-amount))
    (ok withdrawal-amount)
  )
)

;; PUBLIC FUNCTIONS - REVIEWER MANAGEMENT
(define-public (manage-reviewer-authorization 
  (reviewer-address principal) 
  (authorization-status bool)
  (expertise-areas (string-ascii 200)))
  (let
    (
      (validated-reviewer-address reviewer-address)
      (validated-expertise-areas expertise-areas)
    )
    (asserts! (verify-administrator-privileges) ERROR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-principal-input validated-reviewer-address) ERROR-INVALID-INPUT-DATA)
    (asserts! (validate-expertise-string-input validated-expertise-areas) ERROR-INVALID-INPUT-DATA)
    
    (match (map-get? authorized-peer-reviewers { reviewer-principal: validated-reviewer-address })
      existing-reviewer-data
        (begin
          (map-set authorized-peer-reviewers 
            { reviewer-principal: validated-reviewer-address }
            (merge existing-reviewer-data 
              { 
                active-reviewer-status: authorization-status,
                specialization-areas: validated-expertise-areas
              }))
          (ok "reviewer-credentials-updated")
        )
      (begin
        (map-set authorized-peer-reviewers 
          { reviewer-principal: validated-reviewer-address }
          {
            active-reviewer-status: authorization-status,
            completed-review-count: u0,
            current-reputation-score: INITIAL-REVIEWER-REPUTATION,
            specialization-areas: validated-expertise-areas,
            reviewer-since-block: stacks-block-height
          })
        (ok "new-reviewer-registered")
      )
    )
  )
)

;; PUBLIC FUNCTIONS - GRANT APPLICATION SUBMISSION
(define-public (submit-research-grant-application 
  (project-title (string-ascii 250))
  (project-description (string-ascii 1500))
  (funding-request-amount uint)
  (review-deadline-in-blocks uint))
  (let 
    (
      (new-application-identifier (var-get next-application-identifier))
      (calculated-application-deadline-block (+ stacks-block-height review-deadline-in-blocks))
      (validated-project-title project-title)
      (validated-project-description project-description)
    )
    (asserts! (validate-string-input validated-project-title) ERROR-INVALID-INPUT-DATA)
    (asserts! (validate-long-string-input validated-project-description) ERROR-INVALID-INPUT-DATA)
    (asserts! (> funding-request-amount u0) ERROR-INVALID-FUNDING-AMOUNT)
    (asserts! (>= funding-request-amount MINIMUM-GRANT-REQUEST-AMOUNT) ERROR-INVALID-FUNDING-AMOUNT)
    (asserts! (<= funding-request-amount MAXIMUM-GRANT-REQUEST-AMOUNT) ERROR-INVALID-FUNDING-AMOUNT)
    (asserts! (> review-deadline-in-blocks u0) ERROR-APPLICATION-DEADLINE-EXCEEDED)
    (asserts! (<= review-deadline-in-blocks MAXIMUM-REVIEW-PERIOD-BLOCKS) ERROR-APPLICATION-DEADLINE-EXCEEDED)
    
    (map-set research-grant-applications 
      { application-identifier: new-application-identifier }
      {
        principal-investigator: tx-sender,
        research-project-title: validated-project-title,
        detailed-project-description: validated-project-description,
        requested-funding-amount: funding-request-amount,
        current-application-status: APPLICATION-STATUS-SUBMITTED,
        block-height-at-submission: stacks-block-height,
        application-deadline-block: calculated-application-deadline-block,
        accumulated-review-scores: u0,
        total-reviews-received: u0,
        actual-distributed-amount: u0,
        platform-fee-collected: u0
      }
    )
    
    (var-set next-application-identifier (+ new-application-identifier u1))
    (ok new-application-identifier)
  )
)

;; PUBLIC FUNCTIONS - PEER REVIEW SUBMISSION
(define-public (submit-comprehensive-peer-review 
  (application-identifier uint)
  (quality-assessment-score uint)
  (detailed-feedback (string-ascii 750))
  (expertise-confidence-level uint))
  (let
    (
      (validated-application-identifier application-identifier)
      (validated-detailed-feedback detailed-feedback)
      (grant-application-data 
        (unwrap! 
          (map-get? research-grant-applications 
            { application-identifier: validated-application-identifier }) 
          ERROR-GRANT-NOT-FOUND))
      (existing-review-check 
        (map-get? submitted-peer-reviews 
          { application-identifier: validated-application-identifier, 
            reviewing-principal: tx-sender }))
    )
    (asserts! (validate-application-identifier validated-application-identifier) ERROR-INVALID-INPUT-DATA)
    (asserts! (validate-medium-string-input validated-detailed-feedback) ERROR-INVALID-INPUT-DATA)
    (asserts! (verify-reviewer-authorization tx-sender) ERROR-REVIEWER-NOT-AUTHORIZED)
    (asserts! (>= quality-assessment-score MINIMUM-REVIEW-SCORE) ERROR-INVALID-REVIEW-SCORE)
    (asserts! (<= quality-assessment-score MAXIMUM-REVIEW-SCORE) ERROR-INVALID-REVIEW-SCORE)
    (asserts! (>= expertise-confidence-level u1) ERROR-INVALID-REVIEW-SCORE)
    (asserts! (<= expertise-confidence-level u5) ERROR-INVALID-REVIEW-SCORE)
    (asserts! (is-none existing-review-check) ERROR-REVIEW-ALREADY-SUBMITTED)
    (asserts! 
      (not (has-application-deadline-passed 
        (get application-deadline-block grant-application-data))) 
      ERROR-APPLICATION-DEADLINE-EXCEEDED)
    (asserts! 
      (is-eq 
        (get current-application-status grant-application-data) 
        APPLICATION-STATUS-SUBMITTED) 
      ERROR-INVALID-GRANT-STATUS-TRANSITION)
    
    ;; Record the peer review submission
    (map-set submitted-peer-reviews 
      { application-identifier: validated-application-identifier, 
        reviewing-principal: tx-sender }
      {
        numerical-quality-score: quality-assessment-score,
        detailed-review-feedback: validated-detailed-feedback,
        review-submission-block: stacks-block-height,
        reviewer-expertise-confidence: expertise-confidence-level
      }
    )
    
    ;; Update grant application with accumulated review data
    (map-set research-grant-applications 
      { application-identifier: validated-application-identifier }
      (merge grant-application-data
        {
          accumulated-review-scores: 
            (+ (get accumulated-review-scores grant-application-data) 
               quality-assessment-score),
          total-reviews-received: 
            (+ (get total-reviews-received grant-application-data) u1),
          current-application-status: APPLICATION-STATUS-UNDER-PEER-REVIEW
        }
      )
    )
    
    ;; Update reviewer statistics and reputation score
    (match (map-get? authorized-peer-reviewers { reviewer-principal: tx-sender })
      reviewer-credentials
        (map-set authorized-peer-reviewers 
          { reviewer-principal: tx-sender }
          (merge reviewer-credentials
            {
              completed-review-count: 
                (+ (get completed-review-count reviewer-credentials) u1),
              current-reputation-score: 
                (update-reviewer-reputation-score 
                  (get current-reputation-score reviewer-credentials) 
                  expertise-confidence-level)
            }
          ))
      false ;; Should not reach here due to authorization check
    )
    
    (ok "peer-review-successfully-submitted")
  )
)

;; PUBLIC FUNCTIONS - GRANT DECISION FINALIZATION
(define-public (finalize-grant-funding-decision 
  (application-identifier uint) 
  (funding-approved bool))
  (let
    (
      (validated-application-identifier application-identifier)
      (application-data 
        (unwrap! 
          (map-get? research-grant-applications 
            { application-identifier: validated-application-identifier }) 
          ERROR-GRANT-NOT-FOUND))
      (calculated-weighted-average-score 
        (calculate-weighted-average-score 
          (get accumulated-review-scores application-data) 
          (get total-reviews-received application-data)))
      (final-application-status 
        (if funding-approved 
          APPLICATION-STATUS-FUNDING-APPROVED 
          APPLICATION-STATUS-FUNDING-REJECTED))
    )
    (asserts! (validate-application-identifier validated-application-identifier) ERROR-INVALID-INPUT-DATA)
    (asserts! (verify-administrator-privileges) ERROR-UNAUTHORIZED-ACCESS)
    (asserts! 
      (is-eq 
        (get current-application-status application-data) 
        APPLICATION-STATUS-UNDER-PEER-REVIEW) 
      ERROR-INVALID-GRANT-STATUS-TRANSITION)
    (asserts! 
      (>= (get total-reviews-received application-data) 
          MINIMUM-REQUIRED-REVIEWS) 
      ERROR-MINIMUM-REVIEWS-NOT-REACHED)
    
    ;; Validate approval criteria based on weighted average score
    (if funding-approved
      (asserts! 
        (>= calculated-weighted-average-score REQUIRED-APPROVAL-THRESHOLD) 
        ERROR-INVALID-REVIEW-SCORE)
      true
    )
    
    (map-set research-grant-applications 
      { application-identifier: validated-application-identifier }
      (merge application-data 
        { current-application-status: final-application-status })
    )
    
    (ok final-application-status)
  )
)

;; PUBLIC FUNCTIONS - FUND DISTRIBUTION
(define-public (distribute-approved-grant-funds (application-identifier uint))
  (let
    (
      (validated-application-identifier application-identifier)
      (application-data 
        (unwrap! 
          (map-get? research-grant-applications 
            { application-identifier: validated-application-identifier }) 
          ERROR-GRANT-NOT-FOUND))
      (requested-funding-amount (get requested-funding-amount application-data))
      (calculated-platform-fee (compute-platform-fee requested-funding-amount))
      (calculated-net-distribution-amount 
        (calculate-net-distribution-amount requested-funding-amount))
      (available-treasury-funds 
        (- (var-get total-treasury-balance) 
           (var-get cumulative-distributed-funds)))
    )
    (asserts! (validate-application-identifier validated-application-identifier) ERROR-INVALID-INPUT-DATA)
    (asserts! (verify-administrator-privileges) ERROR-UNAUTHORIZED-ACCESS)
    (asserts! 
      (is-eq 
        (get current-application-status application-data) 
        APPLICATION-STATUS-FUNDING-APPROVED) 
      ERROR-GRANT-NOT-ELIGIBLE-FOR-DISTRIBUTION)
    (asserts! 
      (is-eq (get actual-distributed-amount application-data) u0) 
      ERROR-FUNDS-ALREADY-DISTRIBUTED)
    (asserts! 
      (>= available-treasury-funds requested-funding-amount) 
      ERROR-INSUFFICIENT-CONTRACT-BALANCE)
    
    ;; Transfer net distribution amount to principal investigator
    (try! 
      (as-contract 
        (stx-transfer? 
          calculated-net-distribution-amount 
          tx-sender 
          (get principal-investigator application-data))))
    
    ;; Update application record with distribution details
    (map-set research-grant-applications 
      { application-identifier: validated-application-identifier }
      (merge application-data 
        {
          current-application-status: APPLICATION-STATUS-FUNDS-DISTRIBUTED,
          actual-distributed-amount: calculated-net-distribution-amount,
          platform-fee-collected: calculated-platform-fee
        }
      )
    )
    
    ;; Update global treasury tracking variables
    (var-set cumulative-distributed-funds 
      (+ (var-get cumulative-distributed-funds) requested-funding-amount))
    (var-set total-platform-fees-collected 
      (+ (var-get total-platform-fees-collected) calculated-platform-fee))
    
    (ok calculated-net-distribution-amount)
  )
)

;; READ-ONLY FUNCTIONS - GRANT APPLICATION QUERIES
(define-read-only (get-grant-application-details (application-identifier uint))
  (map-get? research-grant-applications { application-identifier: application-identifier })
)

(define-read-only (get-application-performance-metrics (application-identifier uint))
  (match (map-get? research-grant-applications { application-identifier: application-identifier })
    application-data 
      (ok {
        weighted-average-score: 
          (calculate-weighted-average-score 
            (get accumulated-review-scores application-data) 
            (get total-reviews-received application-data)),
        review-completion-percentage: 
          (if (>= (get total-reviews-received application-data) MINIMUM-REQUIRED-REVIEWS)
            u100
            (/ (* (get total-reviews-received application-data) u100) 
               MINIMUM-REQUIRED-REVIEWS)),
        funding-efficiency-ratio: 
          (if (> (get requested-funding-amount application-data) u0)
            (/ (* (get actual-distributed-amount application-data) u100) 
               (get requested-funding-amount application-data))
            u0)
      })
    ERROR-GRANT-NOT-FOUND
  )
)

;; READ-ONLY FUNCTIONS - REVIEWER QUERIES
(define-read-only (get-reviewer-profile (reviewer-address principal))
  (map-get? authorized-peer-reviewers { reviewer-principal: reviewer-address })
)

(define-read-only (get-submitted-review-details 
  (application-identifier uint) 
  (reviewer-address principal))
  (map-get? submitted-peer-reviews 
    { application-identifier: application-identifier, 
      reviewing-principal: reviewer-address })
)

;; READ-ONLY FUNCTIONS - TREASURY QUERIES
(define-read-only (get-treasury-financial-summary)
  {
    total-treasury-balance: (var-get total-treasury-balance),
    cumulative-distributed-funds: (var-get cumulative-distributed-funds),
    available-treasury-funds: 
      (- (var-get total-treasury-balance) 
         (var-get cumulative-distributed-funds)),
    total-platform-fees-collected: (var-get total-platform-fees-collected)
  }
)

;; READ-ONLY FUNCTIONS - PROTOCOL CONFIGURATION
(define-read-only (get-protocol-configuration-parameters)
  {
    protocol-administrator: PROTOCOL-ADMINISTRATOR,
    minimum-grant-request-amount: MINIMUM-GRANT-REQUEST-AMOUNT,
    maximum-grant-request-amount: MAXIMUM-GRANT-REQUEST-AMOUNT,
    required-approval-threshold: REQUIRED-APPROVAL-THRESHOLD,
    minimum-required-reviews: MINIMUM-REQUIRED-REVIEWS,
    platform-fee-percentage: PLATFORM-FEE-PERCENTAGE,
    maximum-review-period-blocks: MAXIMUM-REVIEW-PERIOD-BLOCKS,
    application-status-codes: {
      submitted: APPLICATION-STATUS-SUBMITTED,
      under-review: APPLICATION-STATUS-UNDER-PEER-REVIEW,
      approved: APPLICATION-STATUS-FUNDING-APPROVED,
      rejected: APPLICATION-STATUS-FUNDING-REJECTED,
      distributed: APPLICATION-STATUS-FUNDS-DISTRIBUTED
    }
  }
)

(define-read-only (get-next-available-application-identifier)
  (var-get next-application-identifier)
)

(define-read-only (verify-administrative-access (user-address principal))
  (is-eq user-address PROTOCOL-ADMINISTRATOR)
)