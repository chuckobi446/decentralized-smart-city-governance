
;; title: transparent-budget-allocator
;; version: 1.0
;; summary: Manages transparent municipal budget allocation and spending tracking
;; description: Enables community budget proposals, transparent spending, and accountable city governance

;; Error constants
(define-constant ERR-UNAUTHORIZED (err u200))
(define-constant ERR-NOT-FOUND (err u201))
(define-constant ERR-ALREADY-EXISTS (err u202))
(define-constant ERR-INSUFFICIENT-FUNDS (err u203))
(define-constant ERR-INVALID-PROPOSAL (err u204))
(define-constant ERR-VOTING-CLOSED (err u205))
(define-constant ERR-ALREADY-ALLOCATED (err u206))
(define-constant ERR-PROJECT-COMPLETED (err u207))

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var budget-proposal-counter uint u0)
(define-data-var total-budget uint u0)
(define-data-var allocated-budget uint u0)
(define-data-var spending-threshold uint u500000) ;; 0.5 STX minimum for spending proposals
(define-data-var proposal-voting-period uint u144) ;; ~24 hours in blocks

;; Proposal status constants
(define-constant BUDGET-PROPOSAL-PENDING u0)
(define-constant BUDGET-PROPOSAL-ACTIVE u1)
(define-constant BUDGET-PROPOSAL-APPROVED u2)
(define-constant BUDGET-PROPOSAL-REJECTED u3)
(define-constant BUDGET-PROPOSAL-FUNDED u4)
(define-constant BUDGET-PROPOSAL-COMPLETED u5)

;; Project categories
(define-constant CATEGORY-INFRASTRUCTURE u1)
(define-constant CATEGORY-EDUCATION u2)
(define-constant CATEGORY-HEALTHCARE u3)
(define-constant CATEGORY-ENVIRONMENT u4)
(define-constant CATEGORY-SOCIAL-SERVICES u5)

;; Data maps
(define-map budget-proposals
    { proposal-id: uint }
    {
        proposer: principal,
        title: (string-ascii 100),
        description: (string-ascii 500),
        category: uint,
        requested-amount: uint,
        allocated-amount: uint,
        spent-amount: uint,
        beneficiaries: uint,
        priority-score: uint,
        votes-for: uint,
        votes-against: uint,
        created-at: uint,
        voting-ends-at: uint,
        status: uint,
        impact-metrics: (optional (string-ascii 200))
    }
)

(define-map budget-votes
    { proposal-id: uint, voter: principal }
    {
        vote: bool,
        voting-power: uint,
        timestamp: uint
    }
)

(define-map spending-records
    { record-id: uint }
    {
        proposal-id: uint,
        amount: uint,
        recipient: principal,
        purpose: (string-ascii 200),
        timestamp: uint,
        approver: principal,
        is-verified: bool
    }
)

(define-map project-impacts
    { proposal-id: uint }
    {
        completion-percentage: uint,
        beneficiaries-served: uint,
        outcome-metrics: (string-ascii 300),
        community-satisfaction: uint,
        last-updated: uint,
        reporter: principal
    }
)

(define-map citizen-allocators
    { citizen: principal }
    {
        allocated-proposals: uint,
        total-allocation-value: uint,
        successful-projects: uint,
        reputation-score: uint,
        is-authorized: bool
    }
)

(define-map spending-counter
    { counter: uint }
    { value: uint }
)

;; Public functions
(define-public (set-total-budget (amount uint))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
        (var-set total-budget amount)
        (ok amount)
    )
)

(define-public (create-budget-proposal 
    (title (string-ascii 100)) 
    (description (string-ascii 500)) 
    (category uint) 
    (requested-amount uint)
    (expected-beneficiaries uint)
)
    (let (
        (proposal-id (+ (var-get budget-proposal-counter) u1))
        (current-block block-height)
        (voting-ends (+ current-block (var-get proposal-voting-period)))
        (priority-score (calculate-priority-score category requested-amount expected-beneficiaries))
    )
        ;; Validate inputs
        (asserts! (and (>= category u1) (<= category u5)) ERR-INVALID-PROPOSAL)
        (asserts! (>= requested-amount (var-get spending-threshold)) ERR-INVALID-PROPOSAL)
        
        ;; Create budget proposal
        (map-set budget-proposals
            { proposal-id: proposal-id }
            {
                proposer: tx-sender,
                title: title,
                description: description,
                category: category,
                requested-amount: requested-amount,
                allocated-amount: u0,
                spent-amount: u0,
                beneficiaries: expected-beneficiaries,
                priority-score: priority-score,
                votes-for: u0,
                votes-against: u0,
                created-at: current-block,
                voting-ends-at: voting-ends,
                status: BUDGET-PROPOSAL-ACTIVE,
                impact-metrics: none
            }
        )
        
        ;; Update counter
        (var-set budget-proposal-counter proposal-id)
        
        ;; Update citizen allocator profile
        (update-allocator-activity tx-sender)
        
        (ok proposal-id)
    )
)

(define-public (vote-on-budget-proposal (proposal-id uint) (vote bool))
    (let (
        (proposal-info (unwrap! (map-get? budget-proposals { proposal-id: proposal-id }) ERR-NOT-FOUND))
        (voter tx-sender)
        (current-block block-height)
        (voting-power (calculate-citizen-voting-power voter))
    )
        ;; Validate voting conditions
        (asserts! (is-eq (get status proposal-info) BUDGET-PROPOSAL-ACTIVE) ERR-VOTING-CLOSED)
        (asserts! (<= current-block (get voting-ends-at proposal-info)) ERR-VOTING-CLOSED)
        (asserts! (is-none (map-get? budget-votes { proposal-id: proposal-id, voter: voter })) ERR-ALREADY-EXISTS)
        
        ;; Record vote
        (map-set budget-votes
            { proposal-id: proposal-id, voter: voter }
            {
                vote: vote,
                voting-power: voting-power,
                timestamp: current-block
            }
        )
        
        ;; Update proposal vote counts
        (if vote
            (map-set budget-proposals
                { proposal-id: proposal-id }
                (merge proposal-info { votes-for: (+ (get votes-for proposal-info) voting-power) })
            )
            (map-set budget-proposals
                { proposal-id: proposal-id }
                (merge proposal-info { votes-against: (+ (get votes-against proposal-info) voting-power) })
            )
        )
        
        (ok true)
    )
)

(define-public (finalize-budget-proposal (proposal-id uint))
    (let (
        (proposal-info (unwrap! (map-get? budget-proposals { proposal-id: proposal-id }) ERR-NOT-FOUND))
        (current-block block-height)
        (votes-for (get votes-for proposal-info))
        (votes-against (get votes-against proposal-info))
        (total-votes (+ votes-for votes-against))
        (requested-amount (get requested-amount proposal-info))
        (current-allocated (var-get allocated-budget))
        (total-budget-limit (var-get total-budget))
    )
        ;; Check if voting period has ended
        (asserts! (> current-block (get voting-ends-at proposal-info)) ERR-VOTING-CLOSED)
        (asserts! (is-eq (get status proposal-info) BUDGET-PROPOSAL-ACTIVE) ERR-INVALID-PROPOSAL)
        
        ;; Determine outcome and allocate if approved
        (let (
            (proposal-approved (and (> total-votes u0) (> votes-for votes-against)))
            (can-allocate (< (+ current-allocated requested-amount) total-budget-limit))
        )
            (if (and proposal-approved can-allocate)
                (begin
                    ;; Approve and allocate funds
                    (map-set budget-proposals
                        { proposal-id: proposal-id }
                        (merge proposal-info { 
                            status: BUDGET-PROPOSAL-APPROVED,
                            allocated-amount: requested-amount
                        })
                    )
                    
                    ;; Update allocated budget
                    (var-set allocated-budget (+ current-allocated requested-amount))
                    
                    (ok BUDGET-PROPOSAL-APPROVED)
                )
                (begin
                    ;; Reject proposal
                    (map-set budget-proposals
                        { proposal-id: proposal-id }
                        (merge proposal-info { status: BUDGET-PROPOSAL-REJECTED })
                    )
                    
                    (ok BUDGET-PROPOSAL-REJECTED)
                )
            )
        )
    )
)

(define-public (allocate-funds (proposal-id uint))
    (let (
        (proposal-info (unwrap! (map-get? budget-proposals { proposal-id: proposal-id }) ERR-NOT-FOUND))
        (allocated-amount (get allocated-amount proposal-info))
    )
        ;; Validate allocation conditions
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
        (asserts! (is-eq (get status proposal-info) BUDGET-PROPOSAL-APPROVED) ERR-INVALID-PROPOSAL)
        
        ;; Transfer funds to proposer
        (try! (stx-transfer? allocated-amount tx-sender (get proposer proposal-info)))
        
        ;; Update proposal status
        (map-set budget-proposals
            { proposal-id: proposal-id }
            (merge proposal-info { status: BUDGET-PROPOSAL-FUNDED })
        )
        
        (ok allocated-amount)
    )
)

(define-public (record-spending 
    (proposal-id uint) 
    (amount uint) 
    (recipient principal) 
    (purpose (string-ascii 200))
)
    (let (
        (proposal-info (unwrap! (map-get? budget-proposals { proposal-id: proposal-id }) ERR-NOT-FOUND))
        (record-id (get-next-spending-id))
        (current-spent (get spent-amount proposal-info))
        (allocated-amount (get allocated-amount proposal-info))
    )
        ;; Validate spending
        (asserts! (is-eq tx-sender (get proposer proposal-info)) ERR-UNAUTHORIZED)
        (asserts! (is-eq (get status proposal-info) BUDGET-PROPOSAL-FUNDED) ERR-INVALID-PROPOSAL)
        (asserts! (<= (+ current-spent amount) allocated-amount) ERR-INSUFFICIENT-FUNDS)
        
        ;; Record spending
        (map-set spending-records
            { record-id: record-id }
            {
                proposal-id: proposal-id,
                amount: amount,
                recipient: recipient,
                purpose: purpose,
                timestamp: block-height,
                approver: tx-sender,
                is-verified: false
            }
        )
        
        ;; Update proposal spent amount
        (map-set budget-proposals
            { proposal-id: proposal-id }
            (merge proposal-info { spent-amount: (+ current-spent amount) })
        )
        
        (ok record-id)
    )
)

(define-public (report-project-impact 
    (proposal-id uint) 
    (completion-percentage uint) 
    (beneficiaries-served uint) 
    (outcome-metrics (string-ascii 300))
    (satisfaction-score uint)
)
    (let (
        (proposal-info (unwrap! (map-get? budget-proposals { proposal-id: proposal-id }) ERR-NOT-FOUND))
    )
        ;; Validate reporter authorization
        (asserts! (or 
            (is-eq tx-sender (get proposer proposal-info))
            (is-eq tx-sender (var-get contract-owner))
        ) ERR-UNAUTHORIZED)
        
        ;; Record impact metrics
        (map-set project-impacts
            { proposal-id: proposal-id }
            {
                completion-percentage: completion-percentage,
                beneficiaries-served: beneficiaries-served,
                outcome-metrics: outcome-metrics,
                community-satisfaction: satisfaction-score,
                last-updated: block-height,
                reporter: tx-sender
            }
        )
        
        ;; Update proposal status if completed
        (if (>= completion-percentage u100)
            (map-set budget-proposals
                { proposal-id: proposal-id }
                (merge proposal-info { status: BUDGET-PROPOSAL-COMPLETED })
            )
            true
        )
        
        (ok true)
    )
)

(define-public (verify-spending (record-id uint))
    (let (
        (spending-record (unwrap! (map-get? spending-records { record-id: record-id }) ERR-NOT-FOUND))
    )
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
        
        (map-set spending-records
            { record-id: record-id }
            (merge spending-record { is-verified: true })
        )
        
        (ok true)
    )
)

;; Read-only functions
(define-read-only (get-budget-proposal (proposal-id uint))
    (map-get? budget-proposals { proposal-id: proposal-id })
)

(define-read-only (get-budget-vote (proposal-id uint) (voter principal))
    (map-get? budget-votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-spending-record (record-id uint))
    (map-get? spending-records { record-id: record-id })
)

(define-read-only (get-project-impact (proposal-id uint))
    (map-get? project-impacts { proposal-id: proposal-id })
)

(define-read-only (get-budget-status)
    {
        total-budget: (var-get total-budget),
        allocated-budget: (var-get allocated-budget),
        remaining-budget: (- (var-get total-budget) (var-get allocated-budget)),
        proposal-counter: (var-get budget-proposal-counter)
    }
)

(define-read-only (calculate-priority-score (category uint) (amount uint) (beneficiaries uint))
    (let (
        (category-weight (if (is-eq category u1)
            u100  ;; Infrastructure
            (if (is-eq category u2)
                u90   ;; Education
                (if (is-eq category u3)
                    u95   ;; Healthcare
                    (if (is-eq category u4)
                        u85   ;; Environment
                        (if (is-eq category u5)
                            u80   ;; Social Services
                            u50   ;; Default
                        )
                    )
                )
            )
        ))
        (efficiency-score (if (> beneficiaries u0) (/ amount beneficiaries) u1000000))
        (size-factor (if (> amount u5000000) u80 u100)) ;; Penalize very large requests
    )
        (let ((efficiency-bonus (/ u1000000 efficiency-score)))
            (+ category-weight (if (< efficiency-bonus u50) efficiency-bonus u50) size-factor)
        )
    )
)

(define-read-only (calculate-citizen-voting-power (citizen principal))
    (let (
        (allocator-profile (default-to
            { allocated-proposals: u0, total-allocation-value: u0, successful-projects: u0, reputation-score: u100, is-authorized: false }
            (map-get? citizen-allocators { citizen: citizen })
        ))
        (base-power u100)
        (reputation-bonus (get reputation-score allocator-profile))
        (experience-bonus (let ((bonus (* (get successful-projects allocator-profile) u20)))
                            (if (< bonus u100) bonus u100)
                          ))
    )
        (+ base-power reputation-bonus experience-bonus)
    )
)

;; Private functions
(define-private (update-allocator-activity (citizen principal))
    (let (
        (current-profile (default-to
            { allocated-proposals: u0, total-allocation-value: u0, successful-projects: u0, reputation-score: u100, is-authorized: false }
            (map-get? citizen-allocators { citizen: citizen })
        ))
        (new-proposal-count (+ (get allocated-proposals current-profile) u1))
        (new-reputation (+ (get reputation-score current-profile) u5))
    )
        (map-set citizen-allocators
            { citizen: citizen }
            {
                allocated-proposals: new-proposal-count,
                total-allocation-value: (get total-allocation-value current-profile),
                successful-projects: (get successful-projects current-profile),
                reputation-score: new-reputation,
                is-authorized: (get is-authorized current-profile)
            }
        )
        true
    )
)

(define-private (get-next-spending-id)
    (let (
        (current-counter (default-to u0 (get value (map-get? spending-counter { counter: u0 }))))
        (new-counter (+ current-counter u1))
    )
        (map-set spending-counter { counter: u0 } { value: new-counter })
        new-counter
    )
)

