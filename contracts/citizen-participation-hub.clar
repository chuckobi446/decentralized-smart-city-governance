
;; title: citizen-participation-hub
;; version: 1.0
;; summary: Manages democratic processes in smart city governance
;; description: Enables citizen participation through policy proposals, voting, and civic engagement tracking

;; Error constants
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-PROPOSAL (err u103))
(define-constant ERR-VOTING-CLOSED (err u104))
(define-constant ERR-ALREADY-VOTED (err u105))
(define-constant ERR-INSUFFICIENT-STAKE (err u106))

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var proposal-counter uint u0)
(define-data-var min-stake-required uint u1000000) ;; 1 STX minimum stake
(define-data-var voting-period uint u144) ;; ~24 hours in blocks

;; Proposal status constants
(define-constant PROPOSAL-PENDING u0)
(define-constant PROPOSAL-ACTIVE u1)
(define-constant PROPOSAL-PASSED u2)
(define-constant PROPOSAL-REJECTED u3)
(define-constant PROPOSAL-EXECUTED u4)

;; Data maps
(define-map proposals
    { proposal-id: uint }
    {
        creator: principal,
        title: (string-ascii 100),
        description: (string-ascii 500),
        category: (string-ascii 50),
        stake-amount: uint,
        votes-for: uint,
        votes-against: uint,
        created-at: uint,
        voting-ends-at: uint,
        status: uint,
        execution-target: (optional principal)
    }
)

(define-map votes
    { proposal-id: uint, voter: principal }
    {
        vote: bool, ;; true for yes, false for no
        voting-power: uint,
        timestamp: uint
    }
)

(define-map citizen-profiles
    { citizen: principal }
    {
        reputation-score: uint,
        total-proposals: uint,
        total-votes: uint,
        last-activity: uint,
        is-verified: bool
    }
)

(define-map consultation-sessions
    { session-id: uint }
    {
        title: (string-ascii 100),
        description: (string-ascii 500),
        organizer: principal,
        start-time: uint,
        end-time: uint,
        participants: uint,
        is-active: bool
    }
)

;; Public functions
(define-public (create-proposal (title (string-ascii 100)) (description (string-ascii 500)) (category (string-ascii 50)))
    (let (
        (proposal-id (+ (var-get proposal-counter) u1))
        (stake-amount (var-get min-stake-required))
        (current-block block-height)
        (voting-ends (+ current-block (var-get voting-period)))
    )
        ;; Transfer stake from creator
        (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
        
        ;; Create proposal
        (map-set proposals
            { proposal-id: proposal-id }
            {
                creator: tx-sender,
                title: title,
                description: description,
                category: category,
                stake-amount: stake-amount,
                votes-for: u0,
                votes-against: u0,
                created-at: current-block,
                voting-ends-at: voting-ends,
                status: PROPOSAL-ACTIVE,
                execution-target: none
            }
        )
        
        ;; Update proposal counter
        (var-set proposal-counter proposal-id)
        
        ;; Update citizen profile
        (update-citizen-activity tx-sender)
        
        (ok proposal-id)
    )
)

(define-public (vote-on-proposal (proposal-id uint) (vote bool))
    (let (
        (proposal-info (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR-NOT-FOUND))
        (voter tx-sender)
        (current-block block-height)
        (voting-power (calculate-voting-power voter))
    )
        ;; Check if proposal exists and is active
        (asserts! (is-eq (get status proposal-info) PROPOSAL-ACTIVE) ERR-VOTING-CLOSED)
        (asserts! (<= current-block (get voting-ends-at proposal-info)) ERR-VOTING-CLOSED)
        
        ;; Check if user hasn't voted already
        (asserts! (is-none (map-get? votes { proposal-id: proposal-id, voter: voter })) ERR-ALREADY-VOTED)
        
        ;; Record vote
        (map-set votes
            { proposal-id: proposal-id, voter: voter }
            {
                vote: vote,
                voting-power: voting-power,
                timestamp: current-block
            }
        )
        
        ;; Update proposal vote counts
        (if vote
            (map-set proposals
                { proposal-id: proposal-id }
                (merge proposal-info { votes-for: (+ (get votes-for proposal-info) voting-power) })
            )
            (map-set proposals
                { proposal-id: proposal-id }
                (merge proposal-info { votes-against: (+ (get votes-against proposal-info) voting-power) })
            )
        )
        
        ;; Update citizen activity
        (update-citizen-activity voter)
        
        (ok true)
    )
)

(define-public (finalize-proposal (proposal-id uint))
    (let (
        (proposal-info (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR-NOT-FOUND))
        (current-block block-height)
        (votes-for (get votes-for proposal-info))
        (votes-against (get votes-against proposal-info))
        (total-votes (+ votes-for votes-against))
    )
        ;; Check if voting period has ended
        (asserts! (> current-block (get voting-ends-at proposal-info)) ERR-VOTING-CLOSED)
        (asserts! (is-eq (get status proposal-info) PROPOSAL-ACTIVE) ERR-INVALID-PROPOSAL)
        
        ;; Determine outcome
        (let (
            (new-status (if (and (> total-votes u0) (> votes-for votes-against))
                PROPOSAL-PASSED
                PROPOSAL-REJECTED
            ))
        )
            ;; Update proposal status
            (map-set proposals
                { proposal-id: proposal-id }
                (merge proposal-info { status: new-status })
            )
            
            ;; Return stake if proposal passed or refund partial stake if rejected
            (if (is-eq new-status PROPOSAL-PASSED)
                (try! (as-contract (stx-transfer? (get stake-amount proposal-info) tx-sender (get creator proposal-info))))
                (try! (as-contract (stx-transfer? (/ (get stake-amount proposal-info) u2) tx-sender (get creator proposal-info))))
            )
            
            (ok new-status)
        )
    )
)

(define-public (create-consultation (title (string-ascii 100)) (description (string-ascii 500)) (duration-blocks uint))
    (let (
        (session-id (+ (var-get proposal-counter) u1))
        (current-block block-height)
        (end-time (+ current-block duration-blocks))
    )
        (map-set consultation-sessions
            { session-id: session-id }
            {
                title: title,
                description: description,
                organizer: tx-sender,
                start-time: current-block,
                end-time: end-time,
                participants: u0,
                is-active: true
            }
        )
        
        (ok session-id)
    )
)

(define-public (participate-in-consultation (session-id uint))
    (let (
        (session-info (unwrap! (map-get? consultation-sessions { session-id: session-id }) ERR-NOT-FOUND))
        (current-block block-height)
    )
        ;; Check if consultation is still active
        (asserts! (get is-active session-info) ERR-VOTING-CLOSED)
        (asserts! (<= current-block (get end-time session-info)) ERR-VOTING-CLOSED)
        
        ;; Update participation count
        (map-set consultation-sessions
            { session-id: session-id }
            (merge session-info { participants: (+ (get participants session-info) u1) })
        )
        
        ;; Update citizen activity
        (update-citizen-activity tx-sender)
        
        (ok true)
    )
)

(define-public (verify-citizen (citizen principal))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
        
        (let (
            (current-profile (default-to 
                { reputation-score: u0, total-proposals: u0, total-votes: u0, last-activity: u0, is-verified: false }
                (map-get? citizen-profiles { citizen: citizen })
            ))
        )
            (map-set citizen-profiles
                { citizen: citizen }
                (merge current-profile { is-verified: true })
            )
            
            (ok true)
        )
    )
)

;; Read-only functions
(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals { proposal-id: proposal-id })
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
    (map-get? votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-citizen-profile (citizen principal))
    (map-get? citizen-profiles { citizen: citizen })
)

(define-read-only (get-consultation (session-id uint))
    (map-get? consultation-sessions { session-id: session-id })
)

(define-read-only (get-proposal-counter)
    (var-get proposal-counter)
)

(define-read-only (calculate-voting-power (voter principal))
    (let (
        (profile (default-to
            { reputation-score: u100, total-proposals: u0, total-votes: u0, last-activity: u0, is-verified: false }
            (map-get? citizen-profiles { citizen: voter })
        ))
        (base-power u100)
        (reputation-bonus (/ (get reputation-score profile) u10))
        (verification-bonus (if (get is-verified profile) u50 u0))
    )
        (+ base-power reputation-bonus verification-bonus)
    )
)

(define-read-only (is-proposal-active (proposal-id uint))
    (match (map-get? proposals { proposal-id: proposal-id })
        proposal-info (and 
            (is-eq (get status proposal-info) PROPOSAL-ACTIVE)
            (<= block-height (get voting-ends-at proposal-info))
        )
        false
    )
)

;; Private functions
(define-private (update-citizen-activity (citizen principal))
    (let (
        (current-profile (default-to
            { reputation-score: u100, total-proposals: u0, total-votes: u0, last-activity: u0, is-verified: false }
            (map-get? citizen-profiles { citizen: citizen })
        ))
        (new-reputation (+ (get reputation-score current-profile) u10))
        (new-total-votes (+ (get total-votes current-profile) u1))
    )
        (map-set citizen-profiles
            { citizen: citizen }
            {
                reputation-score: new-reputation,
                total-proposals: (get total-proposals current-profile),
                total-votes: new-total-votes,
                last-activity: block-height,
                is-verified: (get is-verified current-profile)
            }
        )
        true
    )
)

