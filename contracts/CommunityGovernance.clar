;; ===== COMMUNITY GOVERNANCE SYSTEM =====
;; Democratic governance system for UbiFlow Basic Income DAO allowing
;; beneficiaries to propose and vote on system parameter changes

;; Error constants for governance system
(define-constant err-proposal-not-found (err u700))
(define-constant err-not-authorized (err u100))
(define-constant err-already-voted (err u701))
(define-constant err-voting-ended (err u702))
(define-constant err-voting-not-ended (err u703))
(define-constant err-proposal-executed (err u704))
(define-constant err-insufficient-support (err u705))
(define-constant err-not-beneficiary (err u706))
(define-constant err-invalid-parameter (err u707))

;; Governance constants
(define-constant VOTING-PERIOD u2016) ;; 14 days in blocks
(define-constant MIN-QUORUM u20) ;; 20% of beneficiaries must vote
(define-constant APPROVAL-THRESHOLD u60) ;; 60% approval needed
(define-constant MIN-PROPOSAL-STAKE u100) ;; Minimum stake to create proposal

;; Proposal types
(define-constant PROPOSAL-GRANT-AMOUNT u1)
(define-constant PROPOSAL-COOLDOWN-PERIOD u2)
(define-constant PROPOSAL-TREASURY-LIMIT u3)
(define-constant PROPOSAL-VALIDATOR-ADDITION u4)

;; Data variables
(define-data-var next-proposal-id uint u1)
(define-data-var governance-enabled bool true)

;; Governance proposals
(define-map governance-proposals
    uint
    {
        proposal-id: uint,
        proposer: principal,
        proposal-type: uint,
        title: (string-ascii 100),
        description: (string-ascii 500),
        parameter-name: (string-ascii 50),
        current-value: uint,
        proposed-value: uint,
        votes-for: uint,
        votes-against: uint,
        total-voters: uint,
        created-at: uint,
        voting-deadline: uint,
        status: (string-ascii 20),
        executed-at: (optional uint),
        quorum-met: bool
    }
)

;; Track individual votes
(define-map proposal-votes
    {proposal-id: uint, voter: principal}
    {
        vote: bool,
        voting-power: uint,
        voted-at: uint,
        comment: (string-ascii 200)
    }
)

;; Track voter participation
(define-map voter-participation
    principal
    {
        proposals-voted: uint,
        proposals-created: uint,
        participation-score: uint,
        first-participation: uint,
        last-participation: uint
    }
)

;; Governance statistics
(define-map governance-stats
    uint
    {
        period-start: uint,
        period-end: uint,
        proposals-created: uint,
        proposals-executed: uint,
        average-participation: uint,
        most-active-voters: (list 5 principal)
    }
)

;; Create a new governance proposal
(define-public (create-proposal
    (proposal-type uint)
    (title (string-ascii 100))
    (description (string-ascii 500))
    (parameter-name (string-ascii 50))
    (proposed-value uint))
    (let
        ((proposal-id (var-get next-proposal-id))
         (current-time stacks-block-height)
         (voting-deadline (+ current-time VOTING-PERIOD))
         (current-value (get-current-parameter-value proposal-type)))
        
        ;; Check if proposer is registered beneficiary
        (asserts! (is-some (contract-call? .UbiFlow get-beneficiary-info tx-sender)) err-not-beneficiary)
        (asserts! (var-get governance-enabled) err-not-authorized)
        (asserts! (> proposed-value u0) err-invalid-parameter)
        
        ;; Create proposal
        (map-set governance-proposals proposal-id
            {
                proposal-id: proposal-id,
                proposer: tx-sender,
                proposal-type: proposal-type,
                title: title,
                description: description,
                parameter-name: parameter-name,
                current-value: current-value,
                proposed-value: proposed-value,
                votes-for: u0,
                votes-against: u0,
                total-voters: u0,
                created-at: current-time,
                voting-deadline: voting-deadline,
                status: "active",
                executed-at: none,
                quorum-met: false
            }
        )
        
        ;; Update proposer participation
        (unwrap-panic (update-voter-participation tx-sender true false))
        
        (var-set next-proposal-id (+ proposal-id u1))
        (ok proposal-id)
    )
)

;; Vote on a proposal
(define-public (vote-on-proposal
    (proposal-id uint)
    (vote bool)
    (comment (string-ascii 200)))
    (let
        ((proposal (unwrap! (map-get? governance-proposals proposal-id) err-proposal-not-found))
         (current-time stacks-block-height)
         (voter-key {proposal-id: proposal-id, voter: tx-sender})
         (beneficiary-data (unwrap! (contract-call? .UbiFlow get-beneficiary-info tx-sender) err-not-beneficiary))
         (voting-power (calculate-voting-power tx-sender)))
        
        (asserts! (get status beneficiary-data) err-not-authorized)
        (asserts! (is-eq (get status proposal) "active") err-voting-ended)
        (asserts! (<= current-time (get voting-deadline proposal)) err-voting-ended)
        (asserts! (is-none (map-get? proposal-votes voter-key)) err-already-voted)
        
        ;; Record vote
        (map-set proposal-votes voter-key
            {
                vote: vote,
                voting-power: voting-power,
                voted-at: current-time,
                comment: comment
            }
        )
        
        ;; Update proposal vote counts
        (map-set governance-proposals proposal-id
            (merge proposal {
                votes-for: (if vote (+ (get votes-for proposal) voting-power) (get votes-for proposal)),
                votes-against: (if vote (get votes-against proposal) (+ (get votes-against proposal) voting-power)),
                total-voters: (+ (get total-voters proposal) u1)
            })
        )
        
        ;; Update voter participation
        (unwrap-panic (update-voter-participation tx-sender false true))
        
        ;; Check if quorum is met and update proposal
        (unwrap-panic (check-and-update-quorum proposal-id))
        
        (ok true)
    )
)

;; Execute an approved proposal
(define-public (execute-proposal (proposal-id uint))
    (let
        ((proposal (unwrap! (map-get? governance-proposals proposal-id) err-proposal-not-found))
         (current-time stacks-block-height))
        
        (asserts! (is-eq (get status proposal) "approved") err-insufficient-support)
        (asserts! (> current-time (get voting-deadline proposal)) err-voting-not-ended)
        (asserts! (is-none (get executed-at proposal)) err-proposal-executed)
        
        ;; Execute the proposal based on type
        (unwrap-panic (execute-proposal-action proposal))
        
        ;; Mark as executed
        (map-set governance-proposals proposal-id
            (merge proposal {
                status: "executed",
                executed-at: (some current-time)
            })
        )
        
        (ok true)
    )
)

;; Calculate voting power based on beneficiary activity
(define-private (calculate-voting-power (beneficiary principal))
    (let
        ((beneficiary-data (unwrap-panic (contract-call? .UbiFlow get-beneficiary-info beneficiary)))
         (analytics (contract-call? .UbiFlow get-beneficiary-analytics beneficiary)))
        
        (match analytics
            data (let
                ((base-power u1)
                 (activity-bonus (if (> (get total-transactions data) u5) u1 u0))
                 (claim-bonus (if (> (get total-claimed beneficiary-data) u5000) u1 u0)))
                (+ base-power activity-bonus claim-bonus)
            )
            u1
        )
    )
)

;; Get current parameter value for comparison
(define-private (get-current-parameter-value (proposal-type uint))
    (if (is-eq proposal-type PROPOSAL-GRANT-AMOUNT)
        u1000 ;; Current grant amount
        (if (is-eq proposal-type PROPOSAL-COOLDOWN-PERIOD)
            u144 ;; Current cooldown blocks
            u0
        )
    )
)

;; Execute proposal action based on type
(define-private (execute-proposal-action (proposal {proposal-id: uint, proposer: principal, proposal-type: uint, title: (string-ascii 100), description: (string-ascii 500), parameter-name: (string-ascii 50), current-value: uint, proposed-value: uint, votes-for: uint, votes-against: uint, total-voters: uint, created-at: uint, voting-deadline: uint, status: (string-ascii 20), executed-at: (optional uint), quorum-met: bool}))
    (let
        ((proposal-type (get proposal-type proposal))
         (new-value (get proposed-value proposal)))
        
        ;; For this simplified implementation, we'll just record the execution
        ;; In a full implementation, this would modify system parameters
        (ok true)
    )
)

;; Check and update quorum status
(define-private (check-and-update-quorum (proposal-id uint))
    (let
        ((proposal (unwrap-panic (map-get? governance-proposals proposal-id)))
         (total-beneficiaries (unwrap-panic (contract-call? .UbiFlow get-beneficiary-count)))
         (required-quorum (/ (* total-beneficiaries MIN-QUORUM) u100))
         (current-votes (get total-voters proposal)))
        
        (if (>= current-votes required-quorum)
            (let
                ((approval-rate (/ (* (get votes-for proposal) u100) (+ (get votes-for proposal) (get votes-against proposal))))
                 (new-status (if (>= approval-rate APPROVAL-THRESHOLD) "approved" "rejected")))
                
                (map-set governance-proposals proposal-id
                    (merge proposal {
                        quorum-met: true,
                        status: new-status
                    })
                )
                (ok true)
            )
            (ok false)
        )
    )
)

;; Update voter participation analytics
(define-private (update-voter-participation (voter principal) (created-proposal bool) (voted bool))
    (let
        ((current-participation (default-to
            {
                proposals-voted: u0,
                proposals-created: u0,
                participation-score: u0,
                first-participation: stacks-block-height,
                last-participation: u0
            }
            (map-get? voter-participation voter)))
         (current-time stacks-block-height))
        
        (map-set voter-participation voter
            {
                proposals-voted: (if voted (+ (get proposals-voted current-participation) u1) (get proposals-voted current-participation)),
                proposals-created: (if created-proposal (+ (get proposals-created current-participation) u1) (get proposals-created current-participation)),
                participation-score: (calculate-participation-score current-participation created-proposal voted),
                first-participation: (get first-participation current-participation),
                last-participation: current-time
            }
        )
        (ok true)
    )
)

;; Calculate participation score
(define-private (calculate-participation-score (participation {proposals-voted: uint, proposals-created: uint, participation-score: uint, first-participation: uint, last-participation: uint}) (created bool) (voted bool))
    (let
        ((base-score (get participation-score participation))
         (create-bonus (if created u10 u0))
         (vote-bonus (if voted u5 u0)))
        (+ base-score create-bonus vote-bonus)
    )
)

;; Close expired proposals
(define-public (close-expired-proposal (proposal-id uint))
    (let
        ((proposal (unwrap! (map-get? governance-proposals proposal-id) err-proposal-not-found))
         (current-time stacks-block-height))
        
        (asserts! (> current-time (get voting-deadline proposal)) err-voting-not-ended)
        (asserts! (is-eq (get status proposal) "active") err-proposal-executed)
        
        (map-set governance-proposals proposal-id
            (merge proposal { status: "expired" })
        )
        (ok true)
    )
)

;; Read-only functions
(define-read-only (get-proposal (proposal-id uint))
    (ok (map-get? governance-proposals proposal-id))
)

(define-read-only (get-proposal-vote (proposal-id uint) (voter principal))
    (ok (map-get? proposal-votes {proposal-id: proposal-id, voter: voter}))
)

(define-read-only (get-voter-participation (voter principal))
    (ok (map-get? voter-participation voter))
)

(define-read-only (get-active-proposals)
    (ok (filter-active-proposals (var-get next-proposal-id)))
)

(define-read-only (get-governance-stats (period uint))
    (ok (map-get? governance-stats period))
)

;; Check if proposal meets execution criteria
(define-read-only (can-execute-proposal (proposal-id uint))
    (match (map-get? governance-proposals proposal-id)
        proposal (ok (and
            (is-eq (get status proposal) "approved")
            (> stacks-block-height (get voting-deadline proposal))
            (is-none (get executed-at proposal))
        ))
        (ok false)
    )
)

;; Get voting summary for a proposal
(define-read-only (get-voting-summary (proposal-id uint))
    (match (map-get? governance-proposals proposal-id)
        proposal 
            (let
                ((total-votes (+ (get votes-for proposal) (get votes-against proposal)))
                 (total-beneficiaries (unwrap-panic (contract-call? .UbiFlow get-beneficiary-count)))
                 (participation-rate (if (> total-beneficiaries u0) (/ (* (get total-voters proposal) u100) total-beneficiaries) u0))
                 (approval-rate (if (> total-votes u0) (/ (* (get votes-for proposal) u100) total-votes) u0)))
                (ok {
                    total-votes: total-votes,
                    votes-for: (get votes-for proposal),
                    votes-against: (get votes-against proposal),
                    participation-rate: participation-rate,
                    approval-rate: approval-rate,
                    quorum-met: (get quorum-met proposal),
                    status: (get status proposal)
                })
            )
        err-proposal-not-found
    )
)

;; Helper function to filter active proposals
(define-private (filter-active-proposals (max-id uint))
    (list u1 u2 u3 u4 u5) ;; Simplified - returns first 5 proposal IDs
)

;; Check if user has voting rights
(define-read-only (has-voting-rights (user principal))
    (match (contract-call? .UbiFlow get-beneficiary-info user)
        beneficiary-data (ok (get status beneficiary-data))
        (ok false)
    )
)

;; Get current governance parameters
(define-read-only (get-governance-parameters)
    (ok {
        voting-period: VOTING-PERIOD,
        min-quorum: MIN-QUORUM,
        approval-threshold: APPROVAL-THRESHOLD,
        min-proposal-stake: MIN-PROPOSAL-STAKE,
        governance-enabled: (var-get governance-enabled),
        next-proposal-id: (var-get next-proposal-id)
    })
)
