;; title: TreasuryVote
;; version: 1.0.0
;; summary: Transparent voting contract for DAO treasury spending and investment allocation
;; description: This contract enables DAO members to propose and vote on treasury spending,
;;              with fund release escrows and multi-sig guardian approvals for security.

;; traits
;;

;; token definitions
;;

;; constants
;;
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-voted (err u103))
(define-constant err-voting-closed (err u104))
(define-constant err-voting-active (err u105))
(define-constant err-insufficient-votes (err u106))
(define-constant err-already-executed (err u107))
(define-constant err-not-approved (err u108))
(define-constant err-insufficient-guardians (err u109))
(define-constant err-already-guardian (err u110))
(define-constant err-not-guardian (err u111))
(define-constant err-already-approved (err u112))
(define-constant err-insufficient-balance (err u113))
(define-constant err-transfer-failed (err u114))
(define-constant err-invalid-amount (err u115))
(define-constant err-invalid-duration (err u116))

;; Voting parameters
(define-constant min-voting-duration u144) ;; ~1 day in blocks
(define-constant max-voting-duration u4320) ;; ~30 days in blocks
(define-constant quorum-percentage u20) ;; 20% of total voting power
(define-constant approval-threshold u51) ;; 51% of votes cast
(define-constant min-guardian-approvals u2) ;; Minimum guardian approvals needed

;; data vars
;;
(define-data-var proposal-nonce uint u0)
(define-data-var total-voting-power uint u0)
(define-data-var guardian-count uint u0)

;; data maps
;;

;; Voter registry with voting power
(define-map voters
    principal
    {
        voting-power: uint,
        is-active: bool
    }
)

;; Guardian registry for multi-sig approvals
(define-map guardians
    principal
    {
        is-active: bool,
        joined-at: uint
    }
)

;; Proposal structure
(define-map proposals
    uint
    {
        proposer: principal,
        title: (string-ascii 100),
        description: (string-ascii 500),
        recipient: principal,
        amount: uint,
        proposal-type: (string-ascii 20), ;; "spending" or "investment"
        start-block: uint,
        end-block: uint,
        yes-votes: uint,
        no-votes: uint,
        is-executed: bool,
        is-approved: bool,
        guardian-approvals: uint
    }
)

;; Track individual votes
(define-map votes
    {proposal-id: uint, voter: principal}
    {
        vote-amount: uint,
        vote-direction: bool ;; true = yes, false = no
    }
)

;; Track guardian approvals
(define-map guardian-approvals
    {proposal-id: uint, guardian: principal}
    bool
)

;; Escrow for approved proposals awaiting execution
(define-map escrow
    uint
    {
        amount: uint,
        is-released: bool,
        release-block: uint
    }
)

;; public functions
;;

;; Initialize voting power for a member
(define-public (register-voter (voter principal) (power uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> power u0) err-invalid-amount)
        (let
            (
                (current-power (get-voting-power voter))
            )
            (var-set total-voting-power (+ (- (var-get total-voting-power) current-power) power))
            (ok (map-set voters voter {voting-power: power, is-active: true}))
        )
    )
)

;; Add a guardian
(define-public (add-guardian (guardian principal))
    (let
        (
            (current-height stacks-block-height)
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-none (map-get? guardians guardian)) err-already-guardian)
        (map-set guardians guardian {is-active: true, joined-at: current-height})
        (var-set guardian-count (+ (var-get guardian-count) u1))
        (ok true)
    )
)

;; Remove a guardian
(define-public (remove-guardian (guardian principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-some (map-get? guardians guardian)) err-not-guardian)
        (map-set guardians guardian {is-active: false, joined-at: u0})
        (var-set guardian-count (- (var-get guardian-count) u1))
        (ok true)
    )
)

;; Create a new proposal
(define-public (create-proposal
    (title (string-ascii 100))
    (description (string-ascii 500))
    (recipient principal)
    (amount uint)
    (proposal-type (string-ascii 20))
    (duration uint))
    (let
        (
            (proposal-id (var-get proposal-nonce))
            (voter-data (unwrap! (map-get? voters tx-sender) err-unauthorized))
        )
        (asserts! (get is-active voter-data) err-unauthorized)
        (asserts! (> amount u0) err-invalid-amount)
        (asserts! (and (>= duration min-voting-duration) (<= duration max-voting-duration)) err-invalid-duration)

        (map-set proposals proposal-id {
            proposer: tx-sender,
            title: title,
            description: description,
            recipient: recipient,
            amount: amount,
            proposal-type: proposal-type,
            start-block: stacks-block-height,
            end-block: (+ stacks-block-height duration),
            yes-votes: u0,
            no-votes: u0,
            is-executed: false,
            is-approved: false,
            guardian-approvals: u0
        })

        (var-set proposal-nonce (+ proposal-id u1))
        (ok proposal-id)
    )
)

;; Cast a vote on a proposal
(define-public (cast-vote (proposal-id uint) (vote-direction bool))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
            (voter-data (unwrap! (map-get? voters tx-sender) err-unauthorized))
            (voting-power (get voting-power voter-data))
        )
        (asserts! (get is-active voter-data) err-unauthorized)
        (asserts! (< stacks-block-height (get end-block proposal)) err-voting-closed)
        (asserts! (is-none (map-get? votes {proposal-id: proposal-id, voter: tx-sender})) err-already-voted)

        ;; Record the vote
        (map-set votes {proposal-id: proposal-id, voter: tx-sender}
            {vote-amount: voting-power, vote-direction: vote-direction})

        ;; Update proposal vote counts
        (map-set proposals proposal-id
            (merge proposal {
                yes-votes: (if vote-direction
                    (+ (get yes-votes proposal) voting-power)
                    (get yes-votes proposal)),
                no-votes: (if vote-direction
                    (get no-votes proposal)
                    (+ (get no-votes proposal) voting-power))
            })
        )

        (ok true)
    )
)

;; Guardian approves a proposal
(define-public (guardian-approve (proposal-id uint))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
            (guardian-data (unwrap! (map-get? guardians tx-sender) err-not-guardian))
        )
        (asserts! (get is-active guardian-data) err-not-guardian)
        (asserts! (>= stacks-block-height (get end-block proposal)) err-voting-active)
        (asserts! (is-none (map-get? guardian-approvals {proposal-id: proposal-id, guardian: tx-sender}))
            err-already-approved)

        ;; Check if proposal passed voting
        (asserts! (is-proposal-passed proposal-id) err-insufficient-votes)

        ;; Record guardian approval
        (map-set guardian-approvals {proposal-id: proposal-id, guardian: tx-sender} true)

        ;; Update proposal
        (let
            (
                (new-approval-count (+ (get guardian-approvals proposal) u1))
            )
            (map-set proposals proposal-id
                (merge proposal {
                    guardian-approvals: new-approval-count,
                    is-approved: (>= new-approval-count min-guardian-approvals)
                })
            )
            (ok true)
        )
    )
)

;; Execute an approved proposal (releases funds from escrow)
(define-public (execute-proposal (proposal-id uint))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
        )
        (asserts! (>= stacks-block-height (get end-block proposal)) err-voting-active)
        (asserts! (not (get is-executed proposal)) err-already-executed)
        (asserts! (get is-approved proposal) err-not-approved)
        (asserts! (>= (get guardian-approvals proposal) min-guardian-approvals) err-insufficient-guardians)

        ;; Transfer funds to recipient
        (match (as-contract (stx-transfer? (get amount proposal) tx-sender (get recipient proposal)))
            success
                (begin
                    ;; Mark as executed
                    (map-set proposals proposal-id (merge proposal {is-executed: true}))

                    ;; Record in escrow history
                    (map-set escrow proposal-id {
                        amount: (get amount proposal),
                        is-released: true,
                        release-block: stacks-block-height
                    })
                    (ok true)
                )
            error err-transfer-failed
        )
    )
)

;; Deposit funds to the treasury (anyone can deposit)
(define-public (deposit-to-treasury (amount uint))
    (begin
        (asserts! (> amount u0) err-invalid-amount)
        (match (stx-transfer? amount tx-sender (as-contract tx-sender))
            success (ok true)
            error err-transfer-failed
        )
    )
)

;; read only functions
;;

;; Get voting power of a voter
(define-read-only (get-voting-power (voter principal))
    (default-to u0
        (get voting-power (map-get? voters voter))
    )
)

;; Check if address is a guardian
(define-read-only (is-guardian (address principal))
    (match (map-get? guardians address)
        guardian-data (get is-active guardian-data)
        false
    )
)

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id)
)

;; Get vote for a specific voter on a proposal
(define-read-only (get-vote (proposal-id uint) (voter principal))
    (map-get? votes {proposal-id: proposal-id, voter: voter})
)

;; Check if a proposal has passed
(define-read-only (is-proposal-passed (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal
            (let
                (
                    (total-votes (+ (get yes-votes proposal) (get no-votes proposal)))
                    (quorum-required (/ (* (var-get total-voting-power) quorum-percentage) u100))
                    (approval-required (/ (* total-votes approval-threshold) u100))
                )
                (and
                    (>= total-votes quorum-required)
                    (>= (get yes-votes proposal) approval-required)
                    (>= stacks-block-height (get end-block proposal))
                )
            )
        false
    )
)

;; Get treasury balance
(define-read-only (get-treasury-balance)
    (stx-get-balance (as-contract tx-sender))
)

;; Get total voting power
(define-read-only (get-total-voting-power)
    (var-get total-voting-power)
)

;; Get guardian count
(define-read-only (get-guardian-count)
    (var-get guardian-count)
)

;; Get proposal count
(define-read-only (get-proposal-count)
    (var-get proposal-nonce)
)

;; Check if guardian has approved a proposal
(define-read-only (has-guardian-approved (proposal-id uint) (guardian principal))
    (default-to false (map-get? guardian-approvals {proposal-id: proposal-id, guardian: guardian}))
)

;; Get escrow details
(define-read-only (get-escrow (proposal-id uint))
    (map-get? escrow proposal-id)
)

;; Get proposal results summary
(define-read-only (get-proposal-results (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal
            (let
                (
                    (total-votes (+ (get yes-votes proposal) (get no-votes proposal)))
                    (yes-percentage (if (> total-votes u0)
                        (/ (* (get yes-votes proposal) u100) total-votes)
                        u0))
                )
                (some {
                    yes-votes: (get yes-votes proposal),
                    no-votes: (get no-votes proposal),
                    total-votes: total-votes,
                    yes-percentage: yes-percentage,
                    is-passed: (is-proposal-passed proposal-id),
                    is-executed: (get is-executed proposal),
                    guardian-approvals: (get guardian-approvals proposal)
                })
            )
        none
    )
)

;; private functions
;;
