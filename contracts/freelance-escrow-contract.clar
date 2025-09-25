;; Freelance Escrow Contract
;; Manage project agreements, milestone-based payments, dispute resolution, and reputation scoring

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u5001))
(define-constant ERR-PROJECT-NOT-FOUND (err u5002))
(define-constant ERR-INSUFFICIENT-FUNDS (err u5003))
(define-constant ERR-INVALID-STATUS (err u5004))
(define-constant ERR-MILESTONE-NOT-FOUND (err u5005))
(define-constant ERR-ALREADY-COMPLETED (err u5006))
(define-constant ERR-DISPUTE-EXISTS (err u5007))
(define-constant ERR-INVALID-RATING (err u5008))
(define-constant ERR-FREELANCER-NOT-ASSIGNED (err u5009))
(define-constant ERR-DEADLINE-PASSED (err u5010))

;; Project Status
(define-constant STATUS-OPEN u1)
(define-constant STATUS-ASSIGNED u2)
(define-constant STATUS-IN-PROGRESS u3)
(define-constant STATUS-COMPLETED u4)
(define-constant STATUS-DISPUTED u5)
(define-constant STATUS-CANCELLED u6)

;; Milestone Status
(define-constant MILESTONE-PENDING u1)
(define-constant MILESTONE-COMPLETED u2)
(define-constant MILESTONE-APPROVED u3)
(define-constant MILESTONE-DISPUTED u4)

;; Dispute Status
(define-constant DISPUTE-OPEN u1)
(define-constant DISPUTE-RESOLVED u2)
(define-constant DISPUTE-CLOSED u3)

;; Data Variables
(define-data-var next-project-id uint u1)
(define-data-var next-milestone-id uint u1)
(define-data-var next-dispute-id uint u1)
(define-data-var platform-fee-rate uint u250) ;; 2.5% platform fee
(define-data-var contract-owner principal tx-sender)

;; Project Structure
(define-map projects
    { project-id: uint }
    {
        client: principal,
        freelancer: (optional principal),
        title: (string-ascii 256),
        description: (string-ascii 1024),
        budget: uint,
        deadline: uint,
        status: uint,
        created-at: uint,
        total-milestones: uint,
        completed-milestones: uint
    }
)

;; Milestone Structure
(define-map milestones
    { milestone-id: uint }
    {
        project-id: uint,
        description: (string-ascii 512),
        amount: uint,
        deadline: uint,
        status: uint,
        completed-at: (optional uint),
        approved-at: (optional uint)
    }
)

;; Escrow Holdings
(define-map escrow-funds
    { project-id: uint }
    {
        total-amount: uint,
        released-amount: uint,
        pending-amount: uint
    }
)

;; Bids for projects
(define-map project-bids
    { project-id: uint, freelancer: principal }
    {
        bid-amount: uint,
        proposed-deadline: uint,
        proposal: (string-ascii 512),
        submitted-at: uint
    }
)

;; User reputation system
(define-map user-reputation
    { user: principal }
    {
        total-projects: uint,
        completed-projects: uint,
        average-rating: uint,
        total-earned: uint,
        total-disputes: uint
    }
)

;; Project ratings
(define-map project-ratings
    { project-id: uint }
    {
        client-rating: (optional uint),
        freelancer-rating: (optional uint),
        client-review: (optional (string-ascii 512)),
        freelancer-review: (optional (string-ascii 512))
    }
)

;; Dispute management
(define-map disputes
    { dispute-id: uint }
    {
        project-id: uint,
        initiated-by: principal,
        reason: (string-ascii 512),
        status: uint,
        created-at: uint,
        resolved-at: (optional uint),
        resolution: (optional (string-ascii 512))
    }
)

;; Skills registry
(define-map freelancer-skills
    { freelancer: principal, skill: (string-ascii 64) }
    {
        proficiency-level: uint,
        verified: bool,
        projects-completed: uint
    }
)

;; Public Functions

;; Create a new project
(define-public (create-project (title (string-ascii 256)) (description (string-ascii 1024)) (budget uint) (deadline uint))
    (let
        (
            (project-id (var-get next-project-id))
        )
        (asserts! (> budget u0) ERR-INSUFFICIENT-FUNDS)
        (asserts! (> deadline block-height) ERR-DEADLINE-PASSED)
        (asserts! (> (len title) u0) ERR-INVALID-STATUS)
        
        ;; Create project
        (map-set projects
            { project-id: project-id }
            {
                client: tx-sender,
                freelancer: none,
                title: title,
                description: description,
                budget: budget,
                deadline: deadline,
                status: STATUS-OPEN,
                created-at: block-height,
                total-milestones: u0,
                completed-milestones: u0
            }
        )
        
        ;; Initialize escrow
        (map-set escrow-funds
            { project-id: project-id }
            {
                total-amount: u0,
                released-amount: u0,
                pending-amount: u0
            }
        )
        
        ;; Increment counter
        (var-set next-project-id (+ project-id u1))
        
        (ok project-id)
    )
)

;; Submit a bid for a project
(define-public (submit-bid (project-id uint) (bid-amount uint) (proposed-deadline uint) (proposal (string-ascii 512)))
    (let
        (
            (project-data (unwrap! (map-get? projects { project-id: project-id }) ERR-PROJECT-NOT-FOUND))
        )
        (asserts! (is-eq (get status project-data) STATUS-OPEN) ERR-INVALID-STATUS)
        (asserts! (not (is-eq tx-sender (get client project-data))) ERR-NOT-AUTHORIZED)
        (asserts! (> bid-amount u0) ERR-INSUFFICIENT-FUNDS)
        (asserts! (> proposed-deadline block-height) ERR-DEADLINE-PASSED)
        
        ;; Create bid
        (map-set project-bids
            { project-id: project-id, freelancer: tx-sender }
            {
                bid-amount: bid-amount,
                proposed-deadline: proposed-deadline,
                proposal: proposal,
                submitted-at: block-height
            }
        )
        
        (ok true)
    )
)

;; Assign project to freelancer
(define-public (assign-project (project-id uint) (freelancer principal) (escrow-amount uint))
    (let
        (
            (project-data (unwrap! (map-get? projects { project-id: project-id }) ERR-PROJECT-NOT-FOUND))
            (bid-data (unwrap! (map-get? project-bids { project-id: project-id, freelancer: freelancer }) ERR-FREELANCER-NOT-ASSIGNED))
        )
        (asserts! (is-eq tx-sender (get client project-data)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status project-data) STATUS-OPEN) ERR-INVALID-STATUS)
        (asserts! (>= escrow-amount (get bid-amount bid-data)) ERR-INSUFFICIENT-FUNDS)
        
        ;; Update project status
        (map-set projects
            { project-id: project-id }
            (merge project-data {
                freelancer: (some freelancer),
                status: STATUS-ASSIGNED,
                budget: (get bid-amount bid-data),
                deadline: (get proposed-deadline bid-data)
            })
        )
        
        ;; Update escrow
        (map-set escrow-funds
            { project-id: project-id }
            {
                total-amount: escrow-amount,
                released-amount: u0,
                pending-amount: escrow-amount
            }
        )
        
        (ok true)
    )
)

;; Create milestone
(define-public (create-milestone (project-id uint) (description (string-ascii 512)) (amount uint) (milestone-deadline uint))
    (let
        (
            (project-data (unwrap! (map-get? projects { project-id: project-id }) ERR-PROJECT-NOT-FOUND))
            (milestone-id (var-get next-milestone-id))
        )
        (asserts! (is-eq tx-sender (get client project-data)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status project-data) STATUS-ASSIGNED) ERR-INVALID-STATUS)
        (asserts! (> amount u0) ERR-INSUFFICIENT-FUNDS)
        (asserts! (> milestone-deadline block-height) ERR-DEADLINE-PASSED)
        
        ;; Create milestone
        (map-set milestones
            { milestone-id: milestone-id }
            {
                project-id: project-id,
                description: description,
                amount: amount,
                deadline: milestone-deadline,
                status: MILESTONE-PENDING,
                completed-at: none,
                approved-at: none
            }
        )
        
        ;; Update project milestone count
        (map-set projects
            { project-id: project-id }
            (merge project-data { total-milestones: (+ (get total-milestones project-data) u1) })
        )
        
        ;; Increment counter
        (var-set next-milestone-id (+ milestone-id u1))
        
        (ok milestone-id)
    )
)

;; Mark milestone as completed by freelancer
(define-public (complete-milestone (milestone-id uint))
    (let
        (
            (milestone-data (unwrap! (map-get? milestones { milestone-id: milestone-id }) ERR-MILESTONE-NOT-FOUND))
            (project-data (unwrap! (map-get? projects { project-id: (get project-id milestone-data) }) ERR-PROJECT-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (unwrap! (get freelancer project-data) ERR-FREELANCER-NOT-ASSIGNED)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status milestone-data) MILESTONE-PENDING) ERR-ALREADY-COMPLETED)
        
        ;; Update milestone status
        (map-set milestones
            { milestone-id: milestone-id }
            (merge milestone-data {
                status: MILESTONE-COMPLETED,
                completed-at: (some block-height)
            })
        )
        
        (ok true)
    )
)

;; Approve milestone and release payment
(define-public (approve-milestone (milestone-id uint))
    (let
        (
            (milestone-data (unwrap! (map-get? milestones { milestone-id: milestone-id }) ERR-MILESTONE-NOT-FOUND))
            (project-data (unwrap! (map-get? projects { project-id: (get project-id milestone-data) }) ERR-PROJECT-NOT-FOUND))
            (escrow-data (unwrap! (map-get? escrow-funds { project-id: (get project-id milestone-data) }) ERR-PROJECT-NOT-FOUND))
            (platform-fee (/ (* (get amount milestone-data) (var-get platform-fee-rate)) u10000))
            (freelancer-payment (- (get amount milestone-data) platform-fee))
        )
        (asserts! (is-eq tx-sender (get client project-data)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status milestone-data) MILESTONE-COMPLETED) ERR-INVALID-STATUS)
        
        ;; Update milestone
        (map-set milestones
            { milestone-id: milestone-id }
            (merge milestone-data {
                status: MILESTONE-APPROVED,
                approved-at: (some block-height)
            })
        )
        
        ;; Update escrow
        (map-set escrow-funds
            { project-id: (get project-id milestone-data) }
            (merge escrow-data {
                released-amount: (+ (get released-amount escrow-data) (get amount milestone-data)),
                pending-amount: (- (get pending-amount escrow-data) (get amount milestone-data))
            })
        )
        
        ;; Update project completed milestones
        (map-set projects
            { project-id: (get project-id milestone-data) }
            (merge project-data { completed-milestones: (+ (get completed-milestones project-data) u1) })
        )
        
        (ok { payment: freelancer-payment, fee: platform-fee })
    )
)

;; Submit project rating
(define-public (submit-rating (project-id uint) (rating uint) (is-client bool))
    (let
        (
            (project-data (unwrap! (map-get? projects { project-id: project-id }) ERR-PROJECT-NOT-FOUND))
            (current-rating (default-to
                { client-rating: none, freelancer-rating: none, client-review: none, freelancer-review: none }
                (map-get? project-ratings { project-id: project-id })))
        )
        (asserts! (and (>= rating u1) (<= rating u5)) ERR-INVALID-RATING)
        (asserts! (is-eq (get status project-data) STATUS-COMPLETED) ERR-INVALID-STATUS)
        
        (if is-client
            (begin
                (asserts! (is-eq tx-sender (get client project-data)) ERR-NOT-AUTHORIZED)
                (map-set project-ratings
                    { project-id: project-id }
                    (merge current-rating { client-rating: (some rating) })
                )
            )
            (begin
                (asserts! (is-eq tx-sender (unwrap! (get freelancer project-data) ERR-FREELANCER-NOT-ASSIGNED)) ERR-NOT-AUTHORIZED)
                (map-set project-ratings
                    { project-id: project-id }
                    (merge current-rating { freelancer-rating: (some rating) })
                )
            )
        )
        
        (ok true)
    )
)

;; Initiate dispute
(define-public (initiate-dispute (project-id uint) (reason (string-ascii 512)))
    (let
        (
            (project-data (unwrap! (map-get? projects { project-id: project-id }) ERR-PROJECT-NOT-FOUND))
            (dispute-id (var-get next-dispute-id))
        )
        (asserts! (or (is-eq tx-sender (get client project-data))
                     (is-eq tx-sender (unwrap! (get freelancer project-data) ERR-FREELANCER-NOT-ASSIGNED)))
                 ERR-NOT-AUTHORIZED)
        (asserts! (not (is-eq (get status project-data) STATUS-DISPUTED)) ERR-DISPUTE-EXISTS)
        
        ;; Create dispute
        (map-set disputes
            { dispute-id: dispute-id }
            {
                project-id: project-id,
                initiated-by: tx-sender,
                reason: reason,
                status: DISPUTE-OPEN,
                created-at: block-height,
                resolved-at: none,
                resolution: none
            }
        )
        
        ;; Update project status
        (map-set projects
            { project-id: project-id }
            (merge project-data { status: STATUS-DISPUTED })
        )
        
        ;; Increment counter
        (var-set next-dispute-id (+ dispute-id u1))
        
        (ok dispute-id)
    )
)

;; Complete project
(define-public (complete-project (project-id uint))
    (let
        (
            (project-data (unwrap! (map-get? projects { project-id: project-id }) ERR-PROJECT-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get client project-data)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status project-data) STATUS-IN-PROGRESS) ERR-INVALID-STATUS)
        (asserts! (is-eq (get completed-milestones project-data) (get total-milestones project-data)) ERR-INVALID-STATUS)
        
        ;; Update project status
        (map-set projects
            { project-id: project-id }
            (merge project-data { status: STATUS-COMPLETED })
        )
        
        (ok true)
    )
)

;; Read-only functions

;; Get project information
(define-read-only (get-project-info (project-id uint))
    (map-get? projects { project-id: project-id })
)

;; Get milestone information
(define-read-only (get-milestone-info (milestone-id uint))
    (map-get? milestones { milestone-id: milestone-id })
)

;; Get user reputation
(define-read-only (get-user-reputation (user principal))
    (map-get? user-reputation { user: user })
)

;; Get project bid
(define-read-only (get-project-bid (project-id uint) (freelancer principal))
    (map-get? project-bids { project-id: project-id, freelancer: freelancer })
)

;; Get project ratings
(define-read-only (get-project-ratings (project-id uint))
    (map-get? project-ratings { project-id: project-id })
)

;; Get escrow information
(define-read-only (get-escrow-info (project-id uint))
    (map-get? escrow-funds { project-id: project-id })
)

;; Get dispute information
(define-read-only (get-dispute-info (dispute-id uint))
    (map-get? disputes { dispute-id: dispute-id })
)

;; Get freelancer skills
(define-read-only (get-freelancer-skills (freelancer principal) (skill (string-ascii 64)))
    (map-get? freelancer-skills { freelancer: freelancer, skill: skill })
)

;; Get platform statistics
(define-read-only (get-platform-stats)
    {
        total-projects: (- (var-get next-project-id) u1),
        total-milestones: (- (var-get next-milestone-id) u1),
        total-disputes: (- (var-get next-dispute-id) u1),
        platform-fee-rate: (var-get platform-fee-rate)
    }
)

;; Get contract owner
(define-read-only (get-contract-owner)
    (var-get contract-owner)
)
