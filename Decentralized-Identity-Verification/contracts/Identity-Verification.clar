;; Decentralized Identity Verification for Freelancers
;; A blockchain-based platform for verifiable reputation scores and milestone-based payments

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_FREELANCER (err u101))
(define-constant ERR_INVALID_CLIENT (err u102))
(define-constant ERR_INVALID_PROJECT (err u103))
(define-constant ERR_INVALID_MILESTONE (err u104))
(define-constant ERR_INSUFFICIENT_FUNDS (err u105))
(define-constant ERR_ALREADY_DISPUTED (err u106))
(define-constant ERR_DISPUTE_EXPIRED (err u107))
(define-constant ERR_INVALID_RATING (err u108))
(define-constant ERR_MILESTONE_NOT_COMPLETED (err u109))
(define-constant ERR_PAYMENT_ALREADY_RELEASED (err u110))

;; Data Variables
(define-data-var contract-active bool true)
(define-data-var dispute-fee uint u1000000) ;; 1 STX in microSTX
(define-data-var platform-fee-percentage uint u250) ;; 2.5%

;; Data Maps
(define-map freelancers
  principal
  {
    reputation-score: uint,
    total-projects: uint,
    completed-projects: uint,
    total-earnings: uint,
    verification-status: bool,
    registration-block: uint
  }
)

(define-map clients
  principal
  {
    total-projects: uint,
    active-projects: uint,
    reputation-score: uint,
    registration-block: uint
  }
)

(define-map projects
  uint
  {
    client: principal,
    freelancer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    total-amount: uint,
    milestone-count: uint,
    created-at: uint,
    status: (string-ascii 20), ;; "active", "completed", "disputed", "cancelled"
    completion-rating: uint
  }
)

(define-map milestones
  {project-id: uint, milestone-id: uint}
  {
    description: (string-ascii 200),
    amount: uint,
    deadline: uint,
    status: (string-ascii 20), ;; "pending", "completed", "paid", "disputed"
    completion-proof: (string-ascii 300),
    client-approval: bool,
    payment-released: bool
  }
)

(define-map disputes
  uint
  {
    project-id: uint,
    milestone-id: uint,
    initiator: principal,
    reason: (string-ascii 300),
    status: (string-ascii 20), ;; "pending", "resolved", "cancelled"
    created-at: uint,
    resolution: (string-ascii 300),
    winner: (optional principal)
  }
)

(define-map escrow-balances
  {project-id: uint, milestone-id: uint}
  uint
)

;; Data Variables for counters
(define-data-var next-project-id uint u1)
(define-data-var next-dispute-id uint u1)

;; Helper Functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT_OWNER)
)

(define-private (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-percentage)) u10000)
)

(define-private (update-reputation-score (user principal) (rating uint) (is-freelancer bool))
  (let ((current-data (if is-freelancer
                         (default-to {reputation-score: u0, total-projects: u0, completed-projects: u0, total-earnings: u0, verification-status: false, registration-block: u0}
                                    (map-get? freelancers user))
                         (default-to {total-projects: u0, active-projects: u0, reputation-score: u0, registration-block: u0}
                                    (map-get? clients user)))))
    (let ((current-score (if is-freelancer
                            (get reputation-score current-data)
                            (get reputation-score current-data)))
          (total-projects (if is-freelancer
                             (get total-projects current-data)
                             (get total-projects current-data))))
      (let ((new-score (if (is-eq total-projects u0)
                          rating
                          (/ (+ (* current-score total-projects) rating) (+ total-projects u1)))))
        new-score))))

;; Public Functions

;; Register as a freelancer
(define-public (register-freelancer)
  (let ((existing-freelancer (map-get? freelancers tx-sender)))
    (if (is-some existing-freelancer)
        (err u111) ;; Already registered
        (begin
          (map-set freelancers tx-sender {
            reputation-score: u0,
            total-projects: u0,
            completed-projects: u0,
            total-earnings: u0,
            verification-status: false,
            registration-block: block-height
          })
          (ok true)))))

;; Register as a client
(define-public (register-client)
  (let ((existing-client (map-get? clients tx-sender)))
    (if (is-some existing-client)
        (err u112) ;; Already registered
        (begin
          (map-set clients tx-sender {
            total-projects: u0,
            active-projects: u0,
            reputation-score: u0,
            registration-block: block-height
          })
          (ok true)))))

;; Create a new project
(define-public (create-project (freelancer principal) (title (string-ascii 100)) (description (string-ascii 500)) (total-amount uint) (milestone-count uint))
  (let ((project-id (var-get next-project-id))
        (client-data (map-get? clients tx-sender)))
    (asserts! (is-some client-data) ERR_INVALID_CLIENT)
    (asserts! (is-some (map-get? freelancers freelancer)) ERR_INVALID_FREELANCER)
    (asserts! (> total-amount u0) (err u113))
    (asserts! (> milestone-count u0) (err u114))
    (begin
      (map-set projects project-id {
        client: tx-sender,
        freelancer: freelancer,
        title: title,
        description: description,
        total-amount: total-amount,
        milestone-count: milestone-count,
        created-at: block-height,
        status: "active",
        completion-rating: u0
      })
      (var-set next-project-id (+ project-id u1))
      (ok project-id))))

;; Create milestone for a project
(define-public (create-milestone (project-id uint) (milestone-id uint) (description (string-ascii 200)) (amount uint) (deadline uint))
  (let ((project-data (map-get? projects project-id)))
    (asserts! (is-some project-data) ERR_INVALID_PROJECT)
    (asserts! (is-eq tx-sender (get client (unwrap-panic project-data))) ERR_UNAUTHORIZED)
    (asserts! (> amount u0) (err u115))
    (begin
      (map-set milestones {project-id: project-id, milestone-id: milestone-id} {
        description: description,
        amount: amount,
        deadline: deadline,
        status: "pending",
        completion-proof: "",
        client-approval: false,
        payment-released: false
      })
      (ok true))))

;; Fund milestone escrow
(define-public (fund-milestone (project-id uint) (milestone-id uint) (amount uint))
  (let ((project-data (map-get? projects project-id))
        (milestone-data (map-get? milestones {project-id: project-id, milestone-id: milestone-id})))
    (asserts! (is-some project-data) ERR_INVALID_PROJECT)
    (asserts! (is-some milestone-data) ERR_INVALID_MILESTONE)
    (asserts! (is-eq tx-sender (get client (unwrap-panic project-data))) ERR_UNAUTHORIZED)
    (asserts! (>= amount (get amount (unwrap-panic milestone-data))) ERR_INSUFFICIENT_FUNDS)
    (begin
      (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
      (map-set escrow-balances {project-id: project-id, milestone-id: milestone-id} amount)
      (ok true))))

;; Submit milestone completion
(define-public (submit-milestone-completion (project-id uint) (milestone-id uint) (completion-proof (string-ascii 300)))
  (let ((project-data (map-get? projects project-id))
        (milestone-data (map-get? milestones {project-id: project-id, milestone-id: milestone-id})))
    (asserts! (is-some project-data) ERR_INVALID_PROJECT)
    (asserts! (is-some milestone-data) ERR_INVALID_MILESTONE)
    (asserts! (is-eq tx-sender (get freelancer (unwrap-panic project-data))) ERR_UNAUTHORIZED)
    (begin
      (map-set milestones {project-id: project-id, milestone-id: milestone-id}
        (merge (unwrap-panic milestone-data) {
          status: "completed",
          completion-proof: completion-proof
        }))
      (ok true))))

;; Approve milestone completion
(define-public (approve-milestone (project-id uint) (milestone-id uint) (rating uint))
  (let ((project-data (map-get? projects project-id))
        (milestone-data (map-get? milestones {project-id: project-id, milestone-id: milestone-id})))
    (asserts! (is-some project-data) ERR_INVALID_PROJECT)
    (asserts! (is-some milestone-data) ERR_INVALID_MILESTONE)
    (asserts! (is-eq tx-sender (get client (unwrap-panic project-data))) ERR_UNAUTHORIZED)
    (asserts! (and (>= rating u1) (<= rating u5)) ERR_INVALID_RATING)
    (begin
      (map-set milestones {project-id: project-id, milestone-id: milestone-id}
        (merge (unwrap-panic milestone-data) {
          client-approval: true
        }))
      (try! (release-milestone-payment project-id milestone-id))
      (ok true))))

;; Release milestone payment
(define-public (release-milestone-payment (project-id uint) (milestone-id uint))
  (let ((project-data (map-get? projects project-id))
        (milestone-data (map-get? milestones {project-id: project-id, milestone-id: milestone-id}))
        (escrow-amount (default-to u0 (map-get? escrow-balances {project-id: project-id, milestone-id: milestone-id}))))
    (asserts! (is-some project-data) ERR_INVALID_PROJECT)
    (asserts! (is-some milestone-data) ERR_INVALID_MILESTONE)
    (asserts! (get client-approval (unwrap-panic milestone-data)) ERR_UNAUTHORIZED)
    (asserts! (not (get payment-released (unwrap-panic milestone-data))) ERR_PAYMENT_ALREADY_RELEASED)
    (let ((platform-fee (calculate-platform-fee escrow-amount))
          (freelancer-amount (- escrow-amount platform-fee))
          (freelancer (get freelancer (unwrap-panic project-data))))
      (begin
        (try! (as-contract (stx-transfer? freelancer-amount tx-sender freelancer)))
        (try! (as-contract (stx-transfer? platform-fee tx-sender CONTRACT_OWNER)))
        (map-set milestones {project-id: project-id, milestone-id: milestone-id}
          (merge (unwrap-panic milestone-data) {
            payment-released: true,
            status: "paid"
          }))
        (map-delete escrow-balances {project-id: project-id, milestone-id: milestone-id})
        (ok true)))))

;; Create dispute
(define-public (create-dispute (project-id uint) (milestone-id uint) (reason (string-ascii 300)))
  (let ((dispute-id (var-get next-dispute-id))
        (project-data (map-get? projects project-id))
        (milestone-data (map-get? milestones {project-id: project-id, milestone-id: milestone-id})))
    (asserts! (is-some project-data) ERR_INVALID_PROJECT)
    (asserts! (is-some milestone-data) ERR_INVALID_MILESTONE)
    (begin
      (try! (stx-transfer? (var-get dispute-fee) tx-sender (as-contract tx-sender)))
      (map-set disputes dispute-id {
        project-id: project-id,
        milestone-id: milestone-id,
        initiator: tx-sender,
        reason: reason,
        status: "pending",
        created-at: block-height,
        resolution: "",
        winner: none
      })
      (var-set next-dispute-id (+ dispute-id u1))
      (ok dispute-id))))

;; Resolve dispute (contract owner only)
(define-public (resolve-dispute (dispute-id uint) (winner principal) (resolution (string-ascii 300)))
  (let ((dispute-data (map-get? disputes dispute-id)))
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (is-some dispute-data) (err u116))
    (begin
      (map-set disputes dispute-id
        (merge (unwrap-panic dispute-data) {
          status: "resolved",
          resolution: resolution,
          winner: (some winner)
        }))
      (ok true))))

;; Read-only functions

(define-read-only (get-freelancer-profile (freelancer principal))
  (map-get? freelancers freelancer)
)

(define-read-only (get-client-profile (client principal))
  (map-get? clients client)
)

(define-read-only (get-project-details (project-id uint))
  (map-get? projects project-id)
)

(define-read-only (get-milestone-details (project-id uint) (milestone-id uint))
  (map-get? milestones {project-id: project-id, milestone-id: milestone-id})
)

(define-read-only (get-dispute-details (dispute-id uint))
  (map-get? disputes dispute-id)
)

(define-read-only (get-escrow-balance (project-id uint) (milestone-id uint))
  (map-get? escrow-balances {project-id: project-id, milestone-id: milestone-id})
)

(define-read-only (get-contract-stats)
  {
    next-project-id: (var-get next-project-id),
    next-dispute-id: (var-get next-dispute-id),
    platform-fee-percentage: (var-get platform-fee-percentage),
    dispute-fee: (var-get dispute-fee),
    contract-active: (var-get contract-active)
  }
)