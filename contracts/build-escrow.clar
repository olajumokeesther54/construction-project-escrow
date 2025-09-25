;; Construction Project Escrow Smart Contract - Build Escrow
;; Hold construction payments in escrow, release funds on milestone completion, and handle disputes

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u1))
(define-constant ERR_PROJECT_NOT_FOUND (err u2))
(define-constant ERR_MILESTONE_NOT_FOUND (err u3))
(define-constant ERR_INSUFFICIENT_FUNDS (err u4))
(define-constant ERR_INVALID_MILESTONE (err u5))
(define-constant ERR_ALREADY_COMPLETED (err u6))
(define-constant ERR_DISPUTE_ACTIVE (err u7))
(define-constant ERR_NOT_INSPECTOR (err u8))
(define-constant ERR_PAYMENT_FAILED (err u9))
(define-constant ERR_INVALID_AMOUNT (err u10))

;; Data Variables
(define-data-var next-project-id uint u1)
(define-data-var next-milestone-id uint u1)
(define-data-var next-dispute-id uint u1)
(define-data-var platform-fee-rate uint u25) ;; 0.25%

;; Data Maps
(define-map ConstructionProjects
  { project-id: uint }
  {
    client: principal,
    contractor: principal,
    project-name: (string-ascii 128),
    total-contract-value: uint,
    escrow-balance: uint,
    project-start-date: uint,
    expected-completion: uint,
    inspector: principal,
    status: (string-ascii 16), ;; active, completed, disputed, cancelled
    dispute-count: uint,
    completion-percentage: uint
  }
)

(define-map ProjectMilestones
  { milestone-id: uint }
  {
    project-id: uint,
    milestone-name: (string-ascii 64),
    description: (string-ascii 256),
    payment-amount: uint,
    expected-date: uint,
    completion-date: uint,
    inspector-verified: bool,
    client-approved: bool,
    contractor-submitted: bool,
    status: (string-ascii 16), ;; pending, submitted, verified, completed, disputed
    verification-notes: (string-ascii 256)
  }
)

(define-map ProjectDisputes
  { dispute-id: uint }
  {
    project-id: uint,
    milestone-id: uint,
    disputing-party: principal, ;; client or contractor
    dispute-reason: (string-ascii 256),
    dispute-amount: uint,
    filed-date: uint,
    resolution-date: uint,
    arbitrator: principal,
    resolution: (string-ascii 256),
    status: (string-ascii 16), ;; open, under-review, resolved, closed
    evidence: (list 5 (string-ascii 128))
  }
)

(define-map InspectorCertifications
  { inspector: principal }
  {
    name: (string-ascii 64),
    license-number: (string-ascii 32),
    specializations: (list 5 (string-ascii 32)),
    rating: uint, ;; 1-100
    projects-completed: uint,
    certification-date: uint,
    active: bool
  }
)

(define-map PaymentHistory
  { project-id: uint, payment-sequence: uint }
  {
    milestone-id: uint,
    amount-paid: uint,
    payment-date: uint,
    recipient: principal,
    payment-type: (string-ascii 32), ;; milestone, dispute-resolution, refund
    transaction-hash: (string-ascii 64)
  }
)

;; Private Functions
(define-private (is-project-stakeholder (project-id uint) (caller principal))
  (match (map-get? ConstructionProjects { project-id: project-id })
    project-data (or (is-eq caller (get client project-data))
                    (is-eq caller (get contractor project-data))
                    (is-eq caller (get inspector project-data))
                    (is-eq caller CONTRACT_OWNER))
    false
  )
)

(define-private (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-rate)) u10000)
)

(define-private (update-project-completion (project-id uint))
  (let (
    (completed-milestones (count-completed-milestones project-id))
    (total-milestones (count-total-milestones project-id))
    (completion-rate (if (> total-milestones u0)
                       (/ (* completed-milestones u100) total-milestones)
                       u0))
  )
    (match (map-get? ConstructionProjects { project-id: project-id })
      project-data (map-set ConstructionProjects
                     { project-id: project-id }
                     (merge project-data { completion-percentage: completion-rate }))
      false
    )
  )
)

(define-private (count-completed-milestones (project-id uint))
  ;; Simplified - would iterate through milestones in a real implementation
  u1
)

(define-private (count-total-milestones (project-id uint))
  ;; Simplified - would count all milestones for project
  u1
)

;; Public Functions

;; Create Construction Project
(define-public (create-project
  (contractor principal)
  (project-name (string-ascii 128))
  (total-contract-value uint)
  (expected-completion uint)
  (inspector principal)
)
  (let (
    (project-id (var-get next-project-id))
    (current-time (unwrap-panic (get-block-info? time (- block-height u1))))
  )
    (asserts! (> total-contract-value u0) ERR_INVALID_AMOUNT)
    (map-set ConstructionProjects
      { project-id: project-id }
      {
        client: tx-sender,
        contractor: contractor,
        project-name: project-name,
        total-contract-value: total-contract-value,
        escrow-balance: u0,
        project-start-date: current-time,
        expected-completion: expected-completion,
        inspector: inspector,
        status: "active",
        dispute-count: u0,
        completion-percentage: u0
      }
    )
    (var-set next-project-id (+ project-id u1))
    (ok project-id)
  )
)

;; Fund Project Escrow
(define-public (fund-escrow (project-id uint) (amount uint))
  (let (
    (project-data (unwrap! (map-get? ConstructionProjects { project-id: project-id }) ERR_PROJECT_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (get client project-data)) ERR_UNAUTHORIZED)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set ConstructionProjects
      { project-id: project-id }
      (merge project-data { escrow-balance: (+ (get escrow-balance project-data) amount) })
    )
    (ok true)
  )
)

;; Create Milestone
(define-public (create-milestone
  (project-id uint)
  (milestone-name (string-ascii 64))
  (description (string-ascii 256))
  (payment-amount uint)
  (expected-date uint)
)
  (let (
    (milestone-id (var-get next-milestone-id))
    (project-data (unwrap! (map-get? ConstructionProjects { project-id: project-id }) ERR_PROJECT_NOT_FOUND))
  )
    (asserts! (or (is-eq tx-sender (get client project-data)) (is-eq tx-sender (get contractor project-data))) ERR_UNAUTHORIZED)
    (asserts! (> payment-amount u0) ERR_INVALID_AMOUNT)
    (map-set ProjectMilestones
      { milestone-id: milestone-id }
      {
        project-id: project-id,
        milestone-name: milestone-name,
        description: description,
        payment-amount: payment-amount,
        expected-date: expected-date,
        completion-date: u0,
        inspector-verified: false,
        client-approved: false,
        contractor-submitted: false,
        status: "pending",
        verification-notes: ""
      }
    )
    (var-set next-milestone-id (+ milestone-id u1))
    (ok milestone-id)
  )
)

;; Submit Milestone for Review
(define-public (submit-milestone (milestone-id uint))
  (let (
    (milestone-data (unwrap! (map-get? ProjectMilestones { milestone-id: milestone-id }) ERR_MILESTONE_NOT_FOUND))
    (project-data (unwrap! (map-get? ConstructionProjects { project-id: (get project-id milestone-data) }) ERR_PROJECT_NOT_FOUND))
    (current-time (unwrap-panic (get-block-info? time (- block-height u1))))
  )
    (asserts! (is-eq tx-sender (get contractor project-data)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status milestone-data) "pending") ERR_ALREADY_COMPLETED)
    (map-set ProjectMilestones
      { milestone-id: milestone-id }
      (merge milestone-data {
        contractor-submitted: true,
        completion-date: current-time,
        status: "submitted"
      })
    )
    (ok true)
  )
)

;; Inspector Verification
(define-public (verify-milestone (milestone-id uint) (approved bool) (notes (string-ascii 256)))
  (let (
    (milestone-data (unwrap! (map-get? ProjectMilestones { milestone-id: milestone-id }) ERR_MILESTONE_NOT_FOUND))
    (project-data (unwrap! (map-get? ConstructionProjects { project-id: (get project-id milestone-data) }) ERR_PROJECT_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (get inspector project-data)) ERR_NOT_INSPECTOR)
    (asserts! (is-eq (get status milestone-data) "submitted") ERR_INVALID_MILESTONE)
    (map-set ProjectMilestones
      { milestone-id: milestone-id }
      (merge milestone-data {
        inspector-verified: approved,
        verification-notes: notes,
        status: (if approved "verified" "disputed")
      })
    )
    (if approved
      (process-milestone-payment milestone-id)
      (ok false)
    )
  )
)

;; Process Milestone Payment
(define-private (process-milestone-payment (milestone-id uint))
  (let (
    (milestone-data (unwrap-panic (map-get? ProjectMilestones { milestone-id: milestone-id })))
    (project-data (unwrap-panic (map-get? ConstructionProjects { project-id: (get project-id milestone-data) })))
    (payment-amount (get payment-amount milestone-data))
    (platform-fee (calculate-platform-fee payment-amount))
    (contractor-payment (- payment-amount platform-fee))
  )
    (asserts! (>= (get escrow-balance project-data) payment-amount) ERR_INSUFFICIENT_FUNDS)
    ;; Transfer payment to contractor
    (try! (as-contract (stx-transfer? contractor-payment tx-sender (get contractor project-data))))
    ;; Transfer platform fee
    (try! (as-contract (stx-transfer? platform-fee tx-sender CONTRACT_OWNER)))
    ;; Update project escrow balance
    (map-set ConstructionProjects
      { project-id: (get project-id milestone-data) }
      (merge project-data { escrow-balance: (- (get escrow-balance project-data) payment-amount) })
    )
    ;; Update milestone status
    (map-set ProjectMilestones
      { milestone-id: milestone-id }
      (merge milestone-data {
        client-approved: true,
        status: "completed"
      })
    )
    ;; Update project completion
    (update-project-completion (get project-id milestone-data))
    (ok true)
  )
)

;; File Dispute
(define-public (file-dispute
  (project-id uint)
  (milestone-id uint)
  (dispute-reason (string-ascii 256))
  (dispute-amount uint)
)
  (let (
    (dispute-id (var-get next-dispute-id))
    (project-data (unwrap! (map-get? ConstructionProjects { project-id: project-id }) ERR_PROJECT_NOT_FOUND))
    (current-time (unwrap-panic (get-block-info? time (- block-height u1))))
  )
    (asserts! (or (is-eq tx-sender (get client project-data)) (is-eq tx-sender (get contractor project-data))) ERR_UNAUTHORIZED)
    (map-set ProjectDisputes
      { dispute-id: dispute-id }
      {
        project-id: project-id,
        milestone-id: milestone-id,
        disputing-party: tx-sender,
        dispute-reason: dispute-reason,
        dispute-amount: dispute-amount,
        filed-date: current-time,
        resolution-date: u0,
        arbitrator: CONTRACT_OWNER, ;; Default arbitrator
        resolution: "",
        status: "open",
        evidence: (list)
      }
    )
    ;; Update project status
    (map-set ConstructionProjects
      { project-id: project-id }
      (merge project-data {
        status: "disputed",
        dispute-count: (+ (get dispute-count project-data) u1)
      })
    )
    (var-set next-dispute-id (+ dispute-id u1))
    (ok dispute-id)
  )
)

;; Resolve Dispute
(define-public (resolve-dispute
  (dispute-id uint)
  (resolution (string-ascii 256))
  (award-to-client uint)
  (award-to-contractor uint)
)
  (let (
    (dispute-data (unwrap! (map-get? ProjectDisputes { dispute-id: dispute-id }) ERR_DISPUTE_ACTIVE))
    (project-data (unwrap! (map-get? ConstructionProjects { project-id: (get project-id dispute-data) }) ERR_PROJECT_NOT_FOUND))
    (current-time (unwrap-panic (get-block-info? time (- block-height u1))))
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED) ;; Only arbitrator can resolve
    (asserts! (is-eq (get status dispute-data) "open") ERR_ALREADY_COMPLETED)
    ;; Process payments if any
    (if (> award-to-client u0)
      (try! (as-contract (stx-transfer? award-to-client tx-sender (get client project-data))))
      true
    )
    (if (> award-to-contractor u0)
      (try! (as-contract (stx-transfer? award-to-contractor tx-sender (get contractor project-data))))
      true
    )
    ;; Update dispute record
    (map-set ProjectDisputes
      { dispute-id: dispute-id }
      (merge dispute-data {
        resolution: resolution,
        resolution-date: current-time,
        status: "resolved"
      })
    )
    ;; Update project status
    (map-set ConstructionProjects
      { project-id: (get project-id dispute-data) }
      (merge project-data { status: "active" })
    )
    (ok true)
  )
)

;; Register Inspector
(define-public (register-inspector
  (name (string-ascii 64))
  (license-number (string-ascii 32))
  (specializations (list 5 (string-ascii 32)))
)
  (let (
    (current-time (unwrap-panic (get-block-info? time (- block-height u1))))
  )
    (map-set InspectorCertifications
      { inspector: tx-sender }
      {
        name: name,
        license-number: license-number,
        specializations: specializations,
        rating: u85, ;; Default rating
        projects-completed: u0,
        certification-date: current-time,
        active: true
      }
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get Project Details
(define-read-only (get-project (project-id uint))
  (map-get? ConstructionProjects { project-id: project-id })
)

;; Get Milestone Details
(define-read-only (get-milestone (milestone-id uint))
  (map-get? ProjectMilestones { milestone-id: milestone-id })
)

;; Get Dispute Details
(define-read-only (get-dispute (dispute-id uint))
  (map-get? ProjectDisputes { dispute-id: dispute-id })
)

;; Get Inspector Certification
(define-read-only (get-inspector (inspector principal))
  (map-get? InspectorCertifications { inspector: inspector })
)

;; Get Platform Fee Rate
(define-read-only (get-platform-fee-rate)
  (var-get platform-fee-rate)
)

;; Get Project Count
(define-read-only (get-project-count)
  (- (var-get next-project-id) u1)
)

;; Get Milestone Count
(define-read-only (get-milestone-count)
  (- (var-get next-milestone-id) u1)
)

;; Update Platform Fee (Owner Only)
(define-public (update-platform-fee (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (<= new-rate u500) ERR_INVALID_AMOUNT) ;; Max 5%
    (var-set platform-fee-rate new-rate)
    (ok true)
  )
)


;; title: build-escrow
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

