;; Milestone-Based Escrow Payment System
;; Allows projects with multiple payment milestones and dispute resolution

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-invalid-milestone (err u104))
(define-constant err-already-exists (err u105))
(define-constant err-project-completed (err u106))
(define-constant err-project-cancelled (err u107))
(define-constant err-milestone-not-pending (err u108))
(define-constant err-milestone-already-approved (err u109))
(define-constant err-milestone-already-rejected (err u110))
(define-constant err-insufficient-funds (err u111))
(define-constant err-milestone-already-paid (err u112))
(define-constant err-cannot-cancel (err u113))
(define-constant err-dispute-active (err u114))
(define-constant err-no-dispute (err u115))
(define-constant err-invalid-status (err u116))

;; Project status
(define-constant status-active u1)
(define-constant status-completed u2)
(define-constant status-cancelled u3)
(define-constant status-disputed u4)

;; Milestone status
(define-constant milestone-pending u1)
(define-constant milestone-submitted u2)
(define-constant milestone-approved u3)
(define-constant milestone-rejected u4)
(define-constant milestone-paid u5)

;; Data Variables
(define-data-var project-nonce uint u0)
(define-data-var sequence-counter uint u0)

;; Data Maps
(define-map projects
  { project-id: uint }
  {
    client: principal,
    contractor: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    total-amount: uint,
    paid-amount: uint,
    milestone-count: uint,
    status: uint,
    created-at: uint,
    completed-at: (optional uint),
    arbiter: (optional principal)
  }
)

(define-map milestones
  { project-id: uint, milestone-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 300),
    amount: uint,
    status: uint,
    submitted-at: (optional uint),
    approved-at: (optional uint),
    paid-at: (optional uint),
    deliverable-hash: (optional (buff 32))
  }
)

(define-map disputes
  { project-id: uint }
  {
    raised-by: principal,
    reason: (string-ascii 500),
    raised-at: uint,
    resolved: bool,
    resolution: (optional (string-ascii 500)),
    resolved-at: (optional uint)
  }
)

(define-map project-funds
  { project-id: uint }
  { deposited-amount: uint }
)

(define-map user-projects
  { user: principal }
  { project-ids: (list 100 uint) }
)

;; Helper Functions
(define-private (increment-sequence)
  (let ((current (var-get sequence-counter)))
    (var-set sequence-counter (+ current u1))
    (+ current u1)
  )
)

(define-private (add-to-user-projects (user principal) (project-id uint))
  (let
    (
      (user-project-list (default-to { project-ids: (list) }
                          (map-get? user-projects { user: user })))
    )
    (map-set user-projects
      { user: user }
      { project-ids: (unwrap-panic (as-max-len?
                      (append (get project-ids user-project-list) project-id) u100)) }
    )
  )
)

;; Project Creation
(define-public (create-project
  (contractor principal)
  (title (string-ascii 100))
  (description (string-ascii 500))
  (total-amount uint)
  (arbiter (optional principal)))
  (let
    (
      (project-id (+ (var-get project-nonce) u1))
      (current-seq (increment-sequence))
    )
    (asserts! (> total-amount u0) err-invalid-amount)
    (asserts! (not (is-eq tx-sender contractor)) err-unauthorized)
    
    ;; Create project
    (map-set projects
      { project-id: project-id }
      {
        client: tx-sender,
        contractor: contractor,
        title: title,
        description: description,
        total-amount: total-amount,
        paid-amount: u0,
        milestone-count: u0,
        status: status-active,
        created-at: current-seq,
        completed-at: none,
        arbiter: arbiter
      }
    )
    
    ;; Initialize project funds
    (map-set project-funds
      { project-id: project-id }
      { deposited-amount: u0 }
    )
    
    ;; Add to user projects
    (add-to-user-projects tx-sender project-id)
    (add-to-user-projects contractor project-id)
    
    (var-set project-nonce project-id)
    (ok project-id)
  )
)

;; Add Milestone
(define-public (add-milestone
  (project-id uint)
  (title (string-ascii 100))
  (description (string-ascii 300))
  (amount uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (milestone-id (+ (get milestone-count project) u1))
    )
    (asserts! (is-eq tx-sender (get client project)) err-unauthorized)
    (asserts! (is-eq (get status project) status-active) err-project-completed)
    (asserts! (> amount u0) err-invalid-amount)
    
    ;; Create milestone
    (map-set milestones
      { project-id: project-id, milestone-id: milestone-id }
      {
        title: title,
        description: description,
        amount: amount,
        status: milestone-pending,
        submitted-at: none,
        approved-at: none,
        paid-at: none,
        deliverable-hash: none
      }
    )
    
    ;; Update project milestone count
    (map-set projects
      { project-id: project-id }
      (merge project { milestone-count: milestone-id })
    )
    
    (ok milestone-id)
  )
)

;; Deposit Funds to Escrow
(define-public (deposit-funds (project-id uint) (amount uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (funds (unwrap! (map-get? project-funds { project-id: project-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get client project)) err-unauthorized)
    (asserts! (is-eq (get status project) status-active) err-project-completed)
    (asserts! (> amount u0) err-invalid-amount)
    
    ;; Transfer funds to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update deposited amount
    (map-set project-funds
      { project-id: project-id }
      { deposited-amount: (+ (get deposited-amount funds) amount) }
    )
    
    (ok true)
  )
)

;; Submit Milestone (Contractor)
(define-public (submit-milestone
  (project-id uint)
  (milestone-id uint)
  (deliverable-hash (buff 32)))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (milestone (unwrap! (map-get? milestones 
                          { project-id: project-id, milestone-id: milestone-id })
                          err-not-found))
      (current-seq (increment-sequence))
    )
    (asserts! (is-eq tx-sender (get contractor project)) err-unauthorized)
    (asserts! (is-eq (get status project) status-active) err-project-completed)
    (asserts! (is-eq (get status milestone) milestone-pending) err-milestone-not-pending)
    
    ;; Update milestone status
    (map-set milestones
      { project-id: project-id, milestone-id: milestone-id }
      (merge milestone {
        status: milestone-submitted,
        submitted-at: (some current-seq),
        deliverable-hash: (some deliverable-hash)
      })
    )
    
    (ok true)
  )
)

;; Approve Milestone (Client)
(define-public (approve-milestone (project-id uint) (milestone-id uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (milestone (unwrap! (map-get? milestones 
                          { project-id: project-id, milestone-id: milestone-id })
                          err-not-found))
      (current-seq (increment-sequence))
    )
    (asserts! (is-eq tx-sender (get client project)) err-unauthorized)
    (asserts! (is-eq (get status project) status-active) err-project-completed)
    (asserts! (is-eq (get status milestone) milestone-submitted) err-milestone-not-pending)
    
    ;; Update milestone status
    (map-set milestones
      { project-id: project-id, milestone-id: milestone-id }
      (merge milestone {
        status: milestone-approved,
        approved-at: (some current-seq)
      })
    )
    
    (ok true)
  )
)

;; Reject Milestone (Client)
(define-public (reject-milestone 
  (project-id uint) 
  (milestone-id uint)
  (reason (string-ascii 300)))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (milestone (unwrap! (map-get? milestones 
                          { project-id: project-id, milestone-id: milestone-id })
                          err-not-found))
    )
    (asserts! (is-eq tx-sender (get client project)) err-unauthorized)
    (asserts! (is-eq (get status project) status-active) err-project-completed)
    (asserts! (is-eq (get status milestone) milestone-submitted) err-milestone-not-pending)
    
    ;; Update milestone status back to pending
    (map-set milestones
      { project-id: project-id, milestone-id: milestone-id }
      (merge milestone {
        status: milestone-pending,
        submitted-at: none,
        deliverable-hash: none
      })
    )
    
    (ok true)
  )
)

;; Release Payment for Milestone
(define-public (release-payment (project-id uint) (milestone-id uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (milestone (unwrap! (map-get? milestones 
                          { project-id: project-id, milestone-id: milestone-id })
                          err-not-found))
      (funds (unwrap! (map-get? project-funds { project-id: project-id }) err-not-found))
      (current-seq (increment-sequence))
    )
    (asserts! (is-eq tx-sender (get client project)) err-unauthorized)
    (asserts! (is-eq (get status project) status-active) err-project-completed)
    (asserts! (is-eq (get status milestone) milestone-approved) err-milestone-not-pending)
    (asserts! (>= (get deposited-amount funds) (get amount milestone)) err-insufficient-funds)
    
    ;; Transfer payment to contractor
    (try! (as-contract (stx-transfer? 
                        (get amount milestone) 
                        tx-sender 
                        (get contractor project))))
    
    ;; Update milestone status
    (map-set milestones
      { project-id: project-id, milestone-id: milestone-id }
      (merge milestone {
        status: milestone-paid,
        paid-at: (some current-seq)
      })
    )
    
    ;; Update project paid amount
    (map-set projects
      { project-id: project-id }
      (merge project {
        paid-amount: (+ (get paid-amount project) (get amount milestone))
      })
    )
    
    ;; Update deposited funds
    (map-set project-funds
      { project-id: project-id }
      { deposited-amount: (- (get deposited-amount funds) (get amount milestone)) }
    )
    
    (ok true)
  )
)

;; Raise Dispute
(define-public (raise-dispute (project-id uint) (reason (string-ascii 500)))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (current-seq (increment-sequence))
    )
    (asserts! 
      (or 
        (is-eq tx-sender (get client project))
        (is-eq tx-sender (get contractor project))
      )
      err-unauthorized
    )
    (asserts! (is-eq (get status project) status-active) err-project-completed)
    (asserts! (is-none (map-get? disputes { project-id: project-id })) err-dispute-active)
    
    ;; Create dispute
    (map-set disputes
      { project-id: project-id }
      {
        raised-by: tx-sender,
        reason: reason,
        raised-at: current-seq,
        resolved: false,
        resolution: none,
        resolved-at: none
      }
    )
    
    ;; Update project status
    (map-set projects
      { project-id: project-id }
      (merge project { status: status-disputed })
    )
    
    (ok true)
  )
)

;; Resolve Dispute (Arbiter)
(define-public (resolve-dispute 
  (project-id uint) 
  (resolution (string-ascii 500))
  (refund-to-client uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (dispute (unwrap! (map-get? disputes { project-id: project-id }) err-no-dispute))
      (funds (unwrap! (map-get? project-funds { project-id: project-id }) err-not-found))
      (current-seq (increment-sequence))
    )
    (asserts! 
      (is-some (get arbiter project))
      err-unauthorized
    )
    (asserts! 
      (is-eq tx-sender (unwrap-panic (get arbiter project)))
      err-unauthorized
    )
    (asserts! (not (get resolved dispute)) err-no-dispute)
    (asserts! (<= refund-to-client (get deposited-amount funds)) err-invalid-amount)
    
    ;; Refund to client if specified
    (if (> refund-to-client u0)
      (try! (as-contract (stx-transfer? refund-to-client tx-sender (get client project))))
      true
    )
    
    ;; Pay remaining to contractor
    (let ((remaining (- (get deposited-amount funds) refund-to-client)))
      (if (> remaining u0)
        (try! (as-contract (stx-transfer? remaining tx-sender (get contractor project))))
        true
      )
    )
    
    ;; Update dispute
    (map-set disputes
      { project-id: project-id }
      (merge dispute {
        resolved: true,
        resolution: (some resolution),
        resolved-at: (some current-seq)
      })
    )
    
    ;; Update project status
    (map-set projects
      { project-id: project-id }
      (merge project { status: status-completed })
    )
    
    ;; Clear funds
    (map-set project-funds
      { project-id: project-id }
      { deposited-amount: u0 }
    )
    
    (ok true)
  )
)

;; Complete Project
(define-public (complete-project (project-id uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (current-seq (increment-sequence))
    )
    (asserts! (is-eq tx-sender (get client project)) err-unauthorized)
    (asserts! (is-eq (get status project) status-active) err-project-completed)
    
    ;; Update project status
    (map-set projects
      { project-id: project-id }
      (merge project {
        status: status-completed,
        completed-at: (some current-seq)
      })
    )
    
    (ok true)
  )
)

;; Withdraw Remaining Funds (Client)
(define-public (withdraw-funds (project-id uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (funds (unwrap! (map-get? project-funds { project-id: project-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get client project)) err-unauthorized)
    (asserts! 
      (or 
        (is-eq (get status project) status-completed)
        (is-eq (get status project) status-cancelled)
      )
      err-project-completed
    )
    (asserts! (> (get deposited-amount funds) u0) err-insufficient-funds)
    
    ;; Transfer remaining funds to client
    (try! (as-contract (stx-transfer? 
                        (get deposited-amount funds) 
                        tx-sender 
                        (get client project))))
    
    ;; Clear funds
    (map-set project-funds
      { project-id: project-id }
      { deposited-amount: u0 }
    )
    
    (ok (get deposited-amount funds))
  )
)

;; Cancel Project (Client, before any milestone submitted)
(define-public (cancel-project (project-id uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (current-seq (increment-sequence))
    )
    (asserts! (is-eq tx-sender (get client project)) err-unauthorized)
    (asserts! (is-eq (get status project) status-active) err-project-completed)
    
    ;; Update project status
    (map-set projects
      { project-id: project-id }
      (merge project {
        status: status-cancelled,
        completed-at: (some current-seq)
      })
    )
    
    (ok true)
  )
)

;; Read-Only Functions
(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-milestone (project-id uint) (milestone-id uint))
  (map-get? milestones { project-id: project-id, milestone-id: milestone-id })
)

(define-read-only (get-dispute (project-id uint))
  (map-get? disputes { project-id: project-id })
)

(define-read-only (get-project-funds (project-id uint))
  (map-get? project-funds { project-id: project-id })
)

(define-read-only (get-user-projects (user principal))
  (map-get? user-projects { user: user })
)

(define-read-only (get-project-progress (project-id uint))
  (match (map-get? projects { project-id: project-id })
    project (ok {
      total: (get total-amount project),
      paid: (get paid-amount project),
      milestones: (get milestone-count project),
      status: (get status project),
      percentage: (if (> (get total-amount project) u0)
                    (/ (* (get paid-amount project) u100) (get total-amount project))
                    u0)
    })
    err-not-found
  )
)

(define-read-only (get-current-sequence)
  (ok (var-get sequence-counter))
)