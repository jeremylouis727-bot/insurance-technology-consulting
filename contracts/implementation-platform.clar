;; Insurance Technology Implementation Platform
;; System selection and integration project management for consultants

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))

(define-map projects
  { project-id: uint }
  {
    client-name: (string-ascii 100),
    project-type: (string-ascii 50),
    start-date: uint,
    target-completion: uint,
    status: (string-ascii 30),
    budget: uint,
    consultant: principal
  }
)

(define-map system-selections
  { selection-id: uint }
  {
    project-id: uint,
    system-name: (string-ascii 100),
    vendor: (string-ascii 100),
    evaluation-score: uint,
    selected: bool,
    selection-date: uint
  }
)

(define-map integration-plans
  { plan-id: uint }
  {
    project-id: uint,
    integration-type: (string-ascii 50),
    description: (string-ascii 200),
    complexity-level: uint,
    estimated-duration: uint,
    approved: bool
  }
)

(define-map project-milestones
  { milestone-id: uint }
  {
    project-id: uint,
    milestone-name: (string-ascii 100),
    due-date: uint,
    completion-date: uint,
    completed: bool,
    deliverables: (string-ascii 200)
  }
)

(define-map change-requests
  { change-id: uint }
  {
    project-id: uint,
    request-type: (string-ascii 50),
    description: (string-ascii 200),
    impact-assessment: (string-ascii 200),
    requested-date: uint,
    status: (string-ascii 20),
    approved: bool
  }
)

(define-map authorized-consultants { consultant: principal } { active: bool })

(define-data-var project-nonce uint u0)
(define-data-var selection-nonce uint u0)
(define-data-var plan-nonce uint u0)
(define-data-var milestone-nonce uint u0)
(define-data-var change-nonce uint u0)

(define-public (authorize-consultant (consultant principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set authorized-consultants { consultant: consultant } { active: true }))
  )
)

(define-public (create-project (client-name (string-ascii 100)) (project-type (string-ascii 50)) (target-completion uint) (budget uint))
  (let ((project-id (var-get project-nonce)))
    (asserts! (is-authorized tx-sender) err-unauthorized)
    (var-set project-nonce (+ project-id u1))
    (ok (map-set projects
      { project-id: project-id }
      {
        client-name: client-name,
        project-type: project-type,
        start-date: stacks-block-height,
        target-completion: target-completion,
        status: "planning",
        budget: budget,
        consultant: tx-sender
      }
    ))
  )
)

(define-public (update-project-status (project-id uint) (new-status (string-ascii 30)))
  (let ((project (unwrap! (map-get? projects { project-id: project-id }) err-not-found)))
    (asserts! (is-authorized tx-sender) err-unauthorized)
    (ok (map-set projects
      { project-id: project-id }
      (merge project { status: new-status })
    ))
  )
)

(define-public (evaluate-system (project-id uint) (system-name (string-ascii 100)) (vendor (string-ascii 100)) (evaluation-score uint))
  (let ((selection-id (var-get selection-nonce)))
    (asserts! (is-authorized tx-sender) err-unauthorized)
    (asserts! (<= evaluation-score u100) err-invalid-status)
    (var-set selection-nonce (+ selection-id u1))
    (ok (map-set system-selections
      { selection-id: selection-id }
      {
        project-id: project-id,
        system-name: system-name,
        vendor: vendor,
        evaluation-score: evaluation-score,
        selected: false,
        selection-date: stacks-block-height
      }
    ))
  )
)

(define-public (select-system (selection-id uint))
  (let ((selection (unwrap! (map-get? system-selections { selection-id: selection-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set system-selections
      { selection-id: selection-id }
      (merge selection { selected: true })
    ))
  )
)

(define-public (create-integration-plan (project-id uint) (integration-type (string-ascii 50)) (description (string-ascii 200)) (complexity-level uint) (estimated-duration uint))
  (let ((plan-id (var-get plan-nonce)))
    (asserts! (is-authorized tx-sender) err-unauthorized)
    (asserts! (<= complexity-level u10) err-invalid-status)
    (var-set plan-nonce (+ plan-id u1))
    (ok (map-set integration-plans
      { plan-id: plan-id }
      {
        project-id: project-id,
        integration-type: integration-type,
        description: description,
        complexity-level: complexity-level,
        estimated-duration: estimated-duration,
        approved: false
      }
    ))
  )
)

(define-public (approve-integration-plan (plan-id uint))
  (let ((plan (unwrap! (map-get? integration-plans { plan-id: plan-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set integration-plans
      { plan-id: plan-id }
      (merge plan { approved: true })
    ))
  )
)

(define-public (add-milestone (project-id uint) (milestone-name (string-ascii 100)) (due-date uint) (deliverables (string-ascii 200)))
  (let ((milestone-id (var-get milestone-nonce)))
    (asserts! (is-authorized tx-sender) err-unauthorized)
    (var-set milestone-nonce (+ milestone-id u1))
    (ok (map-set project-milestones
      { milestone-id: milestone-id }
      {
        project-id: project-id,
        milestone-name: milestone-name,
        due-date: due-date,
        completion-date: u0,
        completed: false,
        deliverables: deliverables
      }
    ))
  )
)

(define-public (complete-milestone (milestone-id uint))
  (let ((milestone (unwrap! (map-get? project-milestones { milestone-id: milestone-id }) err-not-found)))
    (asserts! (is-authorized tx-sender) err-unauthorized)
    (ok (map-set project-milestones
      { milestone-id: milestone-id }
      (merge milestone { completed: true, completion-date: stacks-block-height })
    ))
  )
)

(define-public (submit-change-request (project-id uint) (request-type (string-ascii 50)) (description (string-ascii 200)) (impact-assessment (string-ascii 200)))
  (let ((change-id (var-get change-nonce)))
    (asserts! (is-authorized tx-sender) err-unauthorized)
    (var-set change-nonce (+ change-id u1))
    (ok (map-set change-requests
      { change-id: change-id }
      {
        project-id: project-id,
        request-type: request-type,
        description: description,
        impact-assessment: impact-assessment,
        requested-date: stacks-block-height,
        status: "pending",
        approved: false
      }
    ))
  )
)

(define-public (approve-change-request (change-id uint))
  (let ((change (unwrap! (map-get? change-requests { change-id: change-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set change-requests
      { change-id: change-id }
      (merge change { status: "approved", approved: true })
    ))
  )
)

(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-system-selection (selection-id uint))
  (map-get? system-selections { selection-id: selection-id })
)

(define-read-only (get-integration-plan (plan-id uint))
  (map-get? integration-plans { plan-id: plan-id })
)

(define-read-only (get-milestone (milestone-id uint))
  (map-get? project-milestones { milestone-id: milestone-id })
)

(define-read-only (get-change-request (change-id uint))
  (map-get? change-requests { change-id: change-id })
)

(define-read-only (is-authorized (consultant principal))
  (default-to false (get active (map-get? authorized-consultants { consultant: consultant })))
)

(define-read-only (get-project-count)
  (ok (var-get project-nonce))
)
