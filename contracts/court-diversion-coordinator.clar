;; Court Diversion Coordinator Smart Contract
;; Manages mental health treatment-based alternatives to incarceration

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-not-eligible (err u105))

;; Data Variables
(define-data-var defendant-nonce uint u0)
(define-data-var treatment-plan-nonce uint u0)
(define-data-var court-appearance-nonce uint u0)

;; Participant Status
(define-constant status-screening u0)
(define-constant status-accepted u1)
(define-constant status-active u2)
(define-constant status-completed u3)
(define-constant status-terminated u4)

;; Compliance Level
(define-constant compliance-excellent u0)
(define-constant compliance-good u1)
(define-constant compliance-poor u2)
(define-constant compliance-noncompliant u3)

;; Data Maps

;; Defendants
(define-map defendants
  { defendant-id: uint }
  {
    case-number: (string-ascii 100),
    defendant-name: (string-ascii 200),
    screening-date: uint,
    diagnosis: (string-ascii 200),
    eligible: bool,
    status: uint,
    enrollment-date: (optional uint),
    completion-date: (optional uint),
    compliance-level: uint
  }
)

;; Treatment Plans
(define-map treatment-plans
  { plan-id: uint }
  {
    defendant-id: uint,
    plan-start-date: uint,
    provider: (string-ascii 200),
    treatment-type: (string-ascii 200),
    frequency: (string-ascii 100),
    duration-weeks: uint,
    goals: (string-ascii 500),
    completed: bool
  }
)

;; Court Appearances
(define-map court-appearances
  { appearance-id: uint }
  {
    defendant-id: uint,
    appearance-date: uint,
    compliance-reported: uint,
    treatment-progress: (string-ascii 500),
    judge-notes: (string-ascii 500),
    next-appearance: (optional uint)
  }
)

;; Defendant Treatment Plans Index
(define-map defendant-treatment-plans
  { defendant-id: uint }
  { plan-ids: (list 20 uint) }
)

;; Defendant Appearances Index
(define-map defendant-appearances
  { defendant-id: uint }
  { appearance-ids: (list 100 uint) }
)

;; Read-only functions

(define-read-only (get-defendant (defendant-id uint))
  (map-get? defendants { defendant-id: defendant-id })
)

(define-read-only (get-treatment-plan (plan-id uint))
  (map-get? treatment-plans { plan-id: plan-id })
)

(define-read-only (get-court-appearance (appearance-id uint))
  (map-get? court-appearances { appearance-id: appearance-id })
)

(define-read-only (get-defendant-treatment-plans (defendant-id uint))
  (default-to
    { plan-ids: (list) }
    (map-get? defendant-treatment-plans { defendant-id: defendant-id })
  )
)

(define-read-only (get-defendant-appearances (defendant-id uint))
  (default-to
    { appearance-ids: (list) }
    (map-get? defendant-appearances { defendant-id: defendant-id })
  )
)

;; Public functions

;; Screen defendant
(define-public (screen-defendant
  (case-number (string-ascii 100))
  (defendant-name (string-ascii 200))
  (diagnosis (string-ascii 200))
  (eligible bool))
  (let
    (
      (new-defendant-id (+ (var-get defendant-nonce) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set defendants
      { defendant-id: new-defendant-id }
      {
        case-number: case-number,
        defendant-name: defendant-name,
        screening-date: stacks-block-height,
        diagnosis: diagnosis,
        eligible: eligible,
        status: status-screening,
        enrollment-date: none,
        completion-date: none,
        compliance-level: compliance-excellent
      }
    )
    
    (var-set defendant-nonce new-defendant-id)
    (ok new-defendant-id)
  )
)

;; Accept into program
(define-public (accept-into-program (defendant-id uint))
  (let
    (
      (defendant (unwrap! (get-defendant defendant-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (get eligible defendant) err-not-eligible)
    (asserts! (is-eq (get status defendant) status-screening) err-invalid-status)
    
    (map-set defendants
      { defendant-id: defendant-id }
      (merge defendant {
        status: status-accepted,
        enrollment-date: (some stacks-block-height)
      })
    )
    (ok true)
  )
)

;; Create treatment plan
(define-public (create-treatment-plan
  (defendant-id uint)
  (provider (string-ascii 200))
  (treatment-type (string-ascii 200))
  (frequency (string-ascii 100))
  (duration-weeks uint)
  (goals (string-ascii 500)))
  (let
    (
      (defendant (unwrap! (get-defendant defendant-id) err-not-found))
      (new-plan-id (+ (var-get treatment-plan-nonce) u1))
      (current-plans (get plan-ids (get-defendant-treatment-plans defendant-id)))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status defendant) status-accepted) err-invalid-status)
    (asserts! (> duration-weeks u0) err-invalid-input)
    
    (map-set treatment-plans
      { plan-id: new-plan-id }
      {
        defendant-id: defendant-id,
        plan-start-date: stacks-block-height,
        provider: provider,
        treatment-type: treatment-type,
        frequency: frequency,
        duration-weeks: duration-weeks,
        goals: goals,
        completed: false
      }
    )
    
    (map-set defendants
      { defendant-id: defendant-id }
      (merge defendant { status: status-active })
    )
    
    (map-set defendant-treatment-plans
      { defendant-id: defendant-id }
      { plan-ids: (unwrap! (as-max-len? (append current-plans new-plan-id) u20) err-invalid-input) }
    )
    
    (var-set treatment-plan-nonce new-plan-id)
    (ok new-plan-id)
  )
)

;; Record court appearance
(define-public (record-court-appearance
  (defendant-id uint)
  (compliance-reported uint)
  (treatment-progress (string-ascii 500))
  (judge-notes (string-ascii 500))
  (next-appearance-blocks (optional uint)))
  (let
    (
      (defendant (unwrap! (get-defendant defendant-id) err-not-found))
      (new-appearance-id (+ (var-get court-appearance-nonce) u1))
      (current-appearances (get appearance-ids (get-defendant-appearances defendant-id)))
      (next-date (match next-appearance-blocks blocks (some (+ stacks-block-height blocks)) none))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= compliance-reported compliance-noncompliant) err-invalid-input)
    
    (map-set court-appearances
      { appearance-id: new-appearance-id }
      {
        defendant-id: defendant-id,
        appearance-date: stacks-block-height,
        compliance-reported: compliance-reported,
        treatment-progress: treatment-progress,
        judge-notes: judge-notes,
        next-appearance: next-date
      }
    )
    
    (map-set defendants
      { defendant-id: defendant-id }
      (merge defendant {
        compliance-level: compliance-reported
      })
    )
    
    (map-set defendant-appearances
      { defendant-id: defendant-id }
      { appearance-ids: (unwrap! (as-max-len? (append current-appearances new-appearance-id) u100) err-invalid-input) }
    )
    
    (var-set court-appearance-nonce new-appearance-id)
    (ok new-appearance-id)
  )
)

;; Complete program
(define-public (complete-program (defendant-id uint))
  (let
    (
      (defendant (unwrap! (get-defendant defendant-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status defendant) status-active) err-invalid-status)
    
    (map-set defendants
      { defendant-id: defendant-id }
      (merge defendant {
        status: status-completed,
        completion-date: (some stacks-block-height)
      })
    )
    (ok true)
  )
)

;; Terminate from program
(define-public (terminate-from-program (defendant-id uint))
  (let
    (
      (defendant (unwrap! (get-defendant defendant-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status defendant) status-active) err-invalid-status)
    
    (map-set defendants
      { defendant-id: defendant-id }
      (merge defendant { status: status-terminated })
    )
    (ok true)
  )
)

;; Complete treatment plan
(define-public (complete-treatment-plan (plan-id uint))
  (let
    (
      (plan (unwrap! (get-treatment-plan plan-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set treatment-plans
      { plan-id: plan-id }
      (merge plan { completed: true })
    )
    (ok true)
  )
)
