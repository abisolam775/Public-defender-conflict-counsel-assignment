;; Conflict Counsel Coordinator Smart Contract
;; Manages private attorney assignments when public defenders have conflicts

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-attorney-unavailable (err u105))
(define-constant err-max-caseload (err u106))
(define-constant err-conflict-exists (err u107))

;; Data Variables
(define-data-var case-nonce uint u0)
(define-data-var assignment-nonce uint u0)
(define-data-var max-caseload uint u15)

;; Case Status
(define-constant status-pending u0)
(define-constant status-assigned u1)
(define-constant status-active u2)
(define-constant status-completed u3)
(define-constant status-reassigned u4)

;; Attorney Status
(define-constant attorney-active u0)
(define-constant attorney-inactive u1)
(define-constant attorney-suspended u2)

;; Data Maps

;; Panel Attorney Registry
(define-map panel-attorneys
  { attorney: principal }
  {
    attorney-name: (string-ascii 200),
    bar-number: (string-ascii 50),
    years-experience: uint,
    specialization: (string-ascii 100),
    current-caseload: uint,
    total-cases-handled: uint,
    status: uint,
    hourly-rate: uint,
    registration-date: uint
  }
)

;; Case Records
(define-map cases
  { case-id: uint }
  {
    case-number: (string-ascii 50),
    defendant-id: (string-ascii 100),
    conflict-reason: (string-ascii 500),
    case-type: (string-ascii 100),
    filing-date: uint,
    status: uint,
    assigned-attorney: (optional principal),
    assignment-date: (optional uint),
    completion-date: (optional uint)
  }
)

;; Assignment Records
(define-map assignments
  { assignment-id: uint }
  {
    case-id: uint,
    attorney: principal,
    assignment-date: uint,
    accepted: bool,
    hours-logged: uint,
    payment-processed: bool,
    total-payment: uint
  }
)

;; Attorney Cases Index
(define-map attorney-cases
  { attorney: principal }
  { case-ids: (list 100 uint) }
)

;; Case Assignments Index
(define-map case-assignments
  { case-id: uint }
  { assignment-ids: (list 10 uint) }
)

;; Read-only functions

(define-read-only (get-panel-attorney (attorney principal))
  (map-get? panel-attorneys { attorney: attorney })
)

(define-read-only (get-case (case-id uint))
  (map-get? cases { case-id: case-id })
)

(define-read-only (get-assignment (assignment-id uint))
  (map-get? assignments { assignment-id: assignment-id })
)

(define-read-only (get-attorney-cases (attorney principal))
  (default-to
    { case-ids: (list) }
    (map-get? attorney-cases { attorney: attorney })
  )
)

(define-read-only (get-case-assignments (case-id uint))
  (default-to
    { assignment-ids: (list) }
    (map-get? case-assignments { case-id: case-id })
  )
)

(define-read-only (get-case-nonce)
  (var-get case-nonce)
)

(define-read-only (get-assignment-nonce)
  (var-get assignment-nonce)
)

(define-read-only (get-max-caseload)
  (var-get max-caseload)
)

;; Public functions

;; Register panel attorney
(define-public (register-panel-attorney
  (attorney-name (string-ascii 200))
  (bar-number (string-ascii 50))
  (years-experience uint)
  (specialization (string-ascii 100))
  (hourly-rate uint))
  (begin
    (asserts! (> years-experience u0) err-invalid-input)
    (asserts! (> hourly-rate u0) err-invalid-input)
    
    (map-set panel-attorneys
      { attorney: tx-sender }
      {
        attorney-name: attorney-name,
        bar-number: bar-number,
        years-experience: years-experience,
        specialization: specialization,
        current-caseload: u0,
        total-cases-handled: u0,
        status: attorney-active,
        hourly-rate: hourly-rate,
        registration-date: stacks-block-height
      }
    )
    (ok true)
  )
)

;; Create conflict case
(define-public (create-conflict-case
  (case-number (string-ascii 50))
  (defendant-id (string-ascii 100))
  (conflict-reason (string-ascii 500))
  (case-type (string-ascii 100)))
  (let
    (
      (new-case-id (+ (var-get case-nonce) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set cases
      { case-id: new-case-id }
      {
        case-number: case-number,
        defendant-id: defendant-id,
        conflict-reason: conflict-reason,
        case-type: case-type,
        filing-date: stacks-block-height,
        status: status-pending,
        assigned-attorney: none,
        assignment-date: none,
        completion-date: none
      }
    )
    
    (var-set case-nonce new-case-id)
    (ok new-case-id)
  )
)

;; Assign attorney to case
(define-public (assign-attorney
  (case-id uint)
  (attorney principal))
  (let
    (
      (case-record (unwrap! (get-case case-id) err-not-found))
      (attorney-profile (unwrap! (get-panel-attorney attorney) err-not-found))
      (new-assignment-id (+ (var-get assignment-nonce) u1))
      (attorney-current-cases (get case-ids (get-attorney-cases attorney)))
      (case-current-assignments (get assignment-ids (get-case-assignments case-id)))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status case-record) status-pending) err-invalid-status)
    (asserts! (is-eq (get status attorney-profile) attorney-active) err-attorney-unavailable)
    (asserts! (< (get current-caseload attorney-profile) (var-get max-caseload)) err-max-caseload)
    
    ;; Create assignment
    (map-set assignments
      { assignment-id: new-assignment-id }
      {
        case-id: case-id,
        attorney: attorney,
        assignment-date: stacks-block-height,
        accepted: false,
        hours-logged: u0,
        payment-processed: false,
        total-payment: u0
      }
    )
    
    ;; Update case
    (map-set cases
      { case-id: case-id }
      (merge case-record {
        status: status-assigned,
        assigned-attorney: (some attorney),
        assignment-date: (some stacks-block-height)
      })
    )
    
    ;; Update attorney caseload
    (map-set panel-attorneys
      { attorney: attorney }
      (merge attorney-profile {
        current-caseload: (+ (get current-caseload attorney-profile) u1),
        total-cases-handled: (+ (get total-cases-handled attorney-profile) u1)
      })
    )
    
    ;; Update indices
    (map-set attorney-cases
      { attorney: attorney }
      { case-ids: (unwrap! (as-max-len? (append attorney-current-cases case-id) u100) err-invalid-input) }
    )
    
    (map-set case-assignments
      { case-id: case-id }
      { assignment-ids: (unwrap! (as-max-len? (append case-current-assignments new-assignment-id) u10) err-invalid-input) }
    )
    
    (var-set assignment-nonce new-assignment-id)
    (ok new-assignment-id)
  )
)

;; Accept assignment
(define-public (accept-assignment (assignment-id uint))
  (let
    (
      (assignment (unwrap! (get-assignment assignment-id) err-not-found))
      (case-record (unwrap! (get-case (get case-id assignment)) err-not-found))
    )
    (asserts! (is-eq tx-sender (get attorney assignment)) err-unauthorized)
    (asserts! (not (get accepted assignment)) err-invalid-status)
    
    (map-set assignments
      { assignment-id: assignment-id }
      (merge assignment { accepted: true })
    )
    
    (map-set cases
      { case-id: (get case-id assignment) }
      (merge case-record { status: status-active })
    )
    
    (ok true)
  )
)

;; Log hours worked
(define-public (log-hours (assignment-id uint) (hours uint))
  (let
    (
      (assignment (unwrap! (get-assignment assignment-id) err-not-found))
      (attorney-profile (unwrap! (get-panel-attorney (get attorney assignment)) err-not-found))
      (payment-amount (* hours (get hourly-rate attorney-profile)))
    )
    (asserts! (is-eq tx-sender (get attorney assignment)) err-unauthorized)
    (asserts! (get accepted assignment) err-invalid-status)
    (asserts! (> hours u0) err-invalid-input)
    
    (map-set assignments
      { assignment-id: assignment-id }
      (merge assignment {
        hours-logged: (+ (get hours-logged assignment) hours),
        total-payment: (+ (get total-payment assignment) payment-amount)
      })
    )
    (ok true)
  )
)

;; Complete case
(define-public (complete-case (case-id uint))
  (let
    (
      (case-record (unwrap! (get-case case-id) err-not-found))
      (attorney (unwrap! (get assigned-attorney case-record) err-not-found))
      (attorney-profile (unwrap! (get-panel-attorney attorney) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status case-record) status-active) err-invalid-status)
    
    (map-set cases
      { case-id: case-id }
      (merge case-record {
        status: status-completed,
        completion-date: (some stacks-block-height)
      })
    )
    
    (map-set panel-attorneys
      { attorney: attorney }
      (merge attorney-profile {
        current-caseload: (- (get current-caseload attorney-profile) u1)
      })
    )
    
    (ok true)
  )
)

;; Process payment
(define-public (process-payment (assignment-id uint))
  (let
    (
      (assignment (unwrap! (get-assignment assignment-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (not (get payment-processed assignment)) err-invalid-status)
    (asserts! (> (get total-payment assignment) u0) err-invalid-input)
    
    (map-set assignments
      { assignment-id: assignment-id }
      (merge assignment { payment-processed: true })
    )
    (ok (get total-payment assignment))
  )
)

;; Update attorney status
(define-public (update-attorney-status (attorney principal) (new-status uint))
  (let
    (
      (attorney-profile (unwrap! (get-panel-attorney attorney) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-status attorney-suspended) err-invalid-input)
    
    (map-set panel-attorneys
      { attorney: attorney }
      (merge attorney-profile { status: new-status })
    )
    (ok true)
  )
)

;; Set max caseload
(define-public (set-max-caseload (new-max uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> new-max u0) err-invalid-input)
    (var-set max-caseload new-max)
    (ok true)
  )
)

