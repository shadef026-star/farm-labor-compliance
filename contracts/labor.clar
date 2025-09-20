;; Farm Labor Compliance System
;; Manages worker documentation, safety training, wage tracking, and regulatory compliance

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-INPUT (err u102))
(define-constant ERR-ALREADY-EXISTS (err u103))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u104))

;; Data variables
(define-data-var labor-contractor principal tx-sender)
(define-data-var next-worker-id uint u1)
(define-data-var minimum-wage uint u15000000) ;; 15 STX per day minimum

;; Worker status types
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-INACTIVE u2)
(define-constant STATUS-TERMINATED u3)

;; Training types
(define-constant TRAINING-SAFETY u1)
(define-constant TRAINING-PESTICIDE u2)
(define-constant TRAINING-EQUIPMENT u3)
(define-constant TRAINING-EMERGENCY u4)

;; Data maps
(define-map farm-workers
  { worker-id: uint }
  {
    worker-principal: principal,
    full-name: (string-ascii 100),
    documentation-status: (string-ascii 50),
    hire-date: uint,
    hourly-wage: uint,
    status: uint,
    farm-location: (string-ascii 100)
  }
)

(define-map safety-training
  { worker-id: uint, training-type: uint }
  {
    completed-date: uint,
    expiry-date: uint,
    instructor: principal,
    certificate-id: (string-ascii 50),
    valid: bool
  }
)

(define-map work-records
  { record-id: { worker-id: uint, date: uint } }
  {
    hours-worked: uint,
    task-description: (string-ascii 200),
    supervisor: principal,
    wages-earned: uint,
    overtime-hours: uint
  }
)

(define-map wage-payments
  { payment-id: { worker-id: uint, pay-period: uint } }
  {
    total-hours: uint,
    regular-pay: uint,
    overtime-pay: uint,
    deductions: uint,
    net-pay: uint,
    paid: bool
  }
)

(define-map compliance-records
  { farm-location: (string-ascii 100) }
  {
    last-inspection: uint,
    violations: (string-ascii 300),
    corrective-actions: (string-ascii 300),
    compliant: bool
  }
)

(define-map authorized-supervisors
  { supervisor: principal }
  { authorized: bool, farm-location: (string-ascii 100) }
)

;; Public functions
(define-public (register-worker (worker-principal principal) (full-name (string-ascii 100)) (documentation-status (string-ascii 50)) (hourly-wage uint) (farm-location (string-ascii 100)))
  (let
    (
      (worker-id (var-get next-worker-id))
    )
    (asserts! (is-eq tx-sender (var-get labor-contractor)) ERR-NOT-AUTHORIZED)
    (asserts! (> (len full-name) u0) ERR-INVALID-INPUT)
    (asserts! (>= hourly-wage (/ (var-get minimum-wage) u8)) ERR-INSUFFICIENT-PAYMENT) ;; Assuming 8-hour day
    
    ;; Register worker
    (map-set farm-workers
      { worker-id: worker-id }
      {
        worker-principal: worker-principal,
        full-name: full-name,
        documentation-status: documentation-status,
        hire-date: stacks-block-height,
        hourly-wage: hourly-wage,
        status: STATUS-ACTIVE,
        farm-location: farm-location
      }
    )
    
    ;; Increment worker ID
    (var-set next-worker-id (+ worker-id u1))
    
    (ok worker-id)
  )
)

(define-public (complete-safety-training (worker-id uint) (training-type uint) (certificate-id (string-ascii 50)) (validity-days uint))
  (let
    (
      (worker (unwrap! (map-get? farm-workers { worker-id: worker-id }) ERR-NOT-FOUND))
      (expiry-date (+ stacks-block-height validity-days))
    )
    (asserts! (is-authorized-supervisor tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (<= training-type TRAINING-EMERGENCY) ERR-INVALID-INPUT)
    (asserts! (>= training-type TRAINING-SAFETY) ERR-INVALID-INPUT)
    
    ;; Record training completion
    (map-set safety-training
      { worker-id: worker-id, training-type: training-type }
      {
        completed-date: stacks-block-height,
        expiry-date: expiry-date,
        instructor: tx-sender,
        certificate-id: certificate-id,
        valid: true
      }
    )
    
    (ok true)
  )
)

(define-public (record-work-day (worker-id uint) (hours-worked uint) (task-description (string-ascii 200)) (overtime-hours uint))
  (let
    (
      (worker (unwrap! (map-get? farm-workers { worker-id: worker-id }) ERR-NOT-FOUND))
      (regular-hours (if (> hours-worked u8) u8 hours-worked))
      (actual-overtime (if (> hours-worked u8) (- hours-worked u8) u0))
      (wages-earned (+ (* regular-hours (get hourly-wage worker)) (* actual-overtime (get hourly-wage worker) u15 (/ u10)))) ;; 1.5x overtime
      (record-id { worker-id: worker-id, date: stacks-block-height })
    )
    (asserts! (is-authorized-supervisor tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status worker) STATUS-ACTIVE) ERR-INVALID-INPUT)
    (asserts! (<= hours-worked u16) ERR-INVALID-INPUT) ;; Max 16 hours per day
    
    ;; Record work day
    (map-set work-records
      { record-id: record-id }
      {
        hours-worked: hours-worked,
        task-description: task-description,
        supervisor: tx-sender,
        wages-earned: wages-earned,
        overtime-hours: actual-overtime
      }
    )
    
    (ok wages-earned)
  )
)

(define-public (process-payroll (worker-id uint) (pay-period uint) (total-hours uint) (deductions uint))
  (let
    (
      (worker (unwrap! (map-get? farm-workers { worker-id: worker-id }) ERR-NOT-FOUND))
      (regular-hours (if (> total-hours u320) u320 total-hours)) ;; Max 320 regular hours per month
      (overtime-hours (if (> total-hours u320) (- total-hours u320) u0))
      (regular-pay (* regular-hours (get hourly-wage worker)))
      (overtime-pay (* overtime-hours (get hourly-wage worker) u15 (/ u10)))
      (gross-pay (+ regular-pay overtime-pay))
      (net-pay (- gross-pay deductions))
      (payment-id { worker-id: worker-id, pay-period: pay-period })
    )
    (asserts! (is-eq tx-sender (var-get labor-contractor)) ERR-NOT-AUTHORIZED)
    (asserts! (> total-hours u0) ERR-INVALID-INPUT)
    (asserts! (<= deductions gross-pay) ERR-INVALID-INPUT)
    
    ;; Create payroll record
    (map-set wage-payments
      { payment-id: payment-id }
      {
        total-hours: total-hours,
        regular-pay: regular-pay,
        overtime-pay: overtime-pay,
        deductions: deductions,
        net-pay: net-pay,
        paid: false
      }
    )
    
    (ok net-pay)
  )
)

(define-public (pay-worker (worker-id uint) (pay-period uint))
  (let
    (
      (worker (unwrap! (map-get? farm-workers { worker-id: worker-id }) ERR-NOT-FOUND))
      (payment-id { worker-id: worker-id, pay-period: pay-period })
      (payment (unwrap! (map-get? wage-payments { payment-id: payment-id }) ERR-NOT-FOUND))
      (net-pay (get net-pay payment))
    )
    (asserts! (is-eq tx-sender (var-get labor-contractor)) ERR-NOT-AUTHORIZED)
    (asserts! (not (get paid payment)) ERR-ALREADY-EXISTS)
    (asserts! (>= (stx-get-balance tx-sender) net-pay) ERR-INSUFFICIENT-PAYMENT)
    
    ;; Transfer payment to worker
    (try! (stx-transfer? net-pay tx-sender (get worker-principal worker)))
    
    ;; Mark payment as completed
    (map-set wage-payments
      { payment-id: payment-id }
      (merge payment { paid: true })
    )
    
    (ok net-pay)
  )
)

(define-public (update-compliance-record (farm-location (string-ascii 100)) (violations (string-ascii 300)) (corrective-actions (string-ascii 300)) (compliant bool))
  (begin
    (asserts! (is-eq tx-sender (var-get labor-contractor)) ERR-NOT-AUTHORIZED)
    
    (map-set compliance-records
      { farm-location: farm-location }
      {
        last-inspection: stacks-block-height,
        violations: violations,
        corrective-actions: corrective-actions,
        compliant: compliant
      }
    )
    
    (ok true)
  )
)

(define-public (authorize-supervisor (supervisor principal) (farm-location (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender (var-get labor-contractor)) ERR-NOT-AUTHORIZED)
    (map-set authorized-supervisors
      { supervisor: supervisor }
      { authorized: true, farm-location: farm-location }
    )
    (ok true)
  )
)

(define-public (set-minimum-wage (new-wage uint))
  (begin
    (asserts! (is-eq tx-sender (var-get labor-contractor)) ERR-NOT-AUTHORIZED)
    (var-set minimum-wage new-wage)
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-worker (worker-id uint))
  (map-get? farm-workers { worker-id: worker-id })
)

(define-read-only (get-training-record (worker-id uint) (training-type uint))
  (map-get? safety-training { worker-id: worker-id, training-type: training-type })
)

(define-read-only (get-work-record (worker-id uint) (date uint))
  (map-get? work-records { record-id: { worker-id: worker-id, date: date } })
)

(define-read-only (get-wage-payment (worker-id uint) (pay-period uint))
  (map-get? wage-payments { payment-id: { worker-id: worker-id, pay-period: pay-period } })
)

(define-read-only (get-compliance-record (farm-location (string-ascii 100)))
  (map-get? compliance-records { farm-location: farm-location })
)

(define-read-only (is-authorized-supervisor (user principal))
  (match (map-get? authorized-supervisors { supervisor: user })
    some-auth (get authorized some-auth)
    false
  )
)

(define-read-only (get-minimum-wage)
  (var-get minimum-wage)
)

(define-read-only (is-training-valid (worker-id uint) (training-type uint))
  (match (map-get? safety-training { worker-id: worker-id, training-type: training-type })
    some-training (and (get valid some-training) (< stacks-block-height (get expiry-date some-training)))
    false
  )
)
