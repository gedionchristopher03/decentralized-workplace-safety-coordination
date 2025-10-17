
;; title: safety-protocol-monitor
;; version: 1.0.0
;; summary: Workplace safety protocol monitoring with training coordination and compliance tracking
;; description: Manages safety procedures, training programs, inspections, and regulatory compliance across industrial facilities

;; traits
;;

;; token definitions
;;

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_INVALID_INPUT (err u400))
(define-constant ERR_ALREADY_EXISTS (err u409))
(define-constant ERR_WORKER_NOT_ACTIVE (err u403))
(define-constant ERR_INSUFFICIENT_PERMISSIONS (err u402))
(define-constant ERR_TRAINING_INCOMPLETE (err u405))
(define-constant ERR_CERTIFICATION_EXPIRED (err u406))

;; Safety protocol levels
(define-constant PROTOCOL_LEVEL_BASIC u1)
(define-constant PROTOCOL_LEVEL_INTERMEDIATE u2)
(define-constant PROTOCOL_LEVEL_ADVANCED u3)
(define-constant PROTOCOL_LEVEL_CRITICAL u4)

;; Training status constants
(define-constant TRAINING_NOT_STARTED "NOT_STARTED")
(define-constant TRAINING_IN_PROGRESS "IN_PROGRESS")
(define-constant TRAINING_COMPLETED "COMPLETED")
(define-constant TRAINING_EXPIRED "EXPIRED")
(define-constant TRAINING_FAILED "FAILED")

;; Compliance status constants
(define-constant COMPLIANCE_COMPLIANT "COMPLIANT")
(define-constant COMPLIANCE_NON_COMPLIANT "NON_COMPLIANT")
(define-constant COMPLIANCE_PENDING "PENDING")
(define-constant COMPLIANCE_UNDER_REVIEW "UNDER_REVIEW")

;; Time constants (in blocks)
(define-constant TRAINING_VALIDITY_PERIOD u52560) ;; ~1 year
(define-constant INSPECTION_FREQUENCY u4380) ;; ~1 month
(define-constant COMPLIANCE_REVIEW_PERIOD u17520) ;; ~4 months

;; data vars
(define-data-var total-workers uint u0)
(define-data-var total-protocols uint u0)
(define-data-var monitor-active bool true)
(define-data-var safety-threshold uint u90) ;; Minimum safety score (out of 100)
(define-data-var compliance-version uint u1)

;; data maps
(define-map safety-workers
    { worker-id: principal }
    {
        worker-name: (string-ascii 100),
        department: (string-ascii 50),
        role: (string-ascii 50),
        hire-date: uint,
        safety-level: uint,
        is-active: bool,
        last-training-date: uint,
        training-status: (string-ascii 20),
        safety-score: uint,
        incidents-count: uint
    }
)

(define-map safety-protocols
    { protocol-id: uint }
    {
        protocol-name: (string-ascii 100),
        description: (string-ascii 300),
        safety-level: uint,
        created-by: principal,
        creation-date: uint,
        last-updated: uint,
        is-mandatory: bool,
        compliance-required: bool
    }
)

(define-map training-programs
    { program-id: uint }
    {
        program-name: (string-ascii 100),
        description: (string-ascii 200),
        duration-hours: uint,
        instructor: principal,
        safety-level-required: uint,
        certification-provided: bool,
        validity-period: uint,
        created-date: uint
    }
)

(define-map training-records
    { record-id: uint }
    {
        worker: principal,
        program-id: uint,
        start-date: uint,
        completion-date: uint,
        status: (string-ascii 20),
        score: uint,
        instructor: principal,
        expiry-date: uint,
        certificate-issued: bool
    }
)

(define-map safety-inspections
    { inspection-id: uint }
    {
        facility-area: (string-ascii 100),
        inspector: principal,
        inspection-date: uint,
        safety-score: uint,
        violations-found: uint,
        corrective-actions: (string-ascii 500),
        status: (string-ascii 20),
        next-inspection-due: uint,
        signed-off: bool
    }
)

(define-map compliance-audits
    { audit-id: uint }
    {
        audit-type: (string-ascii 50),
        auditor: principal,
        audit-date: uint,
        compliance-score: uint,
        findings: (string-ascii 500),
        recommendations: (string-ascii 400),
        status: (string-ascii 20),
        follow-up-required: bool
    }
)

(define-map safety-certifications
    { certification-id: uint }
    {
        worker: principal,
        certification-type: (string-ascii 100),
        issuing-body: (string-ascii 100),
        issue-date: uint,
        expiry-date: uint,
        status: (string-ascii 20),
        renewal-required: bool
    }
)

(define-data-var next-protocol-id uint u1)
(define-data-var next-program-id uint u1)
(define-data-var next-record-id uint u1)
(define-data-var next-inspection-id uint u1)
(define-data-var next-audit-id uint u1)
(define-data-var next-certification-id uint u1)

;; public functions

;; Register a new safety worker
(define-public (register-worker (worker-name (string-ascii 100)) (department (string-ascii 50)) (role (string-ascii 50)))
    (let (
        (worker tx-sender)
        (existing-worker (map-get? safety-workers { worker-id: worker }))
    )
        (asserts! (is-none existing-worker) ERR_ALREADY_EXISTS)
        (asserts! (var-get monitor-active) ERR_UNAUTHORIZED)
        
        (map-set safety-workers
            { worker-id: worker }
            {
                worker-name: worker-name,
                department: department,
                role: role,
                hire-date: block-height,
                safety-level: PROTOCOL_LEVEL_BASIC,
                is-active: true,
                last-training-date: u0,
                training-status: TRAINING_NOT_STARTED,
                safety-score: u50,
                incidents-count: u0
            }
        )
        
        (var-set total-workers (+ (var-get total-workers) u1))
        (ok true)
    )
)

;; Create a new safety protocol
(define-public (create-safety-protocol (protocol-name (string-ascii 100)) (description (string-ascii 300)) (safety-level uint) (is-mandatory bool) (compliance-required bool))
    (let (
        (protocol-id (var-get next-protocol-id))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (and (>= safety-level PROTOCOL_LEVEL_BASIC) (<= safety-level PROTOCOL_LEVEL_CRITICAL)) ERR_INVALID_INPUT)
        
        (map-set safety-protocols
            { protocol-id: protocol-id }
            {
                protocol-name: protocol-name,
                description: description,
                safety-level: safety-level,
                created-by: tx-sender,
                creation-date: block-height,
                last-updated: block-height,
                is-mandatory: is-mandatory,
                compliance-required: compliance-required
            }
        )
        
        (var-set next-protocol-id (+ protocol-id u1))
        (var-set total-protocols (+ (var-get total-protocols) u1))
        (ok protocol-id)
    )
)

;; Create a training program
(define-public (create-training-program (program-name (string-ascii 100)) (description (string-ascii 200)) (duration-hours uint) (safety-level-required uint) (certification-provided bool))
    (let (
        (program-id (var-get next-program-id))
    )
        (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-some (map-get? safety-workers { worker-id: tx-sender }))) ERR_UNAUTHORIZED)
        (asserts! (and (> duration-hours u0) (<= duration-hours u200)) ERR_INVALID_INPUT)
        (asserts! (and (>= safety-level-required PROTOCOL_LEVEL_BASIC) (<= safety-level-required PROTOCOL_LEVEL_CRITICAL)) ERR_INVALID_INPUT)
        
        (map-set training-programs
            { program-id: program-id }
            {
                program-name: program-name,
                description: description,
                duration-hours: duration-hours,
                instructor: tx-sender,
                safety-level-required: safety-level-required,
                certification-provided: certification-provided,
                validity-period: TRAINING_VALIDITY_PERIOD,
                created-date: block-height
            }
        )
        
        (var-set next-program-id (+ program-id u1))
        (ok program-id)
    )
)

;; Enroll worker in training program
(define-public (enroll-in-training (worker principal) (program-id uint))
    (let (
        (record-id (var-get next-record-id))
        (worker-data (unwrap! (map-get? safety-workers { worker-id: worker }) ERR_NOT_FOUND))
        (program-data (unwrap! (map-get? training-programs { program-id: program-id }) ERR_NOT_FOUND))
    )
        (asserts! (get is-active worker-data) ERR_WORKER_NOT_ACTIVE)
        (asserts! (>= (get safety-level worker-data) (get safety-level-required program-data)) ERR_INSUFFICIENT_PERMISSIONS)
        
        (map-set training-records
            { record-id: record-id }
            {
                worker: worker,
                program-id: program-id,
                start-date: block-height,
                completion-date: u0,
                status: TRAINING_IN_PROGRESS,
                score: u0,
                instructor: (get instructor program-data),
                expiry-date: (+ block-height (get validity-period program-data)),
                certificate-issued: false
            }
        )
        
        ;; Update worker training status
        (map-set safety-workers
            { worker-id: worker }
            (merge worker-data {
                training-status: TRAINING_IN_PROGRESS,
                last-training-date: block-height
            })
        )
        
        (var-set next-record-id (+ record-id u1))
        (ok record-id)
    )
)

;; Complete training program
(define-public (complete-training (record-id uint) (score uint))
    (let (
        (record (unwrap! (map-get? training-records { record-id: record-id }) ERR_NOT_FOUND))
        (worker (get worker record))
        (worker-data (unwrap! (map-get? safety-workers { worker-id: worker }) ERR_NOT_FOUND))
        (program-data (unwrap! (map-get? training-programs { program-id: (get program-id record) }) ERR_NOT_FOUND))
        (training-status (if (>= score u70) TRAINING_COMPLETED TRAINING_FAILED))
        (new-safety-score (calculate-safety-score (get safety-score worker-data) score))
    )
        (asserts! (is-eq tx-sender (get instructor record)) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get status record) TRAINING_IN_PROGRESS) ERR_INVALID_INPUT)
        (asserts! (<= score u100) ERR_INVALID_INPUT)
        
        ;; Update training record
        (map-set training-records
            { record-id: record-id }
            (merge record {
                completion-date: block-height,
                status: training-status,
                score: score,
                certificate-issued: (and (>= score u70) (get certification-provided program-data))
            })
        )
        
        ;; Update worker data
        (map-set safety-workers
            { worker-id: worker }
            (merge worker-data {
                training-status: training-status,
                safety-score: new-safety-score,
                safety-level: (if (>= score u90) (+ (get safety-level worker-data) u1) (get safety-level worker-data))
            })
        )
        
        (ok true)
    )
)

;; Conduct safety inspection
(define-public (conduct-inspection (facility-area (string-ascii 100)) (safety-score uint) (violations-found uint) (corrective-actions (string-ascii 500)))
    (let (
        (inspection-id (var-get next-inspection-id))
        (inspector-data (map-get? safety-workers { worker-id: tx-sender }))
    )
        (asserts! (var-get monitor-active) ERR_UNAUTHORIZED)
        (asserts! (<= safety-score u100) ERR_INVALID_INPUT)
        
        (map-set safety-inspections
            { inspection-id: inspection-id }
            {
                facility-area: facility-area,
                inspector: tx-sender,
                inspection-date: block-height,
                safety-score: safety-score,
                violations-found: violations-found,
                corrective-actions: corrective-actions,
                status: (if (>= safety-score (var-get safety-threshold)) COMPLIANCE_COMPLIANT COMPLIANCE_NON_COMPLIANT),
                next-inspection-due: (+ block-height INSPECTION_FREQUENCY),
                signed-off: false
            }
        )
        
        (var-set next-inspection-id (+ inspection-id u1))
        (ok inspection-id)
    )
)

;; Issue safety certification
(define-public (issue-certification (worker principal) (certification-type (string-ascii 100)) (issuing-body (string-ascii 100)))
    (let (
        (certification-id (var-get next-certification-id))
        (worker-data (unwrap! (map-get? safety-workers { worker-id: worker }) ERR_NOT_FOUND))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (get is-active worker-data) ERR_WORKER_NOT_ACTIVE)
        (asserts! (>= (get safety-score worker-data) (var-get safety-threshold)) ERR_TRAINING_INCOMPLETE)
        
        (map-set safety-certifications
            { certification-id: certification-id }
            {
                worker: worker,
                certification-type: certification-type,
                issuing-body: issuing-body,
                issue-date: block-height,
                expiry-date: (+ block-height TRAINING_VALIDITY_PERIOD),
                status: "ACTIVE",
                renewal-required: false
            }
        )
        
        (var-set next-certification-id (+ certification-id u1))
        (ok certification-id)
    )
)

;; Conduct compliance audit
(define-public (conduct-compliance-audit (audit-type (string-ascii 50)) (compliance-score uint) (findings (string-ascii 500)) (recommendations (string-ascii 400)))
    (let (
        (audit-id (var-get next-audit-id))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (<= compliance-score u100) ERR_INVALID_INPUT)
        
        (map-set compliance-audits
            { audit-id: audit-id }
            {
                audit-type: audit-type,
                auditor: tx-sender,
                audit-date: block-height,
                compliance-score: compliance-score,
                findings: findings,
                recommendations: recommendations,
                status: (if (>= compliance-score u80) COMPLIANCE_COMPLIANT COMPLIANCE_NON_COMPLIANT),
                follow-up-required: (< compliance-score u80)
            }
        )
        
        (var-set next-audit-id (+ audit-id u1))
        (ok audit-id)
    )
)

;; Update safety threshold
(define-public (update-safety-threshold (new-threshold uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (and (> new-threshold u0) (<= new-threshold u100)) ERR_INVALID_INPUT)
        
        (var-set safety-threshold new-threshold)
        (var-set compliance-version (+ (var-get compliance-version) u1))
        (ok true)
    )
)

;; read only functions

;; Get worker information
(define-read-only (get-worker-info (worker principal))
    (map-get? safety-workers { worker-id: worker })
)

;; Get safety protocol
(define-read-only (get-safety-protocol (protocol-id uint))
    (map-get? safety-protocols { protocol-id: protocol-id })
)

;; Get training program
(define-read-only (get-training-program (program-id uint))
    (map-get? training-programs { program-id: program-id })
)

;; Get training record
(define-read-only (get-training-record (record-id uint))
    (map-get? training-records { record-id: record-id })
)

;; Get inspection details
(define-read-only (get-inspection (inspection-id uint))
    (map-get? safety-inspections { inspection-id: inspection-id })
)

;; Get audit details
(define-read-only (get-audit (audit-id uint))
    (map-get? compliance-audits { audit-id: audit-id })
)

;; Get certification details
(define-read-only (get-certification (certification-id uint))
    (map-get? safety-certifications { certification-id: certification-id })
)

;; Get monitor statistics
(define-read-only (get-monitor-stats)
    {
        total-workers: (var-get total-workers),
        total-protocols: (var-get total-protocols),
        monitor-active: (var-get monitor-active),
        safety-threshold: (var-get safety-threshold),
        compliance-version: (var-get compliance-version)
    }
)

;; Check worker compliance status
(define-read-only (is-worker-compliant (worker principal))
    (match (map-get? safety-workers { worker-id: worker })
        worker-data (and
            (get is-active worker-data)
            (>= (get safety-score worker-data) (var-get safety-threshold))
            (or (is-eq (get training-status worker-data) TRAINING_COMPLETED)
                (< (- block-height (get last-training-date worker-data)) TRAINING_VALIDITY_PERIOD))
        )
        false
    )
)

;; Get worker safety status
(define-read-only (get-worker-safety-status (worker principal))
    (match (map-get? safety-workers { worker-id: worker })
        worker-data {
            is-compliant: (and
                (get is-active worker-data)
                (>= (get safety-score worker-data) (var-get safety-threshold))
                (or (is-eq (get training-status worker-data) TRAINING_COMPLETED)
                    (< (- block-height (get last-training-date worker-data)) TRAINING_VALIDITY_PERIOD))
            ),
            safety-score: (get safety-score worker-data),
            training-status: (get training-status worker-data),
            incidents-count: (get incidents-count worker-data),
            last-training: (get last-training-date worker-data)
        }
        {
            is-compliant: false,
            safety-score: u0,
            training-status: "NOT_REGISTERED",
            incidents-count: u0,
            last-training: u0
        }
    )
)

;; private functions

;; Calculate updated safety score
(define-private (calculate-safety-score (current-score uint) (training-score uint))
    (let (
        (weighted-current (* current-score u7))
        (weighted-training (* training-score u3))
    )
        (/ (+ weighted-current weighted-training) u10)
    )
)

;; Helper function to determine training requirements
(define-private (get-required-training-level (role (string-ascii 50)))
    (if (is-eq role "SUPERVISOR")
        PROTOCOL_LEVEL_ADVANCED
        (if (is-eq role "OPERATOR")
            PROTOCOL_LEVEL_INTERMEDIATE
            PROTOCOL_LEVEL_BASIC
        )
    )
)

;; Helper function to check certification validity
(define-private (is-certification-valid (expiry-date uint))
    (> expiry-date block-height)
)
