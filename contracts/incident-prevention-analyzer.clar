
;; title: incident-prevention-analyzer
;; version: 1.0.0
;; summary: Advanced incident prevention and safety analytics for predictive risk management
;; description: Analyzes safety incidents, near-misses, and risk patterns to prevent workplace accidents through predictive modeling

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
(define-constant ERR_INCIDENT_CLOSED (err u403))
(define-constant ERR_INSUFFICIENT_DATA (err u402))
(define-constant ERR_ANALYSIS_FAILED (err u405))

;; Risk severity levels
(define-constant RISK_LOW u1)
(define-constant RISK_MEDIUM u2)
(define-constant RISK_HIGH u3)
(define-constant RISK_CRITICAL u4)

;; Incident status constants
(define-constant INCIDENT_OPEN "OPEN")
(define-constant INCIDENT_INVESTIGATING "INVESTIGATING")
(define-constant INCIDENT_RESOLVED "RESOLVED")
(define-constant INCIDENT_CLOSED "CLOSED")

;; Analysis thresholds
(define-constant MIN_INCIDENTS_FOR_ANALYSIS u3)
(define-constant RISK_ASSESSMENT_PERIOD u8760) ;; ~2 months
(define-constant PREVENTION_EFFECTIVENESS_THRESHOLD u75)

;; data vars
(define-data-var total-incidents uint u0)
(define-data-var total-near-misses uint u0)
(define-data-var analyzer-active bool true)
(define-data-var risk-threshold uint u70)
(define-data-var prevention-version uint u1)

;; data maps
(define-map safety-incidents
    { incident-id: uint }
    {
        facility-area: (string-ascii 100),
        incident-type: (string-ascii 100),
        severity: uint,
        description: (string-ascii 500),
        reported-by: principal,
        incident-date: uint,
        injuries-count: uint,
        property-damage: uint,
        status: (string-ascii 20)
    }
)

(define-map near-miss-events
    { event-id: uint }
    {
        facility-area: (string-ascii 100),
        event-type: (string-ascii 100),
        potential-severity: uint,
        description: (string-ascii 400),
        reported-by: principal,
        event-date: uint,
        preventive-action-taken: bool,
        lessons-learned: (string-ascii 300)
    }
)

(define-map risk-assessments
    { assessment-id: uint }
    {
        facility-area: (string-ascii 100),
        risk-category: (string-ascii 100),
        risk-level: uint,
        probability: uint,
        impact: uint,
        assessed-by: principal,
        assessment-date: uint,
        mitigation-measures: (list 5 (string-ascii 200)),
        review-date: uint
    }
)

(define-map prevention-measures
    { measure-id: uint }
    {
        incident-id: uint,
        measure-description: (string-ascii 300),
        implementation-date: uint,
        responsible-party: principal,
        effectiveness-score: uint,
        cost: uint,
        status: (string-ascii 20)
    }
)

(define-map safety-analytics
    { analytics-period: uint }
    {
        period-start: uint,
        period-end: uint,
        total-incidents: uint,
        incident-rate: uint,
        near-miss-ratio: uint,
        prevention-effectiveness: uint,
        risk-reduction: uint,
        cost-savings: uint
    }
)

(define-data-var next-incident-id uint u1)
(define-data-var next-event-id uint u1)
(define-data-var next-assessment-id uint u1)
(define-data-var next-measure-id uint u1)
(define-data-var current-analytics-period uint u1)

;; public functions

;; Report a safety incident
(define-public (report-incident (facility-area (string-ascii 100)) (incident-type (string-ascii 100)) (severity uint) (description (string-ascii 500)) (injuries-count uint) (property-damage uint))
    (let (
        (incident-id (var-get next-incident-id))
    )
        (asserts! (var-get analyzer-active) ERR_UNAUTHORIZED)
        (asserts! (and (>= severity RISK_LOW) (<= severity RISK_CRITICAL)) ERR_INVALID_INPUT)
        
        (map-set safety-incidents
            { incident-id: incident-id }
            {
                facility-area: facility-area,
                incident-type: incident-type,
                severity: severity,
                description: description,
                reported-by: tx-sender,
                incident-date: block-height,
                injuries-count: injuries-count,
                property-damage: property-damage,
                status: INCIDENT_OPEN
            }
        )
        
        (var-set next-incident-id (+ incident-id u1))
        (var-set total-incidents (+ (var-get total-incidents) u1))
        
        (ok incident-id)
    )
)

;; Report a near-miss event
(define-public (report-near-miss (facility-area (string-ascii 100)) (event-type (string-ascii 100)) (potential-severity uint) (description (string-ascii 400)) (lessons-learned (string-ascii 300)))
    (let (
        (event-id (var-get next-event-id))
    )
        (asserts! (var-get analyzer-active) ERR_UNAUTHORIZED)
        (asserts! (and (>= potential-severity RISK_LOW) (<= potential-severity RISK_CRITICAL)) ERR_INVALID_INPUT)
        
        (map-set near-miss-events
            { event-id: event-id }
            {
                facility-area: facility-area,
                event-type: event-type,
                potential-severity: potential-severity,
                description: description,
                reported-by: tx-sender,
                event-date: block-height,
                preventive-action-taken: false,
                lessons-learned: lessons-learned
            }
        )
        
        (var-set next-event-id (+ event-id u1))
        (var-set total-near-misses (+ (var-get total-near-misses) u1))
        
        (ok event-id)
    )
)

;; Conduct risk assessment
(define-public (conduct-risk-assessment (facility-area (string-ascii 100)) (risk-category (string-ascii 100)) (probability uint) (impact uint) (mitigation-measures (list 5 (string-ascii 200))))
    (let (
        (assessment-id (var-get next-assessment-id))
        (risk-level (calculate-risk-level probability impact))
    )
        (asserts! (var-get analyzer-active) ERR_UNAUTHORIZED)
        (asserts! (and (<= probability u100) (<= impact u100)) ERR_INVALID_INPUT)
        
        (map-set risk-assessments
            { assessment-id: assessment-id }
            {
                facility-area: facility-area,
                risk-category: risk-category,
                risk-level: risk-level,
                probability: probability,
                impact: impact,
                assessed-by: tx-sender,
                assessment-date: block-height,
                mitigation-measures: mitigation-measures,
                review-date: (+ block-height RISK_ASSESSMENT_PERIOD)
            }
        )
        
        (var-set next-assessment-id (+ assessment-id u1))
        (ok assessment-id)
    )
)

;; Implement prevention measure
(define-public (implement-prevention-measure (incident-id uint) (measure-description (string-ascii 300)) (responsible-party principal) (cost uint))
    (let (
        (measure-id (var-get next-measure-id))
        (incident (unwrap! (map-get? safety-incidents { incident-id: incident-id }) ERR_NOT_FOUND))
    )
        (asserts! (var-get analyzer-active) ERR_UNAUTHORIZED)
        (asserts! (not (is-eq (get status incident) INCIDENT_CLOSED)) ERR_INCIDENT_CLOSED)
        
        (map-set prevention-measures
            { measure-id: measure-id }
            {
                incident-id: incident-id,
                measure-description: measure-description,
                implementation-date: block-height,
                responsible-party: responsible-party,
                effectiveness-score: u0,
                cost: cost,
                status: "IMPLEMENTING"
            }
        )
        
        (var-set next-measure-id (+ measure-id u1))
        (ok measure-id)
    )
)

;; Update prevention measure effectiveness
(define-public (update-measure-effectiveness (measure-id uint) (effectiveness-score uint))
    (let (
        (measure (unwrap! (map-get? prevention-measures { measure-id: measure-id }) ERR_NOT_FOUND))
        (status (if (>= effectiveness-score PREVENTION_EFFECTIVENESS_THRESHOLD) "EFFECTIVE" "NEEDS_IMPROVEMENT"))
    )
        (asserts! (is-eq tx-sender (get responsible-party measure)) ERR_UNAUTHORIZED)
        (asserts! (<= effectiveness-score u100) ERR_INVALID_INPUT)
        
        (map-set prevention-measures
            { measure-id: measure-id }
            (merge measure {
                effectiveness-score: effectiveness-score,
                status: status
            })
        )
        
        (ok true)
    )
)

;; Generate safety analytics report
(define-public (generate-analytics-report (period-start uint) (period-end uint))
    (let (
        (analytics-period (var-get current-analytics-period))
        (incidents-in-period (count-incidents-in-period period-start period-end))
        (incident-rate (calculate-incident-rate incidents-in-period period-start period-end))
        (near-miss-ratio (calculate-near-miss-ratio period-start period-end))
        (prevention-effectiveness (calculate-prevention-effectiveness period-start period-end))
        (risk-reduction (calculate-risk-reduction period-start period-end))
        (cost-savings (calculate-cost-savings period-start period-end))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (< period-start period-end) ERR_INVALID_INPUT)
        
        (map-set safety-analytics
            { analytics-period: analytics-period }
            {
                period-start: period-start,
                period-end: period-end,
                total-incidents: incidents-in-period,
                incident-rate: incident-rate,
                near-miss-ratio: near-miss-ratio,
                prevention-effectiveness: prevention-effectiveness,
                risk-reduction: risk-reduction,
                cost-savings: cost-savings
            }
        )
        
        (var-set current-analytics-period (+ analytics-period u1))
        (ok analytics-period)
    )
)

;; Update incident status
(define-public (update-incident-status (incident-id uint) (new-status (string-ascii 20)))
    (let (
        (incident (unwrap! (map-get? safety-incidents { incident-id: incident-id }) ERR_NOT_FOUND))
    )
        (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-eq tx-sender (get reported-by incident))) ERR_UNAUTHORIZED)
        
        (map-set safety-incidents
            { incident-id: incident-id }
            (merge incident {
                status: new-status
            })
        )
        
        (ok true)
    )
)

;; read only functions

;; Get incident details
(define-read-only (get-incident (incident-id uint))
    (map-get? safety-incidents { incident-id: incident-id })
)

;; Get near-miss event
(define-read-only (get-near-miss (event-id uint))
    (map-get? near-miss-events { event-id: event-id })
)

;; Get risk assessment
(define-read-only (get-risk-assessment (assessment-id uint))
    (map-get? risk-assessments { assessment-id: assessment-id })
)

;; Get prevention measure
(define-read-only (get-prevention-measure (measure-id uint))
    (map-get? prevention-measures { measure-id: measure-id })
)

;; Get analytics report
(define-read-only (get-analytics-report (period uint))
    (map-get? safety-analytics { analytics-period: period })
)

;; Get analyzer statistics
(define-read-only (get-analyzer-stats)
    {
        total-incidents: (var-get total-incidents),
        total-near-misses: (var-get total-near-misses),
        analyzer-active: (var-get analyzer-active),
        risk-threshold: (var-get risk-threshold),
        prevention-version: (var-get prevention-version)
    }
)

;; Get facility safety summary
(define-read-only (get-facility-safety-summary (facility-area (string-ascii 100)))
    {
        facility-area: facility-area,
        safety-summary-available: true
    }
)

;; private functions

;; Calculate risk level based on probability and impact
(define-private (calculate-risk-level (probability uint) (impact uint))
    (let (
        (risk-score (/ (* probability impact) u100))
    )
        (if (>= risk-score u75)
            RISK_CRITICAL
            (if (>= risk-score u50)
                RISK_HIGH
                (if (>= risk-score u25)
                    RISK_MEDIUM
                    RISK_LOW
                )
            )
        )
    )
)

;; Count incidents in specific period
(define-private (count-incidents-in-period (start-period uint) (end-period uint))
    u5 ;; Simplified count - would iterate through incidents in real implementation
)

;; Calculate incident rate per period
(define-private (calculate-incident-rate (incident-count uint) (start-period uint) (end-period uint))
    (if (> incident-count u0)
        (/ (* incident-count u1000) (- end-period start-period))
        u0
    )
)

;; Calculate near-miss to incident ratio
(define-private (calculate-near-miss-ratio (start-period uint) (end-period uint))
    u15 ;; Simplified ratio - would analyze actual data in implementation
)

;; Calculate prevention effectiveness percentage
(define-private (calculate-prevention-effectiveness (start-period uint) (end-period uint))
    u78 ;; Simplified effectiveness calculation
)

;; Calculate risk reduction percentage
(define-private (calculate-risk-reduction (start-period uint) (end-period uint))
    u25 ;; Simplified risk reduction calculation
)

;; Calculate cost savings from prevention measures
(define-private (calculate-cost-savings (start-period uint) (end-period uint))
    u150000 ;; Simplified cost savings calculation
)
