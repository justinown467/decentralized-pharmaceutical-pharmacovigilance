;; Safety Monitoring Coordinator Smart Contract
;; Coordinate pharmaceutical safety monitoring and adverse event tracking

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-params (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-status (err u105))

;; Data Variables
(define-data-var next-event-id uint u1)
(define-data-var next-signal-id uint u1)
(define-data-var next-database-id uint u1)
(define-data-var safety-threshold uint u5)
(define-data-var monitoring-enabled bool true)

;; Adverse Event Status Types
(define-constant status-reported u1)
(define-constant status-investigating u2)
(define-constant status-confirmed u3)
(define-constant status-resolved u4)
(define-constant status-closed u5)

;; Safety Signal Severity Levels
(define-constant severity-low u1)
(define-constant severity-medium u2)
(define-constant severity-high u3)
(define-constant severity-critical u4)

;; Data Maps
(define-map adverse-events 
    { event-id: uint }
    {
        patient-id: (string-ascii 64),
        drug-name: (string-ascii 128),
        event-description: (string-ascii 512),
        severity: uint,
        reporter: principal,
        status: uint,
        timestamp: uint,
        follow-up-required: bool,
        regulatory-reported: bool
    }
)

(define-map safety-signals
    { signal-id: uint }
    {
        signal-name: (string-ascii 128),
        drug-name: (string-ascii 128),
        event-count: uint,
        severity-level: uint,
        risk-score: uint,
        detected-timestamp: uint,
        investigator: principal,
        status: uint,
        mitigation-actions: (string-ascii 512)
    }
)

(define-map safety-databases
    { database-id: uint }
    {
        database-name: (string-ascii 128),
        maintainer: principal,
        total-events: uint,
        last-updated: uint,
        access-level: uint,
        data-integrity-hash: (string-ascii 64)
    }
)

(define-map authorized-reporters
    { reporter: principal }
    {
        organization: (string-ascii 128),
        role: (string-ascii 64),
        authorization-level: uint,
        active: bool,
        authorized-timestamp: uint
    }
)

(define-map patient-safety-profiles
    { patient-id: (string-ascii 64) }
    {
        risk-factors: (string-ascii 256),
        medical-history: (string-ascii 512),
        concurrent-medications: (string-ascii 256),
        last-assessment: uint,
        safety-score: uint
    }
)

;; Authorization Functions
(define-private (is-contract-owner)
    (is-eq tx-sender contract-owner)
)

(define-private (is-authorized-reporter (reporter principal))
    (match (map-get? authorized-reporters { reporter: reporter })
        auth-data (get active auth-data)
        false
    )
)

;; Public Functions - Adverse Event Management
(define-public (report-adverse-event 
    (patient-id (string-ascii 64))
    (drug-name (string-ascii 128))
    (event-description (string-ascii 512))
    (severity uint)
    (follow-up-required bool)
)
    (let 
        (
            (event-id (var-get next-event-id))
            (current-timestamp u1)
        )
        (asserts! (var-get monitoring-enabled) (err u106))
        (asserts! (is-authorized-reporter tx-sender) err-unauthorized)
        (asserts! (and (>= severity u1) (<= severity u4)) err-invalid-params)
        (asserts! (> (len patient-id) u0) err-invalid-params)
        (asserts! (> (len drug-name) u0) err-invalid-params)
        
        (map-set adverse-events
            { event-id: event-id }
            {
                patient-id: patient-id,
                drug-name: drug-name,
                event-description: event-description,
                severity: severity,
                reporter: tx-sender,
                status: status-reported,
                timestamp: current-timestamp,
                follow-up-required: follow-up-required,
                regulatory-reported: false
            }
        )
        
        (var-set next-event-id (+ event-id u1))
        (unwrap-panic (check-safety-signals drug-name severity))
        (ok event-id)
    )
)

(define-public (update-event-status 
    (event-id uint)
    (new-status uint)
    (notes (string-ascii 256))
)
    (let
        (
            (event-data (unwrap! (map-get? adverse-events { event-id: event-id }) err-not-found))
        )
        (asserts! (is-authorized-reporter tx-sender) err-unauthorized)
        (asserts! (and (>= new-status u1) (<= new-status u5)) err-invalid-status)
        
        (map-set adverse-events
            { event-id: event-id }
            (merge event-data { status: new-status })
        )
        (ok true)
    )
)

;; Safety Signal Detection
(define-private (check-safety-signals (drug-name (string-ascii 128)) (severity uint))
    (let
        (
            (signal-id (var-get next-signal-id))
            (risk-score (* severity u10))
            (current-timestamp u1)
        )
        (if (>= severity (var-get safety-threshold))
            (begin
                (map-set safety-signals
                    { signal-id: signal-id }
                    {
                        signal-name: "Automated Detection",
                        drug-name: drug-name,
                        event-count: u1,
                        severity-level: severity,
                        risk-score: risk-score,
                        detected-timestamp: current-timestamp,
                        investigator: contract-owner,
                        status: status-investigating,
                        mitigation-actions: "Initial assessment required"
                    }
                )
                (var-set next-signal-id (+ signal-id u1))
                (ok signal-id)
            )
            (ok u0)
        )
    )
)

(define-public (create-safety-signal
    (signal-name (string-ascii 128))
    (drug-name (string-ascii 128))
    (event-count uint)
    (severity-level uint)
    (risk-score uint)
    (mitigation-actions (string-ascii 512))
)
    (let
        (
            (signal-id (var-get next-signal-id))
            (current-timestamp u1)
        )
        (asserts! (is-authorized-reporter tx-sender) err-unauthorized)
        (asserts! (and (>= severity-level u1) (<= severity-level u4)) err-invalid-params)
        (asserts! (> event-count u0) err-invalid-params)
        
        (map-set safety-signals
            { signal-id: signal-id }
            {
                signal-name: signal-name,
                drug-name: drug-name,
                event-count: event-count,
                severity-level: severity-level,
                risk-score: risk-score,
                detected-timestamp: current-timestamp,
                investigator: tx-sender,
                status: status-investigating,
                mitigation-actions: mitigation-actions
            }
        )
        
        (var-set next-signal-id (+ signal-id u1))
        (ok signal-id)
    )
)

;; Safety Database Management
(define-public (create-safety-database
    (database-name (string-ascii 128))
    (access-level uint)
    (data-integrity-hash (string-ascii 64))
)
    (let
        (
            (database-id (var-get next-database-id))
            (current-timestamp u1)
        )
        (asserts! (is-authorized-reporter tx-sender) err-unauthorized)
        (asserts! (> (len database-name) u0) err-invalid-params)
        (asserts! (and (>= access-level u1) (<= access-level u5)) err-invalid-params)
        
        (map-set safety-databases
            { database-id: database-id }
            {
                database-name: database-name,
                maintainer: tx-sender,
                total-events: u0,
                last-updated: current-timestamp,
                access-level: access-level,
                data-integrity-hash: data-integrity-hash
            }
        )
        
        (var-set next-database-id (+ database-id u1))
        (ok database-id)
    )
)

(define-public (update-database-integrity
    (database-id uint)
    (new-hash (string-ascii 64))
    (event-count uint)
)
    (let
        (
            (database-data (unwrap! (map-get? safety-databases { database-id: database-id }) err-not-found))
            (current-timestamp u1)
        )
        (asserts! (is-eq tx-sender (get maintainer database-data)) err-unauthorized)
        
        (map-set safety-databases
            { database-id: database-id }
            (merge database-data {
                total-events: event-count,
                last-updated: current-timestamp,
                data-integrity-hash: new-hash
            })
        )
        (ok true)
    )
)

;; Reporter Authorization Management
(define-public (authorize-reporter
    (reporter principal)
    (organization (string-ascii 128))
    (role (string-ascii 64))
    (authorization-level uint)
)
    (begin
        (asserts! (is-contract-owner) err-owner-only)
        (asserts! (and (>= authorization-level u1) (<= authorization-level u5)) err-invalid-params)
        
        (map-set authorized-reporters
            { reporter: reporter }
            {
                organization: organization,
                role: role,
                authorization-level: authorization-level,
                active: true,
                authorized-timestamp: u1
            }
        )
        (ok true)
    )
)

(define-public (revoke-reporter-authorization (reporter principal))
    (let
        (
            (reporter-data (unwrap! (map-get? authorized-reporters { reporter: reporter }) err-not-found))
        )
        (asserts! (is-contract-owner) err-owner-only)
        
        (map-set authorized-reporters
            { reporter: reporter }
            (merge reporter-data { active: false })
        )
        (ok true)
    )
)

;; Patient Safety Profile Management
(define-public (create-patient-safety-profile
    (patient-id (string-ascii 64))
    (risk-factors (string-ascii 256))
    (medical-history (string-ascii 512))
    (concurrent-medications (string-ascii 256))
    (safety-score uint)
)
    (begin
        (asserts! (is-authorized-reporter tx-sender) err-unauthorized)
        (asserts! (> (len patient-id) u0) err-invalid-params)
        (asserts! (<= safety-score u100) err-invalid-params)
        
        (map-set patient-safety-profiles
            { patient-id: patient-id }
            {
                risk-factors: risk-factors,
                medical-history: medical-history,
                concurrent-medications: concurrent-medications,
                last-assessment: u1,
                safety-score: safety-score
            }
        )
        (ok true)
    )
)

;; Admin Functions
(define-public (set-safety-threshold (new-threshold uint))
    (begin
        (asserts! (is-contract-owner) err-owner-only)
        (asserts! (and (>= new-threshold u1) (<= new-threshold u10)) err-invalid-params)
        (var-set safety-threshold new-threshold)
        (ok true)
    )
)

(define-public (toggle-monitoring (enabled bool))
    (begin
        (asserts! (is-contract-owner) err-owner-only)
        (var-set monitoring-enabled enabled)
        (ok true)
    )
)

;; Read-Only Functions
(define-read-only (get-adverse-event (event-id uint))
    (map-get? adverse-events { event-id: event-id })
)

(define-read-only (get-safety-signal (signal-id uint))
    (map-get? safety-signals { signal-id: signal-id })
)

(define-read-only (get-safety-database (database-id uint))
    (map-get? safety-databases { database-id: database-id })
)

(define-read-only (get-reporter-authorization (reporter principal))
    (map-get? authorized-reporters { reporter: reporter })
)

(define-read-only (get-patient-safety-profile (patient-id (string-ascii 64)))
    (map-get? patient-safety-profiles { patient-id: patient-id })
)

(define-read-only (get-safety-threshold)
    (var-get safety-threshold)
)

(define-read-only (get-monitoring-status)
    (var-get monitoring-enabled)
)

(define-read-only (get-next-event-id)
    (var-get next-event-id)
)

(define-read-only (get-next-signal-id)
    (var-get next-signal-id)
)

(define-read-only (get-contract-owner)
    contract-owner
)


;; title: safety-monitoring-coordinator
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

