;; Trial Data Integrity Contract
;; Ensure clinical trial data integrity with immutable record keeping and regulatory compliance

;; Error constants
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_TRIAL_NOT_FOUND (err u101))
(define-constant ERR_PATIENT_NOT_FOUND (err u102))
(define-constant ERR_INVALID_DATA (err u103))
(define-constant ERR_ALREADY_EXISTS (err u104))
(define-constant ERR_TRIAL_LOCKED (err u105))
(define-constant ERR_INVALID_PHASE (err u106))
(define-constant ERR_INSUFFICIENT_APPROVALS (err u107))
(define-constant ERR_EXPIRED_CONSENT (err u108))
(define-constant ERR_PROTOCOL_VIOLATION (err u109))

;; Platform constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant REQUIRED_SIGNATURES u3) ;; Multi-signature requirement
(define-constant CONSENT_DURATION u525600) ;; 1 year in blocks (10min blocks)
(define-constant MAX_ADVERSE_EVENTS u50)
(define-constant DATA_LOCK_PERIOD u144) ;; 24 hours in blocks

;; Clinical trial phases
(define-constant PHASE_PRECLINICAL "preclinical")
(define-constant PHASE_I "phase-1")
(define-constant PHASE_II "phase-2")
(define-constant PHASE_III "phase-3")
(define-constant PHASE_IV "phase-4")

;; Clinical trial registry
(define-map clinical-trials
    { trial-id: (string-ascii 64) }
    {
        title: (string-ascii 200),
        sponsor: principal,
        principal-investigator: principal,
        phase: (string-ascii 20),
        indication: (string-ascii 200),
        primary-endpoint: (string-ascii 300),
        secondary-endpoints: (string-ascii 500),
        target-enrollment: uint,
        current-enrollment: uint,
        start-date: uint,
        estimated-completion: uint,
        status: (string-ascii 20),
        protocol-version: uint,
        is-locked: bool,
        data-lock-date: uint,
        regulatory-approvals: (list 10 (string-ascii 50)),
        protocol-hash: (buff 32)
    }
)

;; Protocol amendments tracking
(define-map protocol-amendments
    { trial-id: (string-ascii 64), amendment-id: uint }
    {
        amendment-type: (string-ascii 50),
        description: (string-ascii 500),
        rationale: (string-ascii 300),
        approved-by: (list 10 principal),
        approval-date: uint,
        effective-date: uint,
        regulatory-approved: bool,
        protocol-hash: (buff 32),
        version: uint
    }
)

;; Patient enrollment and consent
(define-map patient-enrollment
    { trial-id: (string-ascii 64), patient-id: (string-ascii 64) }
    {
        enrollment-date: uint,
        consent-date: uint,
        consent-expiry: uint,
        consent-version: uint,
        randomization-code: (string-ascii 20),
        treatment-group: (string-ascii 50),
        enrollment-site: (string-ascii 100),
        principal-investigator: principal,
        status: (string-ascii 20),
        withdrawal-date: uint,
        withdrawal-reason: (optional (string-ascii 200))
    }
)

;; Clinical data entries
(define-map clinical-data
    { trial-id: (string-ascii 64), patient-id: (string-ascii 64), visit-id: uint }
    {
        visit-date: uint,
        visit-type: (string-ascii 50),
        data-points: (string-ascii 1000),
        efficacy-measures: (string-ascii 500),
        safety-assessments: (string-ascii 500),
        data-entry-date: uint,
        entered-by: principal,
        verified-by: (optional principal),
        verification-date: uint,
        data-hash: (buff 32),
        source-document-hash: (buff 32),
        quality-flags: (list 10 (string-ascii 30))
    }
)

;; Adverse events tracking
(define-map adverse-events
    { event-id: uint }
    {
        trial-id: (string-ascii 64),
        patient-id: (string-ascii 64),
        event-term: (string-ascii 200),
        severity: (string-ascii 20),
        relatedness: (string-ascii 30),
        outcome: (string-ascii 30),
        onset-date: uint,
        resolution-date: uint,
        reported-by: principal,
        report-date: uint,
        regulatory-reported: bool,
        regulatory-report-date: uint,
        follow-up-required: bool,
        description: (string-ascii 1000)
    }
)

;; Data integrity validations
(define-map data-validations
    { validation-id: uint }
    {
        trial-id: (string-ascii 64),
        validation-type: (string-ascii 50),
        data-reference: (string-ascii 100),
        validation-result: (string-ascii 20),
        validation-date: uint,
        validated-by: principal,
        discrepancies: (string-ascii 500),
        resolution-status: (string-ascii 20),
        resolution-date: uint
    }
)

;; Multi-signature approvals
(define-map approval-tracking
    { approval-id: uint }
    {
        trial-id: (string-ascii 64),
        approval-type: (string-ascii 50),
        required-signatures: uint,
        current-signatures: uint,
        signatories: (list 10 principal),
        approval-deadline: uint,
        status: (string-ascii 20),
        final-approval-date: uint
    }
)

;; Platform state variables
(define-data-var next-amendment-id uint u1)
(define-data-var next-adverse-event-id uint u1)
(define-data-var next-validation-id uint u1)
(define-data-var next-approval-id uint u1)
(define-data-var total-trials uint u0)
(define-data-var total-patients-enrolled uint u0)
(define-data-var platform-active bool true)

;; Private utility functions
(define-private (is-valid-phase (phase (string-ascii 20)))
    (or 
        (is-eq phase PHASE_PRECLINICAL)
        (is-eq phase PHASE_I)
        (is-eq phase PHASE_II)
        (is-eq phase PHASE_III)
        (is-eq phase PHASE_IV)
    )
)

(define-private (is-trial-sponsor (trial-id (string-ascii 64)) (user principal))
    (match (map-get? clinical-trials {trial-id: trial-id})
        trial-data (is-eq (get sponsor trial-data) user)
        false
    )
)

(define-private (is-principal-investigator (trial-id (string-ascii 64)) (user principal))
    (match (map-get? clinical-trials {trial-id: trial-id})
        trial-data (is-eq (get principal-investigator trial-data) user)
        false
    )
)

(define-private (can-modify-trial (trial-id (string-ascii 64)) (user principal))
    (or 
        (is-trial-sponsor trial-id user)
        (is-principal-investigator trial-id user)
        (is-eq user CONTRACT_OWNER)
    )
)

(define-private (validate-consent-active (trial-id (string-ascii 64)) (patient-id (string-ascii 64)))
    (match (map-get? patient-enrollment {trial-id: trial-id, patient-id: patient-id})
        enrollment-data
            (< stacks-block-height (get consent-expiry enrollment-data))
        false
    )
)

(define-private (generate-data-hash (data (string-ascii 1000)))
    (sha256 (unwrap-panic (to-consensus-buff? data)))
)

;; Public functions for trial management
(define-public (register-clinical-trial (trial-id (string-ascii 64)) (title (string-ascii 200)) (phase (string-ascii 20)) (indication (string-ascii 200)) (primary-endpoint (string-ascii 300)) (target-enrollment uint) (estimated-completion uint) (protocol-hash (buff 32)))
    (let (
        (existing-trial (map-get? clinical-trials {trial-id: trial-id}))
    )
        (asserts! (is-none existing-trial) ERR_ALREADY_EXISTS)
        (asserts! (is-valid-phase phase) ERR_INVALID_PHASE)
        (asserts! (> target-enrollment u0) ERR_INVALID_DATA)
        (asserts! (> estimated-completion stacks-block-height) ERR_INVALID_DATA)
        
        (map-set clinical-trials
            {trial-id: trial-id}
            {
                title: title,
                sponsor: tx-sender,
                principal-investigator: tx-sender,
                phase: phase,
                indication: indication,
                primary-endpoint: primary-endpoint,
                secondary-endpoints: "",
                target-enrollment: target-enrollment,
                current-enrollment: u0,
                start-date: stacks-block-height,
                estimated-completion: estimated-completion,
                status: "active",
                protocol-version: u1,
                is-locked: false,
                data-lock-date: u0,
                regulatory-approvals: (list),
                protocol-hash: protocol-hash
            }
        )
        
        (var-set total-trials (+ (var-get total-trials) u1))
        (ok trial-id)
    )
)

;; Enroll patient in clinical trial
(define-public (enroll-patient (trial-id (string-ascii 64)) (patient-id (string-ascii 64)) (randomization-code (string-ascii 20)) (treatment-group (string-ascii 50)) (enrollment-site (string-ascii 100)))
    (let (
        (trial-data (unwrap! (map-get? clinical-trials {trial-id: trial-id}) ERR_TRIAL_NOT_FOUND))
        (existing-enrollment (map-get? patient-enrollment {trial-id: trial-id, patient-id: patient-id}))
    )
        (asserts! (can-modify-trial trial-id tx-sender) ERR_NOT_AUTHORIZED)
        (asserts! (is-none existing-enrollment) ERR_ALREADY_EXISTS)
        (asserts! (not (get is-locked trial-data)) ERR_TRIAL_LOCKED)
        (asserts! (< (get current-enrollment trial-data) (get target-enrollment trial-data)) ERR_INVALID_DATA)
        
        (map-set patient-enrollment
            {trial-id: trial-id, patient-id: patient-id}
            {
                enrollment-date: stacks-block-height,
                consent-date: stacks-block-height,
                consent-expiry: (+ stacks-block-height CONSENT_DURATION),
                consent-version: (get protocol-version trial-data),
                randomization-code: randomization-code,
                treatment-group: treatment-group,
                enrollment-site: enrollment-site,
                principal-investigator: tx-sender,
                status: "enrolled",
                withdrawal-date: u0,
                withdrawal-reason: none
            }
        )
        
        ;; Update trial enrollment count
        (map-set clinical-trials
            {trial-id: trial-id}
            (merge trial-data {
                current-enrollment: (+ (get current-enrollment trial-data) u1)
            })
        )
        
        (var-set total-patients-enrolled (+ (var-get total-patients-enrolled) u1))
        (ok patient-id)
    )
)

;; Record clinical data entry
(define-public (record-clinical-data (trial-id (string-ascii 64)) (patient-id (string-ascii 64)) (visit-id uint) (visit-type (string-ascii 50)) (data-points (string-ascii 1000)) (efficacy-measures (string-ascii 500)) (safety-assessments (string-ascii 500)) (source-document-hash (buff 32)))
    (let (
        (trial-data (unwrap! (map-get? clinical-trials {trial-id: trial-id}) ERR_TRIAL_NOT_FOUND))
        (enrollment-data (unwrap! (map-get? patient-enrollment {trial-id: trial-id, patient-id: patient-id}) ERR_PATIENT_NOT_FOUND))
        (data-hash (generate-data-hash data-points))
    )
        (asserts! (can-modify-trial trial-id tx-sender) ERR_NOT_AUTHORIZED)
        (asserts! (not (get is-locked trial-data)) ERR_TRIAL_LOCKED)
        (asserts! (validate-consent-active trial-id patient-id) ERR_EXPIRED_CONSENT)
        (asserts! (is-eq (get status enrollment-data) "enrolled") ERR_INVALID_DATA)
        
        (map-set clinical-data
            {trial-id: trial-id, patient-id: patient-id, visit-id: visit-id}
            {
                visit-date: stacks-block-height,
                visit-type: visit-type,
                data-points: data-points,
                efficacy-measures: efficacy-measures,
                safety-assessments: safety-assessments,
                data-entry-date: stacks-block-height,
                entered-by: tx-sender,
                verified-by: none,
                verification-date: u0,
                data-hash: data-hash,
                source-document-hash: source-document-hash,
                quality-flags: (list)
            }
        )
        
        (ok data-hash)
    )
)

;; Report adverse event
(define-public (report-adverse-event (trial-id (string-ascii 64)) (patient-id (string-ascii 64)) (event-term (string-ascii 200)) (severity (string-ascii 20)) (relatedness (string-ascii 30)) (outcome (string-ascii 30)) (description (string-ascii 1000)))
    (let (
        (event-id (var-get next-adverse-event-id))
        (trial-data (unwrap! (map-get? clinical-trials {trial-id: trial-id}) ERR_TRIAL_NOT_FOUND))
        (enrollment-data (unwrap! (map-get? patient-enrollment {trial-id: trial-id, patient-id: patient-id}) ERR_PATIENT_NOT_FOUND))
    )
        (asserts! (can-modify-trial trial-id tx-sender) ERR_NOT_AUTHORIZED)
        (asserts! (is-eq (get status enrollment-data) "enrolled") ERR_INVALID_DATA)
        
        (map-set adverse-events
            {event-id: event-id}
            {
                trial-id: trial-id,
                patient-id: patient-id,
                event-term: event-term,
                severity: severity,
                relatedness: relatedness,
                outcome: outcome,
                onset-date: stacks-block-height,
                resolution-date: u0,
                reported-by: tx-sender,
                report-date: stacks-block-height,
                regulatory-reported: false,
                regulatory-report-date: u0,
                follow-up-required: true,
                description: description
            }
        )
        
        (var-set next-adverse-event-id (+ event-id u1))
        (ok event-id)
    )
)

;; Lock trial data for final analysis
(define-public (lock-trial-data (trial-id (string-ascii 64)))
    (let (
        (trial-data (unwrap! (map-get? clinical-trials {trial-id: trial-id}) ERR_TRIAL_NOT_FOUND))
    )
        (asserts! (is-trial-sponsor trial-id tx-sender) ERR_NOT_AUTHORIZED)
        (asserts! (not (get is-locked trial-data)) ERR_TRIAL_LOCKED)
        
        (map-set clinical-trials
            {trial-id: trial-id}
            (merge trial-data {
                is-locked: true,
                data-lock-date: stacks-block-height,
                status: "completed"
            })
        )
        
        (ok true)
    )
)

;; Create protocol amendment
(define-public (create-protocol-amendment (trial-id (string-ascii 64)) (amendment-type (string-ascii 50)) (description (string-ascii 500)) (rationale (string-ascii 300)) (protocol-hash (buff 32)))
    (let (
        (amendment-id (var-get next-amendment-id))
        (trial-data (unwrap! (map-get? clinical-trials {trial-id: trial-id}) ERR_TRIAL_NOT_FOUND))
    )
        (asserts! (can-modify-trial trial-id tx-sender) ERR_NOT_AUTHORIZED)
        (asserts! (not (get is-locked trial-data)) ERR_TRIAL_LOCKED)
        
        (map-set protocol-amendments
            {trial-id: trial-id, amendment-id: amendment-id}
            {
                amendment-type: amendment-type,
                description: description,
                rationale: rationale,
                approved-by: (list tx-sender),
                approval-date: u0,
                effective-date: u0,
                regulatory-approved: false,
                protocol-hash: protocol-hash,
                version: (+ (get protocol-version trial-data) u1)
            }
        )
        
        (var-set next-amendment-id (+ amendment-id u1))
        (ok amendment-id)
    )
)

;; Read-only functions for data retrieval
(define-read-only (get-trial-info (trial-id (string-ascii 64)))
    (map-get? clinical-trials {trial-id: trial-id})
)

(define-read-only (get-patient-enrollment (trial-id (string-ascii 64)) (patient-id (string-ascii 64)))
    (map-get? patient-enrollment {trial-id: trial-id, patient-id: patient-id})
)

(define-read-only (get-clinical-data (trial-id (string-ascii 64)) (patient-id (string-ascii 64)) (visit-id uint))
    (map-get? clinical-data {trial-id: trial-id, patient-id: patient-id, visit-id: visit-id})
)

(define-read-only (get-adverse-event (event-id uint))
    (map-get? adverse-events {event-id: event-id})
)

(define-read-only (get-protocol-amendment (trial-id (string-ascii 64)) (amendment-id uint))
    (map-get? protocol-amendments {trial-id: trial-id, amendment-id: amendment-id})
)

(define-read-only (get-platform-stats)
    {
        total-trials: (var-get total-trials),
        total-patients-enrolled: (var-get total-patients-enrolled),
        next-adverse-event-id: (var-get next-adverse-event-id),
        platform-active: (var-get platform-active)
    }
)

