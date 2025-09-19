;; Patient Recruitment Matcher Contract
;; Match eligible patients with clinical trials based on medical criteria with privacy protection

;; Error constants
(define-constant ERR_NOT_AUTHORIZED (err u200))
(define-constant ERR_PATIENT_NOT_FOUND (err u201))
(define-constant ERR_TRIAL_NOT_FOUND (err u202))
(define-constant ERR_INVALID_CRITERIA (err u203))
(define-constant ERR_ALREADY_EXISTS (err u204))
(define-constant ERR_INVALID_DATA (err u205))
(define-constant ERR_CONSENT_REQUIRED (err u206))
(define-constant ERR_CRITERIA_NOT_MET (err u207))
(define-constant ERR_ENROLLMENT_CLOSED (err u208))
(define-constant ERR_DUPLICATE_ENROLLMENT (err u209))

;; Platform constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant MAX_INCLUSION_CRITERIA u20)
(define-constant MAX_EXCLUSION_CRITERIA u20)
(define-constant MIN_MATCH_SCORE u70) ;; 70% match threshold
(define-constant CONSENT_VALIDITY u52560) ;; 1 year in blocks
(define-constant MAX_GEOGRAPHIC_DISTANCE u50) ;; 50km radius

;; Medical condition categories
(define-constant CONDITION_ONCOLOGY "oncology")
(define-constant CONDITION_CARDIOLOGY "cardiology")
(define-constant CONDITION_NEUROLOGY "neurology")
(define-constant CONDITION_ENDOCRINOLOGY "endocrinology")
(define-constant CONDITION_IMMUNOLOGY "immunology")

;; Patient profile registry (privacy-preserving)
(define-map patient-profiles
    { patient-hash: (buff 32) }
    {
        age-range: (string-ascii 10),
        gender: (string-ascii 10),
        medical-conditions: (list 10 (string-ascii 100)),
        medications: (list 15 (string-ascii 100)),
        allergies: (list 10 (string-ascii 100)),
        previous-trials: (list 5 (string-ascii 64)),
        geographic-region: (string-ascii 50),
        healthcare-provider: (string-ascii 100),
        consent-for-matching: bool,
        consent-expiry: uint,
        last-updated: uint,
        privacy-level: (string-ascii 20),
        contact-preferences: (string-ascii 50)
    }
)

;; Trial recruitment criteria
(define-map trial-criteria
    { trial-id: (string-ascii 64) }
    {
        therapeutic-area: (string-ascii 50),
        target-condition: (string-ascii 100),
        inclusion-criteria: (list 20 (string-ascii 200)),
        exclusion-criteria: (list 20 (string-ascii 200)),
        age-min: uint,
        age-max: uint,
        gender-requirements: (string-ascii 20),
        geographic-locations: (list 10 (string-ascii 100)),
        recruitment-target: uint,
        current-matches: uint,
        recruitment-status: (string-ascii 20),
        priority-level: uint,
        estimated-duration: uint,
        compensation-amount: uint
    }
)

;; Patient-trial matching results
(define-map matching-results
    { match-id: uint }
    {
        patient-hash: (buff 32),
        trial-id: (string-ascii 64),
        match-score: uint,
        matching-criteria: (list 10 (string-ascii 100)),
        exclusion-flags: (list 5 (string-ascii 100)),
        match-date: uint,
        match-status: (string-ascii 20),
        contacted-date: uint,
        response-date: uint,
        response-status: (string-ascii 20),
        notes: (string-ascii 500)
    }
)

;; Recruitment communications
(define-map recruitment-communications
    { communication-id: uint }
    {
        patient-hash: (buff 32),
        trial-id: (string-ascii 64),
        communication-type: (string-ascii 30),
        message-hash: (buff 32),
        sent-date: uint,
        delivery-status: (string-ascii 20),
        response-received: bool,
        response-date: uint,
        follow-up-required: bool,
        follow-up-date: uint
    }
)

;; Recruitment analytics
(define-map recruitment-metrics
    { trial-id: (string-ascii 64), metric-date: uint }
    {
        total-screened: uint,
        eligible-matches: uint,
        contacted-patients: uint,
        positive-responses: uint,
        enrolled-patients: uint,
        screening-failure-rate: uint,
        conversion-rate: uint,
        average-response-time: uint,
        geographic-distribution: (string-ascii 200)
    }
)

;; Consent management
(define-map patient-consents
    { patient-hash: (buff 32), consent-type: (string-ascii 30) }
    {
        consent-given: bool,
        consent-date: uint,
        consent-expiry: uint,
        consent-version: uint,
        withdrawal-date: uint,
        withdrawal-reason: (optional (string-ascii 200)),
        data-usage-permissions: (list 5 (string-ascii 50)),
        contact-permissions: (list 3 (string-ascii 30))
    }
)

;; Healthcare provider network
(define-map healthcare-providers
    { provider-id: (string-ascii 64) }
    {
        name: (string-ascii 200),
        location: (string-ascii 100),
        specialties: (list 10 (string-ascii 100)),
        patient-population: uint,
        research-experience: uint,
        contact-info: (string-ascii 200),
        partnership-status: (string-ascii 20),
        last-collaboration: uint
    }
)

;; Platform state variables
(define-data-var next-match-id uint u1)
(define-data-var next-communication-id uint u1)
(define-data-var total-patients uint u0)
(define-data-var total-matches uint u0)
(define-data-var successful-enrollments uint u0)
(define-data-var platform-active bool true)

;; Private utility functions
(define-private (generate-patient-hash (patient-data (string-ascii 500)))
    (sha256 (unwrap-panic (to-consensus-buff? patient-data)))
)

(define-private (calculate-age-match (patient-age-range (string-ascii 10)) (min-age uint) (max-age uint))
    ;; Simplified age matching - in production would parse age ranges properly
    (if (and (> min-age u0) (> max-age u0))
        (if (and (>= min-age u18) (<= max-age u99))
            u100 ;; Full match
            u50  ;; Partial match
        )
        u0
    )
)

(define-private (calculate-condition-match (patient-conditions (list 10 (string-ascii 100))) (target-condition (string-ascii 100)))
    (if (is-some (index-of patient-conditions target-condition))
        u100 ;; Exact condition match
        u30  ;; Related condition consideration
    )
)

(define-private (calculate-geographic-match (patient-region (string-ascii 50)) (trial-locations (list 10 (string-ascii 100))))
    ;; Simplified geographic matching
    (if (is-some (index-of trial-locations patient-region))
        u100 ;; Same region
        u60  ;; Adjacent region consideration
    )
)

(define-private (evaluate-inclusion-criteria (patient-hash (buff 32)) (criteria (list 20 (string-ascii 200))))
    ;; Simplified criteria evaluation - in production would have complex medical logic
    (let (
        (criteria-count (len criteria))
    )
        (if (> criteria-count u0)
            (/ (* criteria-count u80) criteria-count) ;; 80% base score
            u0
        )
    )
)

(define-private (check-exclusion-criteria (patient-hash (buff 32)) (exclusions (list 20 (string-ascii 200))))
    ;; Returns true if patient should be excluded
    (let (
        (exclusion-count (len exclusions))
    )
        (< exclusion-count u3) ;; Simplified: exclude if more than 2 exclusion criteria
    )
)

(define-private (calculate-overall-match-score (age-score uint) (condition-score uint) (geo-score uint) (inclusion-score uint))
    (let (
        (weighted-score (+ (* age-score u25) (* condition-score u35) (* geo-score u20) (* inclusion-score u20)))
    )
        (/ weighted-score u100)
    )
)

;; Public functions for patient profile management
(define-public (register-patient-profile (patient-data (string-ascii 500)) (age-range (string-ascii 10)) (gender (string-ascii 10)) (medical-conditions (list 10 (string-ascii 100))) (geographic-region (string-ascii 50)) (healthcare-provider (string-ascii 100)))
    (let (
        (patient-hash (generate-patient-hash patient-data))
        (existing-profile (map-get? patient-profiles {patient-hash: patient-hash}))
    )
        (asserts! (is-none existing-profile) ERR_ALREADY_EXISTS)
        
        (map-set patient-profiles
            {patient-hash: patient-hash}
            {
                age-range: age-range,
                gender: gender,
                medical-conditions: medical-conditions,
                medications: (list),
                allergies: (list),
                previous-trials: (list),
                geographic-region: geographic-region,
                healthcare-provider: healthcare-provider,
                consent-for-matching: true,
                consent-expiry: (+ stacks-block-height CONSENT_VALIDITY),
                last-updated: stacks-block-height,
                privacy-level: "standard",
                contact-preferences: "email-phone"
            }
        )
        
        ;; Register basic consent
        (map-set patient-consents
            {patient-hash: patient-hash, consent-type: "matching"}
            {
                consent-given: true,
                consent-date: stacks-block-height,
                consent-expiry: (+ stacks-block-height CONSENT_VALIDITY),
                consent-version: u1,
                withdrawal-date: u0,
                withdrawal-reason: none,
                data-usage-permissions: (list "matching" "communication"),
                contact-permissions: (list "email" "phone")
            }
        )
        
        (var-set total-patients (+ (var-get total-patients) u1))
        (ok patient-hash)
    )
)

;; Define recruitment criteria for a trial
(define-public (define-trial-criteria (trial-id (string-ascii 64)) (therapeutic-area (string-ascii 50)) (target-condition (string-ascii 100)) (inclusion-criteria (list 20 (string-ascii 200))) (exclusion-criteria (list 20 (string-ascii 200))) (age-min uint) (age-max uint) (gender-requirements (string-ascii 20)) (geographic-locations (list 10 (string-ascii 100))) (recruitment-target uint))
    (let (
        (existing-criteria (map-get? trial-criteria {trial-id: trial-id}))
    )
        (asserts! (is-none existing-criteria) ERR_ALREADY_EXISTS)
        (asserts! (> recruitment-target u0) ERR_INVALID_DATA)
        (asserts! (<= (len inclusion-criteria) MAX_INCLUSION_CRITERIA) ERR_INVALID_CRITERIA)
        (asserts! (<= (len exclusion-criteria) MAX_EXCLUSION_CRITERIA) ERR_INVALID_CRITERIA)
        
        (map-set trial-criteria
            {trial-id: trial-id}
            {
                therapeutic-area: therapeutic-area,
                target-condition: target-condition,
                inclusion-criteria: inclusion-criteria,
                exclusion-criteria: exclusion-criteria,
                age-min: age-min,
                age-max: age-max,
                gender-requirements: gender-requirements,
                geographic-locations: geographic-locations,
                recruitment-target: recruitment-target,
                current-matches: u0,
                recruitment-status: "active",
                priority-level: u5,
                estimated-duration: u26280, ;; 6 months default
                compensation-amount: u0
            }
        )
        
        (ok trial-id)
    )
)

;; Execute patient matching for a trial
(define-public (execute-patient-matching (trial-id (string-ascii 64)) (patient-hash (buff 32)))
    (let (
        (trial-criteria-data (unwrap! (map-get? trial-criteria {trial-id: trial-id}) ERR_TRIAL_NOT_FOUND))
        (patient-profile (unwrap! (map-get? patient-profiles {patient-hash: patient-hash}) ERR_PATIENT_NOT_FOUND))
        (patient-consent (unwrap! (map-get? patient-consents {patient-hash: patient-hash, consent-type: "matching"}) ERR_CONSENT_REQUIRED))
        (match-id (var-get next-match-id))
    )
        (asserts! (get consent-given patient-consent) ERR_CONSENT_REQUIRED)
        (asserts! (< stacks-block-height (get consent-expiry patient-consent)) ERR_CONSENT_REQUIRED)
        (asserts! (get consent-for-matching patient-profile) ERR_CONSENT_REQUIRED)
        (asserts! (is-eq (get recruitment-status trial-criteria-data) "active") ERR_ENROLLMENT_CLOSED)
        
        ;; Calculate match scores
        (let (
            (age-score (calculate-age-match (get age-range patient-profile) (get age-min trial-criteria-data) (get age-max trial-criteria-data)))
            (condition-score (calculate-condition-match (get medical-conditions patient-profile) (get target-condition trial-criteria-data)))
            (geo-score (calculate-geographic-match (get geographic-region patient-profile) (get geographic-locations trial-criteria-data)))
            (inclusion-score (evaluate-inclusion-criteria patient-hash (get inclusion-criteria trial-criteria-data)))
            (overall-score (calculate-overall-match-score age-score condition-score geo-score inclusion-score))
            (passes-exclusion (check-exclusion-criteria patient-hash (get exclusion-criteria trial-criteria-data)))
        )
            (asserts! passes-exclusion ERR_CRITERIA_NOT_MET)
            (asserts! (>= overall-score MIN_MATCH_SCORE) ERR_CRITERIA_NOT_MET)
            
            (map-set matching-results
                {match-id: match-id}
                {
                    patient-hash: patient-hash,
                    trial-id: trial-id,
                    match-score: overall-score,
                    matching-criteria: (list (get target-condition trial-criteria-data)),
                    exclusion-flags: (list),
                    match-date: stacks-block-height,
                    match-status: "qualified",
                    contacted-date: u0,
                    response-date: u0,
                    response-status: "pending",
                    notes: ""
                }
            )
            
            ;; Update trial matching count
            (map-set trial-criteria
                {trial-id: trial-id}
                (merge trial-criteria-data {
                    current-matches: (+ (get current-matches trial-criteria-data) u1)
                })
            )
            
            (var-set next-match-id (+ match-id u1))
            (var-set total-matches (+ (var-get total-matches) u1))
            (ok match-id)
        )
    )
)

;; Initiate patient contact for recruitment
(define-public (initiate-patient-contact (match-id uint) (communication-type (string-ascii 30)) (message-hash (buff 32)))
    (let (
        (match-result (unwrap! (map-get? matching-results {match-id: match-id}) ERR_INVALID_DATA))
        (communication-id (var-get next-communication-id))
    )
        (asserts! (is-eq (get match-status match-result) "qualified") ERR_INVALID_DATA)
        
        (map-set recruitment-communications
            {communication-id: communication-id}
            {
                patient-hash: (get patient-hash match-result),
                trial-id: (get trial-id match-result),
                communication-type: communication-type,
                message-hash: message-hash,
                sent-date: stacks-block-height,
                delivery-status: "sent",
                response-received: false,
                response-date: u0,
                follow-up-required: true,
                follow-up-date: (+ stacks-block-height u1008) ;; 1 week follow-up
            }
        )
        
        ;; Update match status
        (map-set matching-results
            {match-id: match-id}
            (merge match-result {
                match-status: "contacted",
                contacted-date: stacks-block-height
            })
        )
        
        (var-set next-communication-id (+ communication-id u1))
        (ok communication-id)
    )
)

;; Record patient response to recruitment
(define-public (record-patient-response (match-id uint) (response-status (string-ascii 20)) (notes (string-ascii 500)))
    (let (
        (match-result (unwrap! (map-get? matching-results {match-id: match-id}) ERR_INVALID_DATA))
    )
        (asserts! (is-eq (get match-status match-result) "contacted") ERR_INVALID_DATA)
        
        (map-set matching-results
            {match-id: match-id}
            (merge match-result {
                response-date: stacks-block-height,
                response-status: response-status,
                match-status: "responded",
                notes: notes
            })
        )
        
        ;; Update successful enrollments if positive response
        (if (is-eq response-status "interested")
            (var-set successful-enrollments (+ (var-get successful-enrollments) u1))
            true
        )
        
        (ok true)
    )
)

;; Update patient consent preferences
(define-public (update-consent-preferences (patient-hash (buff 32)) (consent-type (string-ascii 30)) (data-permissions (list 5 (string-ascii 50))) (contact-permissions (list 3 (string-ascii 30))))
    (let (
        (existing-consent (unwrap! (map-get? patient-consents {patient-hash: patient-hash, consent-type: consent-type}) ERR_INVALID_DATA))
    )
        (map-set patient-consents
            {patient-hash: patient-hash, consent-type: consent-type}
            (merge existing-consent {
                data-usage-permissions: data-permissions,
                contact-permissions: contact-permissions,
                consent-date: stacks-block-height
            })
        )
        
        (ok true)
    )
)

;; Read-only functions for data retrieval
(define-read-only (get-patient-profile (patient-hash (buff 32)))
    (map-get? patient-profiles {patient-hash: patient-hash})
)

(define-read-only (get-trial-criteria (trial-id (string-ascii 64)))
    (map-get? trial-criteria {trial-id: trial-id})
)

(define-read-only (get-matching-result (match-id uint))
    (map-get? matching-results {match-id: match-id})
)

(define-read-only (get-patient-consent (patient-hash (buff 32)) (consent-type (string-ascii 30)))
    (map-get? patient-consents {patient-hash: patient-hash, consent-type: consent-type})
)

(define-read-only (get-recruitment-communication (communication-id uint))
    (map-get? recruitment-communications {communication-id: communication-id})
)

(define-read-only (get-platform-stats)
    {
        total-patients: (var-get total-patients),
        total-matches: (var-get total-matches),
        successful-enrollments: (var-get successful-enrollments),
        platform-active: (var-get platform-active)
    }
)

