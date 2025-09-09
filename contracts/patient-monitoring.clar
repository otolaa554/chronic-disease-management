;; Chronic Disease Management Smart Contract
;; Comprehensive patient monitoring system with medication adherence, symptom tracking, provider alerts, and care plan adjustments

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u1))
(define-constant ERR_NOT_FOUND (err u2))
(define-constant ERR_INVALID_SEVERITY (err u3))
(define-constant ERR_INVALID_STATUS (err u4))
(define-constant ERR_FUTURE_DATE (err u5))
(define-constant ERR_INVALID_SCORE (err u6))

;; Data Variables
(define-data-var next-patient-id uint u1)
(define-data-var next-record-id uint u1)
(define-data-var next-alert-id uint u1)

;; Data Maps
;; Patient Records
(define-map patients
    uint
    {
        wallet: principal,
        name: (string-ascii 50),
        condition: (string-ascii 100),
        provider: principal,
        status: (string-ascii 20),
        created-at: uint
    }
)

;; Care Plans
(define-map care-plans
    uint
    {
        patient-id: uint,
        medications: (list 10 (string-ascii 50)),
        frequency: (string-ascii 50),
        target-metrics: (string-ascii 200),
        updated-by: principal,
        updated-at: uint
    }
)

;; Medication Adherence Records
(define-map medication-records
    uint
    {
        patient-id: uint,
        medication: (string-ascii 50),
        taken: bool,
        scheduled-time: uint,
        actual-time: (optional uint),
        notes: (string-ascii 200)
    }
)

;; Symptom Tracking Records
(define-map symptom-records
    uint
    {
        patient-id: uint,
        symptoms: (string-ascii 300),
        severity: uint,
        recorded-at: uint,
        additional-notes: (string-ascii 200)
    }
)

;; Provider Alerts
(define-map provider-alerts
    uint
    {
        patient-id: uint,
        alert-type: (string-ascii 30),
        message: (string-ascii 200),
        severity: uint,
        status: (string-ascii 20),
        created-at: uint,
        resolved-at: (optional uint)
    }
)

;; Patient Authorization (who can access patient data)
(define-map patient-authorizations
    { patient-id: uint, authorized-party: principal }
    bool
)

;; Read-only functions
(define-read-only (get-patient (patient-id uint))
    (map-get? patients patient-id)
)

(define-read-only (get-care-plan (patient-id uint))
    (map-get? care-plans patient-id)
)

(define-read-only (get-medication-record (record-id uint))
    (map-get? medication-records record-id)
)

(define-read-only (get-symptom-record (record-id uint))
    (map-get? symptom-records record-id)
)

(define-read-only (get-provider-alert (alert-id uint))
    (map-get? provider-alerts alert-id)
)

(define-read-only (is-authorized (patient-id uint) (party principal))
    (default-to false (map-get? patient-authorizations { patient-id: patient-id, authorized-party: party }))
)

(define-read-only (get-patient-adherence-score (patient-id uint))
    (let 
        (
            (patient (unwrap! (get-patient patient-id) (err u0)))
        )
        ;; Simple adherence calculation - in production would analyze multiple records
        (ok u85) ;; Returns 85% adherence score as example
    )
)

;; Private functions
(define-private (is-valid-severity (severity uint))
    (and (>= severity u1) (<= severity u5))
)

(define-private (is-patient-or-provider (patient-id uint))
    (let 
        (
            (patient (unwrap! (get-patient patient-id) false))
        )
        (or 
            (is-eq tx-sender (get wallet patient))
            (is-eq tx-sender (get provider patient))
            (is-authorized patient-id tx-sender)
        )
    )
)

;; Public functions
(define-public (register-patient (name (string-ascii 50)) (condition (string-ascii 100)) (provider principal))
    (let 
        (
            (patient-id (var-get next-patient-id))
        )
        (map-set patients patient-id
            {
                wallet: tx-sender,
                name: name,
                condition: condition,
                provider: provider,
                status: "active",
                created-at: stacks-block-height
            }
        )
        (var-set next-patient-id (+ patient-id u1))
        ;; Auto-authorize provider to access patient data
        (map-set patient-authorizations { patient-id: patient-id, authorized-party: provider } true)
        (ok patient-id)
    )
)

(define-public (create-care-plan 
    (patient-id uint) 
    (medications (list 10 (string-ascii 50))) 
    (frequency (string-ascii 50)) 
    (target-metrics (string-ascii 200))
)
    (let 
        (
            (patient (unwrap! (get-patient patient-id) ERR_NOT_FOUND))
        )
        ;; Only provider can create/update care plans
        (asserts! (is-eq tx-sender (get provider patient)) ERR_UNAUTHORIZED)
        
        (map-set care-plans patient-id
            {
                patient-id: patient-id,
                medications: medications,
                frequency: frequency,
                target-metrics: target-metrics,
                updated-by: tx-sender,
                updated-at: stacks-block-height
            }
        )
        (ok true)
    )
)

(define-public (record-medication-adherence 
    (patient-id uint) 
    (medication (string-ascii 50)) 
    (taken bool) 
    (scheduled-time uint)
    (actual-time (optional uint))
    (notes (string-ascii 200))
)
    (let 
        (
            (record-id (var-get next-record-id))
        )
        ;; Verify patient exists and caller is authorized
        (asserts! (is-some (get-patient patient-id)) ERR_NOT_FOUND)
        (asserts! (is-patient-or-provider patient-id) ERR_UNAUTHORIZED)
        
        ;; Validate scheduled time is not in the future
        (asserts! (<= scheduled-time stacks-block-height) ERR_FUTURE_DATE)
        
        (map-set medication-records record-id
            {
                patient-id: patient-id,
                medication: medication,
                taken: taken,
                scheduled-time: scheduled-time,
                actual-time: actual-time,
                notes: notes
            }
        )
        (var-set next-record-id (+ record-id u1))
        
        ;; Create alert if medication was missed
        (and (not taken)
             (is-ok (create-provider-alert patient-id "missed-medication" 
                     (concat "Patient missed " medication) u2))
        )
        
        (ok record-id)
    )
)

(define-public (record-symptoms 
    (patient-id uint) 
    (symptoms (string-ascii 300)) 
    (severity uint) 
    (additional-notes (string-ascii 200))
)
    (let 
        (
            (record-id (var-get next-record-id))
        )
        ;; Validate inputs
        (asserts! (is-some (get-patient patient-id)) ERR_NOT_FOUND)
        (asserts! (is-patient-or-provider patient-id) ERR_UNAUTHORIZED)
        (asserts! (is-valid-severity severity) ERR_INVALID_SEVERITY)
        
        (map-set symptom-records record-id
            {
                patient-id: patient-id,
                symptoms: symptoms,
                severity: severity,
                recorded-at: stacks-block-height,
                additional-notes: additional-notes
            }
        )
        (var-set next-record-id (+ record-id u1))
        
        ;; Create alert for high severity symptoms
        (and (>= severity u4)
             (is-ok (create-provider-alert patient-id "high-severity-symptoms" 
                     "Patient reported high severity symptoms" severity))
        )
        
        (ok record-id)
    )
)

(define-public (create-provider-alert 
    (patient-id uint) 
    (alert-type (string-ascii 30)) 
    (message (string-ascii 200)) 
    (severity uint)
)
    (let 
        (
            (alert-id (var-get next-alert-id))
        )
        ;; Validate inputs
        (asserts! (is-some (get-patient patient-id)) ERR_NOT_FOUND)
        (asserts! (is-patient-or-provider patient-id) ERR_UNAUTHORIZED)
        (asserts! (is-valid-severity severity) ERR_INVALID_SEVERITY)
        
        (map-set provider-alerts alert-id
            {
                patient-id: patient-id,
                alert-type: alert-type,
                message: message,
                severity: severity,
                status: "open",
                created-at: stacks-block-height,
                resolved-at: none
            }
        )
        (var-set next-alert-id (+ alert-id u1))
        (ok alert-id)
    )
)

(define-public (resolve-alert (alert-id uint))
    (let 
        (
            (alert (unwrap! (get-provider-alert alert-id) ERR_NOT_FOUND))
            (patient (unwrap! (get-patient (get patient-id alert)) ERR_NOT_FOUND))
        )
        ;; Only provider can resolve alerts
        (asserts! (is-eq tx-sender (get provider patient)) ERR_UNAUTHORIZED)
        
        (map-set provider-alerts alert-id
            (merge alert { status: "resolved", resolved-at: (some stacks-block-height) })
        )
        (ok true)
    )
)

(define-public (update-care-plan-metrics 
    (patient-id uint) 
    (new-target-metrics (string-ascii 200))
)
    (let 
        (
            (patient (unwrap! (get-patient patient-id) ERR_NOT_FOUND))
            (current-plan (unwrap! (get-care-plan patient-id) ERR_NOT_FOUND))
        )
        ;; Only provider can update care plans
        (asserts! (is-eq tx-sender (get provider patient)) ERR_UNAUTHORIZED)
        
        (map-set care-plans patient-id
            (merge current-plan 
                { 
                    target-metrics: new-target-metrics,
                    updated-by: tx-sender,
                    updated-at: stacks-block-height
                }
            )
        )
        (ok true)
    )
)

(define-public (authorize-party (patient-id uint) (party principal))
    (let 
        (
            (patient (unwrap! (get-patient patient-id) ERR_NOT_FOUND))
        )
        ;; Only patient can authorize new parties
        (asserts! (is-eq tx-sender (get wallet patient)) ERR_UNAUTHORIZED)
        
        (map-set patient-authorizations { patient-id: patient-id, authorized-party: party } true)
        (ok true)
    )
)

(define-public (revoke-authorization (patient-id uint) (party principal))
    (let 
        (
            (patient (unwrap! (get-patient patient-id) ERR_NOT_FOUND))
        )
        ;; Only patient can revoke authorization
        (asserts! (is-eq tx-sender (get wallet patient)) ERR_UNAUTHORIZED)
        
        (map-delete patient-authorizations { patient-id: patient-id, authorized-party: party })
        (ok true)
    )
)


;; title: patient-monitoring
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

