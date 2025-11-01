;; Trial Participant Matcher Smart Contract
;; Matches patients with clinical trials while protecting privacy and managing consent

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-not-eligible (err u103))
(define-constant err-trial-full (err u104))
(define-constant err-no-consent (err u105))
(define-constant err-invalid-params (err u106))

;; Data Variables
(define-data-var total-patients uint u0)
(define-data-var total-trials uint u0)
(define-data-var total-enrollments uint u0)

;; Data Maps

;; Patient Records (privacy-protected)
(define-map patients
  principal
  {
    patient-id: uint,
    age: uint,
    registration-date: uint,
    health-score: uint,
    is-eligible: bool,
    consent-given: bool,
    consent-date: uint,
    privacy-level: uint
  }
)

;; Health Conditions (simplified for privacy)
(define-map patient-conditions
  { patient: principal, condition-id: uint }
  {
    condition-type: (string-ascii 50),
    severity: uint,
    diagnosis-date: uint,
    status: (string-ascii 20)
  }
)

(define-map patient-condition-count principal uint)

;; Clinical Trials
(define-map clinical-trials
  uint
  {
    trial-name: (string-ascii 100),
    start-date: uint,
    end-date: uint,
    max-participants: uint,
    enrolled-count: uint,
    min-age: uint,
    max-age: uint,
    required-condition: (string-ascii 50),
    status: (string-ascii 20),
    researcher: principal
  }
)

;; Trial Enrollment
(define-map enrollments
  { trial-id: uint, patient: principal }
  {
    enrollment-date: uint,
    eligibility-score: uint,
    consent-version: uint,
    status: (string-ascii 20),
    notes: (string-ascii 100)
  }
)

;; Eligibility Criteria
(define-map trial-criteria
  uint
  {
    min-health-score: uint,
    max-health-score: uint,
    required-conditions: (list 5 (string-ascii 50)),
    exclusion-conditions: (list 5 (string-ascii 50)),
    other-requirements: (string-ascii 100)
  }
)

;; Consent Records
(define-map consent-records
  { patient: principal, trial-id: uint }
  {
    consent-date: uint,
    consent-version: uint,
    expiry-date: uint,
    is-active: bool,
    withdrawal-date: uint
  }
)

;; Waitlist
(define-map trial-waitlist
  { trial-id: uint, patient: principal }
  {
    added-date: uint,
    priority-score: uint,
    position: uint,
    status: (string-ascii 20)
  }
)

;; Read-Only Functions

(define-read-only (get-patient-info (patient principal))
  (ok (map-get? patients patient))
)

(define-read-only (get-trial-info (trial-id uint))
  (ok (map-get? clinical-trials trial-id))
)

(define-read-only (get-enrollment (trial-id uint) (patient principal))
  (ok (map-get? enrollments { trial-id: trial-id, patient: patient }))
)

(define-read-only (get-consent-record (patient principal) (trial-id uint))
  (ok (map-get? consent-records { patient: patient, trial-id: trial-id }))
)

(define-read-only (get-waitlist-status (trial-id uint) (patient principal))
  (ok (map-get? trial-waitlist { trial-id: trial-id, patient: patient }))
)

(define-read-only (get-total-patients)
  (ok (var-get total-patients))
)

(define-read-only (get-total-trials)
  (ok (var-get total-trials))
)

(define-read-only (get-total-enrollments)
  (ok (var-get total-enrollments))
)

;; Public Functions

;; Register Patient
(define-public (register-patient (age uint) (health-score uint))
  (let
    (
      (patient-id (+ (var-get total-patients) u1))
    )
    (asserts! (is-none (map-get? patients tx-sender)) err-already-exists)
    (asserts! (> age u17) err-invalid-params)
    
    (map-set patients tx-sender {
      patient-id: patient-id,
      age: age,
      registration-date: block-height,
      health-score: health-score,
      is-eligible: true,
      consent-given: false,
      consent-date: u0,
      privacy-level: u3
    })
    
    (var-set total-patients patient-id)
    (ok patient-id)
  )
)

;; Add Health Condition
(define-public (add-health-condition 
    (condition-type (string-ascii 50))
    (severity uint)
  )
  (let
    (
      (condition-count (default-to u0 (map-get? patient-condition-count tx-sender)))
      (new-condition-id (+ condition-count u1))
    )
    (asserts! (is-some (map-get? patients tx-sender)) err-not-found)
    
    (map-set patient-conditions
      { patient: tx-sender, condition-id: new-condition-id }
      {
        condition-type: condition-type,
        severity: severity,
        diagnosis-date: block-height,
        status: "active"
      }
    )
    
    (map-set patient-condition-count tx-sender new-condition-id)
    (ok new-condition-id)
  )
)

;; Create Clinical Trial
(define-public (create-trial
    (trial-name (string-ascii 100))
    (max-participants uint)
    (min-age uint)
    (max-age uint)
    (required-condition (string-ascii 50))
    (duration uint)
  )
  (let
    (
      (trial-id (+ (var-get total-trials) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set clinical-trials trial-id {
      trial-name: trial-name,
      start-date: block-height,
      end-date: (+ block-height duration),
      max-participants: max-participants,
      enrolled-count: u0,
      min-age: min-age,
      max-age: max-age,
      required-condition: required-condition,
      status: "recruiting",
      researcher: tx-sender
    })
    
    (var-set total-trials trial-id)
    (ok trial-id)
  )
)

;; Give Consent
(define-public (give-consent (trial-id uint))
  (let
    (
      (patient-data (unwrap! (map-get? patients tx-sender) err-not-found))
      (trial-data (unwrap! (map-get? clinical-trials trial-id) err-not-found))
    )
    (map-set consent-records
      { patient: tx-sender, trial-id: trial-id }
      {
        consent-date: block-height,
        consent-version: u1,
        expiry-date: (+ block-height u52560),
        is-active: true,
        withdrawal-date: u0
      }
    )
    
    (map-set patients tx-sender
      (merge patient-data {
        consent-given: true,
        consent-date: block-height
      })
    )
    
    (ok true)
  )
)

;; Check Eligibility
(define-private (check-eligibility (patient principal) (trial-id uint))
  (match (map-get? patients patient)
    patient-data
      (match (map-get? clinical-trials trial-id)
        trial-data
          (and
            (get consent-given patient-data)
            (>= (get age patient-data) (get min-age trial-data))
            (<= (get age patient-data) (get max-age trial-data))
            (< (get enrolled-count trial-data) (get max-participants trial-data))
          )
        false
      )
    false
  )
)

;; Enroll in Trial
(define-public (enroll-in-trial (trial-id uint))
  (let
    (
      (patient-data (unwrap! (map-get? patients tx-sender) err-not-found))
      (trial-data (unwrap! (map-get? clinical-trials trial-id) err-not-found))
      (consent-data (unwrap! (map-get? consent-records { patient: tx-sender, trial-id: trial-id }) err-no-consent))
    )
    (asserts! (get is-active consent-data) err-no-consent)
    (asserts! (check-eligibility tx-sender trial-id) err-not-eligible)
    (asserts! (< (get enrolled-count trial-data) (get max-participants trial-data)) err-trial-full)
    
    (map-set enrollments
      { trial-id: trial-id, patient: tx-sender }
      {
        enrollment-date: block-height,
        eligibility-score: (get health-score patient-data),
        consent-version: u1,
        status: "enrolled",
        notes: "Successfully enrolled"
      }
    )
    
    (map-set clinical-trials trial-id
      (merge trial-data {
        enrolled-count: (+ (get enrolled-count trial-data) u1)
      })
    )
    
    (var-set total-enrollments (+ (var-get total-enrollments) u1))
    (ok true)
  )
)

;; Withdraw from Trial
(define-public (withdraw-from-trial (trial-id uint))
  (let
    (
      (enrollment-data (unwrap! (map-get? enrollments { trial-id: trial-id, patient: tx-sender }) err-not-found))
      (trial-data (unwrap! (map-get? clinical-trials trial-id) err-not-found))
      (consent-data (unwrap! (map-get? consent-records { patient: tx-sender, trial-id: trial-id }) err-not-found))
    )
    (map-set enrollments
      { trial-id: trial-id, patient: tx-sender }
      (merge enrollment-data {
        status: "withdrawn"
      })
    )
    
    (map-set consent-records
      { patient: tx-sender, trial-id: trial-id }
      (merge consent-data {
        is-active: false,
        withdrawal-date: block-height
      })
    )
    
    (map-set clinical-trials trial-id
      (merge trial-data {
        enrolled-count: (- (get enrolled-count trial-data) u1)
      })
    )
    
    (ok true)
  )
)

;; Add to Waitlist
(define-public (add-to-waitlist (trial-id uint))
  (let
    (
      (patient-data (unwrap! (map-get? patients tx-sender) err-not-found))
      (trial-data (unwrap! (map-get? clinical-trials trial-id) err-not-found))
    )
    (asserts! (get consent-given patient-data) err-no-consent)
    
    (map-set trial-waitlist
      { trial-id: trial-id, patient: tx-sender }
      {
        added-date: block-height,
        priority-score: (get health-score patient-data),
        position: (+ (get enrolled-count trial-data) u1),
        status: "waiting"
      }
    )
    
    (ok true)
  )
)

;; Update Trial Status
(define-public (update-trial-status (trial-id uint) (new-status (string-ascii 20)))
  (let
    (
      (trial-data (unwrap! (map-get? clinical-trials trial-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set clinical-trials trial-id
      (merge trial-data {
        status: new-status
      })
    )
    
    (ok true)
  )
)

;; Update Patient Eligibility
(define-public (update-eligibility (patient principal) (is-eligible bool))
  (let
    (
      (patient-data (unwrap! (map-get? patients patient) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set patients patient
      (merge patient-data {
        is-eligible: is-eligible
      })
    )
    
    (ok true)
  )
)

;; Revoke Consent
(define-public (revoke-consent (trial-id uint))
  (let
    (
      (consent-data (unwrap! (map-get? consent-records { patient: tx-sender, trial-id: trial-id }) err-not-found))
    )
    (map-set consent-records
      { patient: tx-sender, trial-id: trial-id }
      (merge consent-data {
        is-active: false,
        withdrawal-date: block-height
      })
    )
    
    (ok true)
  )
)


;; title: trial-participant-matcher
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

