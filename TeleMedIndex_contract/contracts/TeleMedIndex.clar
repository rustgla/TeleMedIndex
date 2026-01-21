;; title: TeleMedIndex
;; version: 1.0.0
;; summary: Virtual care delivery protocol for telemedicine adoption metrics
;; description: Tokenizes distance medicine adoption, digital consultation infrastructure,
;;              and remote patient monitoring system deployment rates

;; traits
;;

;; token definitions
(define-fungible-token tmed-token)

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-AMOUNT (err u101))
(define-constant ERR-PROVIDER-EXISTS (err u102))
(define-constant ERR-PROVIDER-NOT-FOUND (err u103))
(define-constant ERR-PATIENT-EXISTS (err u104))
(define-constant ERR-PATIENT-NOT-FOUND (err u105))
(define-constant ERR-CONSULTATION-NOT-FOUND (err u106))
(define-constant ERR-MONITORING-SESSION-EXISTS (err u107))
(define-constant ERR-MONITORING-SESSION-NOT-FOUND (err u108))
(define-constant ERR-INSUFFICIENT-BALANCE (err u109))
(define-constant ERR-INVALID-STATUS (err u110))

;; Consultation status constants
(define-constant STATUS-SCHEDULED u1)
(define-constant STATUS-IN-PROGRESS u2)
(define-constant STATUS-COMPLETED u3)
(define-constant STATUS-CANCELLED u4)

;; Token rewards
(define-constant PROVIDER-REGISTRATION-REWARD u1000)
(define-constant CONSULTATION-COMPLETION-REWARD u50)
(define-constant MONITORING-SESSION-REWARD u25)

;; data vars
(define-data-var total-providers uint u0)
(define-data-var total-patients uint u0)
(define-data-var total-consultations uint u0)
(define-data-var total-monitoring-sessions uint u0)
(define-data-var consultation-counter uint u0)
(define-data-var monitoring-counter uint u0)
(define-data-var adoption-index uint u0)
(define-data-var infrastructure-score uint u0)

;; data maps

;; Healthcare provider registry
(define-map providers
    principal
    {
        provider-id: uint,
        specialty: (string-ascii 64),
        license-number: (string-ascii 32),
        consultations-completed: uint,
        rating-sum: uint,
        rating-count: uint,
        is-active: bool,
        registered-at: uint
    }
)

;; Patient registry
(define-map patients
    principal
    {
        patient-id: uint,
        enrolled-at: uint,
        consultations-count: uint,
        monitoring-sessions: uint,
        is-active: bool
    }
)

;; Digital consultation records
(define-map consultations
    uint
    {
        consultation-id: uint,
        provider: principal,
        patient: principal,
        scheduled-at: uint,
        started-at: uint,
        completed-at: uint,
        status: uint,
        consultation-type: (string-ascii 32),
        notes-hash: (buff 32),
        rating: uint
    }
)

;; Remote patient monitoring sessions
(define-map monitoring-sessions
    uint
    {
        session-id: uint,
        patient: principal,
        provider: principal,
        device-type: (string-ascii 32),
        started-at: uint,
        last-reading-at: uint,
        readings-count: uint,
        is-active: bool
    }
)

;; Provider consultation history
(define-map provider-consultations
    { provider: principal, index: uint }
    uint
)

;; Patient consultation history
(define-map patient-consultations
    { patient: principal, index: uint }
    uint
)

;; Adoption metrics by region (using uint as region identifier)
(define-map regional-adoption
    uint
    {
        providers-count: uint,
        patients-count: uint,
        consultations-count: uint,
        adoption-rate: uint
    }
)

;; public functions

;; Register a new healthcare provider
(define-public (register-provider (specialty (string-ascii 64)) (license-number (string-ascii 32)))
    (let
        (
            (provider-count (var-get total-providers))
            (new-provider-id (+ provider-count u1))
        )
        (asserts! (is-none (map-get? providers tx-sender)) ERR-PROVIDER-EXISTS)
        (map-set providers tx-sender {
            provider-id: new-provider-id,
            specialty: specialty,
            license-number: license-number,
            consultations-completed: u0,
            rating-sum: u0,
            rating-count: u0,
            is-active: true,
            registered-at: stacks-block-height
        })
        (var-set total-providers new-provider-id)
        (try! (ft-mint? tmed-token PROVIDER-REGISTRATION-REWARD tx-sender))
        (update-adoption-index)
        (ok new-provider-id)
    )
)

;; Register a new patient
(define-public (register-patient)
    (let
        (
            (patient-count (var-get total-patients))
            (new-patient-id (+ patient-count u1))
        )
        (asserts! (is-none (map-get? patients tx-sender)) ERR-PATIENT-EXISTS)
        (map-set patients tx-sender {
            patient-id: new-patient-id,
            enrolled-at: stacks-block-height,
            consultations-count: u0,
            monitoring-sessions: u0,
            is-active: true
        })
        (var-set total-patients new-patient-id)
        (update-adoption-index)
        (ok new-patient-id)
    )
)

;; Schedule a digital consultation
(define-public (schedule-consultation
    (provider principal)
    (consultation-type (string-ascii 32))
    (scheduled-block uint))
    (let
        (
            (consultation-id (+ (var-get consultation-counter) u1))
            (provider-data (unwrap! (map-get? providers provider) ERR-PROVIDER-NOT-FOUND))
            (patient-data (unwrap! (map-get? patients tx-sender) ERR-PATIENT-NOT-FOUND))
        )
        (asserts! (get is-active provider-data) ERR-PROVIDER-NOT-FOUND)
        (asserts! (get is-active patient-data) ERR-PATIENT-NOT-FOUND)
        (map-set consultations consultation-id {
            consultation-id: consultation-id,
            provider: provider,
            patient: tx-sender,
            scheduled-at: scheduled-block,
            started-at: u0,
            completed-at: u0,
            status: STATUS-SCHEDULED,
            consultation-type: consultation-type,
            notes-hash: 0x0000000000000000000000000000000000000000000000000000000000000000,
            rating: u0
        })
        (map-set patient-consultations
            { patient: tx-sender, index: (get consultations-count patient-data) }
            consultation-id)
        (var-set consultation-counter consultation-id)
        (var-set total-consultations (+ (var-get total-consultations) u1))
        (ok consultation-id)
    )
)

;; Start a consultation (provider only)
(define-public (start-consultation (consultation-id uint))
    (let
        (
            (consultation (unwrap! (map-get? consultations consultation-id) ERR-CONSULTATION-NOT-FOUND))
        )
        (asserts! (is-eq (get provider consultation) tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status consultation) STATUS-SCHEDULED) ERR-INVALID-STATUS)
        (map-set consultations consultation-id
            (merge consultation {
                started-at: stacks-block-height,
                status: STATUS-IN-PROGRESS
            })
        )
        (ok true)
    )
)

;; Complete a consultation and record notes (provider only)
(define-public (complete-consultation (consultation-id uint) (notes-hash (buff 32)))
    (let
        (
            (consultation (unwrap! (map-get? consultations consultation-id) ERR-CONSULTATION-NOT-FOUND))
            (provider-data (unwrap! (map-get? providers tx-sender) ERR-PROVIDER-NOT-FOUND))
            (patient-data (unwrap! (map-get? patients (get patient consultation)) ERR-PATIENT-NOT-FOUND))
        )
        (asserts! (is-eq (get provider consultation) tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status consultation) STATUS-IN-PROGRESS) ERR-INVALID-STATUS)
        (map-set consultations consultation-id
            (merge consultation {
                completed-at: stacks-block-height,
                status: STATUS-COMPLETED,
                notes-hash: notes-hash
            })
        )
        ;; Update provider stats
        (map-set providers tx-sender
            (merge provider-data {
                consultations-completed: (+ (get consultations-completed provider-data) u1)
            })
        )
        ;; Update patient stats
        (map-set patients (get patient consultation)
            (merge patient-data {
                consultations-count: (+ (get consultations-count patient-data) u1)
            })
        )
        ;; Reward provider
        (try! (ft-mint? tmed-token CONSULTATION-COMPLETION-REWARD tx-sender))
        (update-infrastructure-score)
        (ok true)
    )
)

;; Rate a completed consultation (patient only)
(define-public (rate-consultation (consultation-id uint) (rating uint))
    (let
        (
            (consultation (unwrap! (map-get? consultations consultation-id) ERR-CONSULTATION-NOT-FOUND))
            (provider-data (unwrap! (map-get? providers (get provider consultation)) ERR-PROVIDER-NOT-FOUND))
        )
        (asserts! (is-eq (get patient consultation) tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status consultation) STATUS-COMPLETED) ERR-INVALID-STATUS)
        (asserts! (and (>= rating u1) (<= rating u5)) ERR-INVALID-AMOUNT)
        (map-set consultations consultation-id
            (merge consultation { rating: rating })
        )
        (map-set providers (get provider consultation)
            (merge provider-data {
                rating-sum: (+ (get rating-sum provider-data) rating),
                rating-count: (+ (get rating-count provider-data) u1)
            })
        )
        (ok true)
    )
)

;; Start a remote patient monitoring session
(define-public (start-monitoring-session (provider principal) (device-type (string-ascii 32)))
    (let
        (
            (session-id (+ (var-get monitoring-counter) u1))
            (provider-data (unwrap! (map-get? providers provider) ERR-PROVIDER-NOT-FOUND))
            (patient-data (unwrap! (map-get? patients tx-sender) ERR-PATIENT-NOT-FOUND))
        )
        (asserts! (get is-active provider-data) ERR-PROVIDER-NOT-FOUND)
        (asserts! (get is-active patient-data) ERR-PATIENT-NOT-FOUND)
        (map-set monitoring-sessions session-id {
            session-id: session-id,
            patient: tx-sender,
            provider: provider,
            device-type: device-type,
            started-at: stacks-block-height,
            last-reading-at: stacks-block-height,
            readings-count: u0,
            is-active: true
        })
        (map-set patients tx-sender
            (merge patient-data {
                monitoring-sessions: (+ (get monitoring-sessions patient-data) u1)
            })
        )
        (var-set monitoring-counter session-id)
        (var-set total-monitoring-sessions (+ (var-get total-monitoring-sessions) u1))
        (update-infrastructure-score)
        (ok session-id)
    )
)

;; Record a monitoring reading (provider only)
(define-public (record-monitoring-reading (session-id uint))
    (let
        (
            (session (unwrap! (map-get? monitoring-sessions session-id) ERR-MONITORING-SESSION-NOT-FOUND))
        )
        (asserts! (is-eq (get provider session) tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (get is-active session) ERR-INVALID-STATUS)
        (map-set monitoring-sessions session-id
            (merge session {
                last-reading-at: stacks-block-height,
                readings-count: (+ (get readings-count session) u1)
            })
        )
        ;; Reward for monitoring activity
        (try! (ft-mint? tmed-token MONITORING-SESSION-REWARD tx-sender))
        (ok true)
    )
)

;; End a monitoring session
(define-public (end-monitoring-session (session-id uint))
    (let
        (
            (session (unwrap! (map-get? monitoring-sessions session-id) ERR-MONITORING-SESSION-NOT-FOUND))
        )
        (asserts! (or
            (is-eq (get provider session) tx-sender)
            (is-eq (get patient session) tx-sender)
        ) ERR-NOT-AUTHORIZED)
        (asserts! (get is-active session) ERR-INVALID-STATUS)
        (map-set monitoring-sessions session-id
            (merge session { is-active: false })
        )
        (ok true)
    )
)

;; Transfer TMED tokens
(define-public (transfer (amount uint) (recipient principal))
    (begin
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        (try! (ft-transfer? tmed-token amount tx-sender recipient))
        (ok true)
    )
)

;; Deactivate provider (self or contract owner)
(define-public (deactivate-provider (provider principal))
    (let
        (
            (provider-data (unwrap! (map-get? providers provider) ERR-PROVIDER-NOT-FOUND))
        )
        (asserts! (or (is-eq tx-sender provider) (is-eq tx-sender CONTRACT-OWNER)) ERR-NOT-AUTHORIZED)
        (map-set providers provider
            (merge provider-data { is-active: false })
        )
        (ok true)
    )
)

;; Deactivate patient (self or contract owner)
(define-public (deactivate-patient (patient principal))
    (let
        (
            (patient-data (unwrap! (map-get? patients patient) ERR-PATIENT-NOT-FOUND))
        )
        (asserts! (or (is-eq tx-sender patient) (is-eq tx-sender CONTRACT-OWNER)) ERR-NOT-AUTHORIZED)
        (map-set patients patient
            (merge patient-data { is-active: false })
        )
        (ok true)
    )
)

;; Update regional adoption metrics (contract owner only)
(define-public (update-regional-metrics
    (region-id uint)
    (providers-count uint)
    (patients-count uint)
    (consultations-count uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (let
            (
                (adoption-rate (if (> providers-count u0)
                    (/ (* patients-count u100) providers-count)
                    u0))
            )
            (map-set regional-adoption region-id {
                providers-count: providers-count,
                patients-count: patients-count,
                consultations-count: consultations-count,
                adoption-rate: adoption-rate
            })
            (ok true)
        )
    )
)

;; read only functions

;; Get provider information
(define-read-only (get-provider (provider principal))
    (map-get? providers provider)
)

;; Get patient information
(define-read-only (get-patient (patient principal))
    (map-get? patients patient)
)

;; Get consultation details
(define-read-only (get-consultation (consultation-id uint))
    (map-get? consultations consultation-id)
)

;; Get monitoring session details
(define-read-only (get-monitoring-session (session-id uint))
    (map-get? monitoring-sessions session-id)
)

;; Get provider rating
(define-read-only (get-provider-rating (provider principal))
    (match (map-get? providers provider)
        provider-data
            (if (> (get rating-count provider-data) u0)
                (some (/ (get rating-sum provider-data) (get rating-count provider-data)))
                none)
        none
    )
)

;; Get total platform statistics
(define-read-only (get-platform-stats)
    {
        total-providers: (var-get total-providers),
        total-patients: (var-get total-patients),
        total-consultations: (var-get total-consultations),
        total-monitoring-sessions: (var-get total-monitoring-sessions),
        adoption-index: (var-get adoption-index),
        infrastructure-score: (var-get infrastructure-score)
    }
)

;; Get TMED token balance
(define-read-only (get-balance (account principal))
    (ok (ft-get-balance tmed-token account))
)

;; Get total TMED supply
(define-read-only (get-total-supply)
    (ok (ft-get-supply tmed-token))
)

;; Get regional adoption metrics
(define-read-only (get-regional-adoption (region-id uint))
    (map-get? regional-adoption region-id)
)

;; Calculate telemedicine adoption index
(define-read-only (calculate-adoption-index)
    (let
        (
            (provider-count (var-get total-providers))
            (patient-count (var-get total-patients))
            (consultation-count (var-get total-consultations))
        )
        (if (and (> provider-count u0) (> patient-count u0))
            (+
                (* provider-count u10)
                (* patient-count u5)
                (* consultation-count u2)
            )
            u0
        )
    )
)

;; Get consultation status as text
(define-read-only (get-consultation-status-text (status uint))
    (if (is-eq status STATUS-SCHEDULED)
        "scheduled"
        (if (is-eq status STATUS-IN-PROGRESS)
            "in-progress"
            (if (is-eq status STATUS-COMPLETED)
                "completed"
                (if (is-eq status STATUS-CANCELLED)
                    "cancelled"
                    "unknown"
                )
            )
        )
    )
)

;; private functions

;; Update the adoption index based on current metrics
(define-private (update-adoption-index)
    (let
        (
            (new-index (calculate-adoption-index))
        )
        (var-set adoption-index new-index)
        new-index
    )
)

;; Update infrastructure score based on consultations and monitoring
(define-private (update-infrastructure-score)
    (let
        (
            (consultation-count (var-get total-consultations))
            (monitoring-count (var-get total-monitoring-sessions))
            (new-score (+ (* consultation-count u3) (* monitoring-count u5)))
        )
        (var-set infrastructure-score new-score)
        new-score
    )
)
