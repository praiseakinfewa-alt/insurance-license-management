(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-expired (err u104))

(define-data-var application-nonce uint u0)
(define-data-var appointment-nonce uint u0)

(define-map license-applications
  { application-id: uint }
  {
    applicant: principal,
    license-type: (string-ascii 50),
    state: (string-ascii 20),
    submission-date: uint,
    status: (string-ascii 20),
    application-hash: (string-ascii 64)
  }
)

(define-map licenses
  { license-number: (string-ascii 50) }
  {
    holder: principal,
    license-type: (string-ascii 50),
    state: (string-ascii 20),
    issue-date: uint,
    expiry-date: uint,
    status: (string-ascii 20),
    application-id: uint
  }
)

(define-map appointments
  { appointment-id: uint }
  {
    license-number: (string-ascii 50),
    carrier: principal,
    appointment-date: uint,
    status: (string-ascii 20),
    termination-date: (optional uint)
  }
)

(define-map renewals
  { license-number: (string-ascii 50), renewal-period: uint }
  {
    renewal-date: uint,
    new-expiry-date: uint,
    fee-paid: uint,
    processed-by: principal
  }
)

(define-map compliance-reports
  { license-number: (string-ascii 50), report-id: uint }
  {
    report-type: (string-ascii 50),
    filing-date: uint,
    status: (string-ascii 20),
    report-hash: (string-ascii 64)
  }
)

(define-public (submit-application (license-type (string-ascii 50)) (state (string-ascii 20)) (application-hash (string-ascii 64)))
  (let
    (
      (application-id (+ (var-get application-nonce) u1))
    )
    (map-set license-applications
      { application-id: application-id }
      {
        applicant: tx-sender,
        license-type: license-type,
        state: state,
        submission-date: stacks-block-height,
        status: "pending",
        application-hash: application-hash
      }
    )
    (var-set application-nonce application-id)
    (ok application-id)
  )
)

(define-public (approve-application (application-id uint) (license-number (string-ascii 50)) (expiry-date uint))
  (let
    (
      (application (unwrap! (map-get? license-applications { application-id: application-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status application) "pending") err-invalid-status)
    (map-set license-applications
      { application-id: application-id }
      (merge application { status: "approved" })
    )
    (map-set licenses
      { license-number: license-number }
      {
        holder: (get applicant application),
        license-type: (get license-type application),
        state: (get state application),
        issue-date: stacks-block-height,
        expiry-date: expiry-date,
        status: "active",
        application-id: application-id
      }
    )
    (ok true)
  )
)

(define-public (process-appointment (license-number (string-ascii 50)) (carrier principal))
  (let
    (
      (license (unwrap! (map-get? licenses { license-number: license-number }) err-not-found))
      (appointment-id (+ (var-get appointment-nonce) u1))
    )
    (asserts! (is-eq (get status license) "active") err-invalid-status)
    (asserts! (> (get expiry-date license) stacks-block-height) err-expired)
    (map-set appointments
      { appointment-id: appointment-id }
      {
        license-number: license-number,
        carrier: carrier,
        appointment-date: stacks-block-height,
        status: "active",
        termination-date: none
      }
    )
    (var-set appointment-nonce appointment-id)
    (ok appointment-id)
  )
)

(define-public (terminate-appointment (appointment-id uint))
  (let
    (
      (appointment (unwrap! (map-get? appointments { appointment-id: appointment-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set appointments
      { appointment-id: appointment-id }
      (merge appointment { status: "terminated", termination-date: (some stacks-block-height) })
    )
    (ok true)
  )
)

(define-public (renew-license (license-number (string-ascii 50)) (renewal-period uint) (new-expiry-date uint) (fee uint))
  (let
    (
      (license (unwrap! (map-get? licenses { license-number: license-number }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get holder license)) err-unauthorized)
    (map-set renewals
      { license-number: license-number, renewal-period: renewal-period }
      {
        renewal-date: stacks-block-height,
        new-expiry-date: new-expiry-date,
        fee-paid: fee,
        processed-by: tx-sender
      }
    )
    (map-set licenses
      { license-number: license-number }
      (merge license { expiry-date: new-expiry-date })
    )
    (ok true)
  )
)

(define-public (submit-compliance-report (license-number (string-ascii 50)) (report-id uint) (report-type (string-ascii 50)) (report-hash (string-ascii 64)))
  (let
    (
      (license (unwrap! (map-get? licenses { license-number: license-number }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get holder license)) err-unauthorized)
    (map-set compliance-reports
      { license-number: license-number, report-id: report-id }
      {
        report-type: report-type,
        filing-date: stacks-block-height,
        status: "submitted",
        report-hash: report-hash
      }
    )
    (ok true)
  )
)

(define-public (update-license-status (license-number (string-ascii 50)) (new-status (string-ascii 20)))
  (let
    (
      (license (unwrap! (map-get? licenses { license-number: license-number }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set licenses
      { license-number: license-number }
      (merge license { status: new-status })
    )
    (ok true)
  )
)

(define-read-only (get-application (application-id uint))
  (ok (map-get? license-applications { application-id: application-id }))
)

(define-read-only (get-license (license-number (string-ascii 50)))
  (ok (map-get? licenses { license-number: license-number }))
)

(define-read-only (get-appointment (appointment-id uint))
  (ok (map-get? appointments { appointment-id: appointment-id }))
)

(define-read-only (get-renewal (license-number (string-ascii 50)) (renewal-period uint))
  (ok (map-get? renewals { license-number: license-number, renewal-period: renewal-period }))
)

(define-read-only (get-compliance-report (license-number (string-ascii 50)) (report-id uint))
  (ok (map-get? compliance-reports { license-number: license-number, report-id: report-id }))
)

(define-read-only (get-application-count)
  (ok (var-get application-nonce))
)
