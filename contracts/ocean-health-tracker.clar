;; title: ocean-health-tracker
;; version: 1.0.0
;; summary: Monitors marine ecosystem health, manages fishing quotas, and coordinates conservation projects
;; description: Ocean conservation platform with IoT integration and community engagement

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-params (err u104))
(define-constant err-quota-exceeded (err u105))

;; Status constants
(define-constant sensor-active u0)
(define-constant sensor-inactive u1)
(define-constant project-active u0)
(define-constant project-completed u1)
(define-constant project-cancelled u2)

;; data vars
(define-data-var sensor-count uint u0)
(define-data-var fisher-count uint u0)
(define-data-var project-count uint u0)
(define-data-var report-count uint u0)
(define-data-var total-funding uint u0)

;; data maps

;; IoT sensor registry
(define-map sensors
  uint
  {
    sensor-id: uint,
    location: (string-ascii 100),
    sensor-type: (string-ascii 50),
    owner: principal,
    status: uint,
    last-reading: uint,
    deployed-at: uint
  }
)

;; Sensor readings
(define-map readings
  { sensor-id: uint, timestamp: uint }
  {
    temperature: uint,
    ph-level: uint,
    oxygen-level: uint,
    pollution-index: uint,
    recorded-by: principal
  }
)

;; Fishing community members
(define-map fishers
  principal
  {
    fisher-id: uint,
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    quota-assigned: uint,
    quota-used: uint,
    compliance-score: uint,
    registered-at: uint
  }
)

;; Fishing catch reports
(define-map catch-reports
  uint
  {
    report-id: uint,
    fisher: principal,
    species: (string-ascii 50),
    quantity: uint,
    location: (string-ascii 100),
    timestamp: uint,
    verified: bool
  }
)

;; Conservation projects
(define-map projects
  uint
  {
    project-id: uint,
    title: (string-ascii 100),
    description: (string-ascii 300),
    coordinator: principal,
    funding-goal: uint,
    funding-received: uint,
    status: uint,
    impact-score: uint,
    started-at: uint,
    completed-at: (optional uint)
  }
)

;; Project contributions
(define-map contributions
  { project-id: uint, contributor: principal }
  {
    amount: uint,
    contributed-at: uint
  }
)

;; Community reports
(define-map community-reports
  uint
  {
    report-id: uint,
    reporter: principal,
    report-type: (string-ascii 50),
    description: (string-ascii 300),
    location: (string-ascii 100),
    severity: uint,
    verified: bool,
    reported-at: uint
  }
)

;; Education resources
(define-map resources
  uint
  {
    resource-id: uint,
    title: (string-ascii 100),
    content-hash: (buff 32),
    category: (string-ascii 50),
    added-by: principal,
    added-at: uint
  }
)

;; public functions

;; Register IoT sensor
(define-public (register-sensor (location (string-ascii 100)) (sensor-type (string-ascii 50)))
  (let
    (
      (sensor-id (+ (var-get sensor-count) u1))
    )
    (asserts! (> (len location) u0) err-invalid-params)
    (map-set sensors
      sensor-id
      {
        sensor-id: sensor-id,
        location: location,
        sensor-type: sensor-type,
        owner: tx-sender,
        status: sensor-active,
        last-reading: u0,
        deployed-at: burn-block-height
      }
    )
    (var-set sensor-count sensor-id)
    (ok sensor-id)
  )
)

;; Record sensor reading
(define-public (record-reading (sensor-id uint) (temperature uint) (ph-level uint) (oxygen-level uint) (pollution-index uint))
  (let
    (
      (sensor-data (unwrap! (map-get? sensors sensor-id) err-not-found))
      (timestamp burn-block-height)
    )
    (asserts! (is-eq tx-sender (get owner sensor-data)) err-unauthorized)
    (map-set readings
      { sensor-id: sensor-id, timestamp: timestamp }
      {
        temperature: temperature,
        ph-level: ph-level,
        oxygen-level: oxygen-level,
        pollution-index: pollution-index,
        recorded-by: tx-sender
      }
    )
    (map-set sensors
      sensor-id
      (merge sensor-data { last-reading: timestamp })
    )
    (ok true)
  )
)

;; Register fisher
(define-public (register-fisher (name (string-ascii 100)) (license-number (string-ascii 50)))
  (let
    (
      (fisher-id (+ (var-get fisher-count) u1))
    )
    (asserts! (is-none (map-get? fishers tx-sender)) err-already-exists)
    (asserts! (> (len name) u0) err-invalid-params)
    (map-set fishers
      tx-sender
      {
        fisher-id: fisher-id,
        name: name,
        license-number: license-number,
        quota-assigned: u0,
        quota-used: u0,
        compliance-score: u100,
        registered-at: burn-block-height
      }
    )
    (var-set fisher-count fisher-id)
    (ok fisher-id)
  )
)

;; Assign fishing quota
(define-public (assign-quota (fisher principal) (quota-amount uint))
  (let
    (
      (fisher-data (unwrap! (map-get? fishers fisher) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set fishers
      fisher
      (merge fisher-data { quota-assigned: quota-amount })
    )
    (ok true)
  )
)

;; Submit catch report
(define-public (submit-catch-report (species (string-ascii 50)) (quantity uint) (location (string-ascii 100)))
  (let
    (
      (report-id (+ (var-get report-count) u1))
      (fisher-data (unwrap! (map-get? fishers tx-sender) err-not-found))
    )
    (asserts! (<= (+ (get quota-used fisher-data) quantity) (get quota-assigned fisher-data)) err-quota-exceeded)
    (map-set catch-reports
      report-id
      {
        report-id: report-id,
        fisher: tx-sender,
        species: species,
        quantity: quantity,
        location: location,
        timestamp: burn-block-height,
        verified: false
      }
    )
    (map-set fishers
      tx-sender
      (merge fisher-data { quota-used: (+ (get quota-used fisher-data) quantity) })
    )
    (var-set report-count report-id)
    (ok report-id)
  )
)

;; Create conservation project
(define-public (create-project (title (string-ascii 100)) (description (string-ascii 300)) (funding-goal uint))
  (let
    (
      (project-id (+ (var-get project-count) u1))
    )
    (asserts! (> funding-goal u0) err-invalid-params)
    (map-set projects
      project-id
      {
        project-id: project-id,
        title: title,
        description: description,
        coordinator: tx-sender,
        funding-goal: funding-goal,
        funding-received: u0,
        status: project-active,
        impact-score: u0,
        started-at: burn-block-height,
        completed-at: none
      }
    )
    (var-set project-count project-id)
    (ok project-id)
  )
)

;; Contribute to project
(define-public (contribute-to-project (project-id uint) (amount uint))
  (let
    (
      (project-data (unwrap! (map-get? projects project-id) err-not-found))
    )
    (asserts! (> amount u0) err-invalid-params)
    (map-set contributions
      { project-id: project-id, contributor: tx-sender }
      {
        amount: amount,
        contributed-at: burn-block-height
      }
    )
    (map-set projects
      project-id
      (merge project-data { funding-received: (+ (get funding-received project-data) amount) })
    )
    (var-set total-funding (+ (var-get total-funding) amount))
    (ok true)
  )
)

;; Complete project
(define-public (complete-project (project-id uint) (impact-score uint))
  (let
    (
      (project-data (unwrap! (map-get? projects project-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get coordinator project-data)) err-unauthorized)
    (map-set projects
      project-id
      (merge project-data {
        status: project-completed,
        impact-score: impact-score,
        completed-at: (some burn-block-height)
      })
    )
    (ok true)
  )
)

;; Submit community report
(define-public (submit-community-report (report-type (string-ascii 50)) (description (string-ascii 300)) (location (string-ascii 100)) (severity uint))
  (let
    (
      (report-id (+ (var-get report-count) u1))
    )
    (map-set community-reports
      report-id
      {
        report-id: report-id,
        reporter: tx-sender,
        report-type: report-type,
        description: description,
        location: location,
        severity: severity,
        verified: false,
        reported-at: burn-block-height
      }
    )
    (var-set report-count report-id)
    (ok report-id)
  )
)

;; Verify report (owner only)
(define-public (verify-report (report-id uint))
  (let
    (
      (report-data (unwrap! (map-get? community-reports report-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set community-reports
      report-id
      (merge report-data { verified: true })
    )
    (ok true)
  )
)

;; Add education resource
(define-public (add-resource (title (string-ascii 100)) (content-hash (buff 32)) (category (string-ascii 50)))
  (let
    (
      (resource-id (+ (var-get sensor-count) u1))
    )
    (map-set resources
      resource-id
      {
        resource-id: resource-id,
        title: title,
        content-hash: content-hash,
        category: category,
        added-by: tx-sender,
        added-at: burn-block-height
      }
    )
    (ok resource-id)
  )
)

;; read only functions

(define-read-only (get-sensor (sensor-id uint))
  (ok (map-get? sensors sensor-id))
)

(define-read-only (get-reading (sensor-id uint) (timestamp uint))
  (ok (map-get? readings { sensor-id: sensor-id, timestamp: timestamp }))
)

(define-read-only (get-fisher (fisher principal))
  (ok (map-get? fishers fisher))
)

(define-read-only (get-catch-report (report-id uint))
  (ok (map-get? catch-reports report-id))
)

(define-read-only (get-project (project-id uint))
  (ok (map-get? projects project-id))
)

(define-read-only (get-contribution (project-id uint) (contributor principal))
  (ok (map-get? contributions { project-id: project-id, contributor: contributor }))
)

(define-read-only (get-community-report (report-id uint))
  (ok (map-get? community-reports report-id))
)

(define-read-only (get-resource (resource-id uint))
  (ok (map-get? resources resource-id))
)

(define-read-only (get-platform-stats)
  (ok {
    total-sensors: (var-get sensor-count),
    total-fishers: (var-get fisher-count),
    total-projects: (var-get project-count),
    total-reports: (var-get report-count),
    total-funding: (var-get total-funding)
  })
)
