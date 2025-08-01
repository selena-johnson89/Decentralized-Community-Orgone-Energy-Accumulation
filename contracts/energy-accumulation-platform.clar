;; ===========================================
;; COMMUNITY ENERGY COORDINATION PLATFORM
;; ===========================================
;; A decentralized platform for coordinating community energy projects,
;; environmental monitoring, and collaborative research initiatives.

;; ===============================
;; CONTRACT 1: ENERGY DEVICE REGISTRY
;; ===============================

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_DEVICE_NOT_FOUND (err u101))
(define-constant ERR_INVALID_PARAMS (err u102))
(define-constant ERR_ALREADY_EXISTS (err u103))

;; Data Variables
(define-data-var total-devices uint u0)
(define-data-var platform-active bool true)

;; Data Maps
(define-map device-registry
  { device-id: uint }
  {
    owner: principal,
    location-hash: (buff 32),
    device-type: (string-ascii 50),
    construction-date: uint,
    last-maintenance: uint,
    energy-output: uint,
    atmospheric-readings: uint,
    community-votes: uint,
    active: bool
  }
)

(define-map device-ownership
  { owner: principal, device-id: uint }
  { registered-at: uint, maintenance-count: uint }
)

(define-map community-coordinators
  { coordinator: principal }
  { authorized: bool, devices-managed: uint, reputation: uint }
)

(define-map atmospheric-data
  { device-id: uint, timestamp: uint }
  {
    temperature: int,
    humidity: uint,
    pressure: uint,
    energy-level: uint,
    environmental-score: uint
  }
)

;; Authorization Functions
(define-private (is-authorized (user principal))
  (or
    (is-eq user CONTRACT_OWNER)
    (default-to false (get authorized (map-get? community-coordinators { coordinator: user })))
  )
)

;; Device Registration Functions
(define-public (register-energy-device
  (location-hash (buff 32))
  (device-type (string-ascii 50))
  (initial-energy-output uint))
  (let
    ((device-id (+ (var-get total-devices) u1))
     (current-block burn-block-height))
    (asserts! (var-get platform-active) ERR_NOT_AUTHORIZED)
    (asserts! (> (len device-type) u0) ERR_INVALID_PARAMS)
    (asserts! (is-none (map-get? device-registry { device-id: device-id })) ERR_ALREADY_EXISTS)

    (map-set device-registry
      { device-id: device-id }
      {
        owner: tx-sender,
        location-hash: location-hash,
        device-type: device-type,
        construction-date: current-block,
        last-maintenance: current-block,
        energy-output: initial-energy-output,
        atmospheric-readings: u0,
        community-votes: u0,
        active: true
      }
    )

    (map-set device-ownership
      { owner: tx-sender, device-id: device-id }
      { registered-at: current-block, maintenance-count: u0 }
    )

    (var-set total-devices device-id)
    (ok device-id)
  )
)

(define-public (update-device-energy-output (device-id uint) (new-output uint))
  (let ((device (unwrap! (map-get? device-registry { device-id: device-id }) ERR_DEVICE_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get owner device)) ERR_NOT_AUTHORIZED)
    (asserts! (var-get platform-active) ERR_NOT_AUTHORIZED)

    (map-set device-registry
      { device-id: device-id }
      (merge device { energy-output: new-output })
    )
    (ok true)
  )
)

(define-public (record-atmospheric-data
  (device-id uint)
  (temperature int)
  (humidity uint)
  (pressure uint)
  (energy-level uint))
  (let
    ((device (unwrap! (map-get? device-registry { device-id: device-id }) ERR_DEVICE_NOT_FOUND))
     (current-block burn-block-height)
     (environmental-score (calculate-environmental-score temperature humidity pressure energy-level)))

    (asserts! (is-eq tx-sender (get owner device)) ERR_NOT_AUTHORIZED)
    (asserts! (var-get platform-active) ERR_NOT_AUTHORIZED)

    (map-set atmospheric-data
      { device-id: device-id, timestamp: current-block }
      {
        temperature: temperature,
        humidity: humidity,
        pressure: pressure,
        energy-level: energy-level,
        environmental-score: environmental-score
      }
    )

    ;; Update device readings count
    (map-set device-registry
      { device-id: device-id }
      (merge device { atmospheric-readings: (+ (get atmospheric-readings device) u1) })
    )
    (ok environmental-score)
  )
)

;; Community Coordination Functions
(define-public (authorize-coordinator (coordinator principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-set community-coordinators
      { coordinator: coordinator }
      { authorized: true, devices-managed: u0, reputation: u100 }
    )
    (ok true)
  )
)

(define-public (community-vote-device (device-id uint))
  (let ((device (unwrap! (map-get? device-registry { device-id: device-id }) ERR_DEVICE_NOT_FOUND)))
    (asserts! (var-get platform-active) ERR_NOT_AUTHORIZED)
    (asserts! (get active device) ERR_INVALID_PARAMS)

    (map-set device-registry
      { device-id: device-id }
      (merge device { community-votes: (+ (get community-votes device) u1) })
    )
    (ok true)
  )
)

;; Maintenance and Updates
(define-public (perform-maintenance (device-id uint))
  (let
    ((device (unwrap! (map-get? device-registry { device-id: device-id }) ERR_DEVICE_NOT_FOUND))
     (ownership (unwrap! (map-get? device-ownership { owner: tx-sender, device-id: device-id }) ERR_NOT_AUTHORIZED))
     (current-block burn-block-height))

    (asserts! (is-eq tx-sender (get owner device)) ERR_NOT_AUTHORIZED)

    (map-set device-registry
      { device-id: device-id }
      (merge device { last-maintenance: current-block })
    )

    (map-set device-ownership
      { owner: tx-sender, device-id: device-id }
      (merge ownership { maintenance-count: (+ (get maintenance-count ownership) u1) })
    )
    (ok true)
  )
)

;; Helper Functions
(define-private (calculate-environmental-score (temp int) (humidity uint) (pressure uint) (energy uint))
  (let
    ((temp-score (if (and (>= temp -10) (<= temp 35)) u25 u0))
     (humidity-score (if (and (>= humidity u30) (<= humidity u70)) u25 u0))
     (pressure-score (if (and (>= pressure u950) (<= pressure u1050)) u25 u0))
     (energy-score (if (> energy u50) u25 u0)))
    (+ temp-score humidity-score pressure-score energy-score)
  )
)

;; Read-only Functions
(define-read-only (get-device-info (device-id uint))
  (map-get? device-registry { device-id: device-id })
)

(define-read-only (get-atmospheric-reading (device-id uint) (timestamp uint))
  (map-get? atmospheric-data { device-id: device-id, timestamp: timestamp })
)

(define-read-only (get-total-devices)
  (var-get total-devices)
)

(define-read-only (get-coordinator-info (coordinator principal))
  (map-get? community-coordinators { coordinator: coordinator })
)

(define-read-only (is-platform-active)
  (var-get platform-active)
)

;; ===============================
;; CONTRACT 2: COMMUNITY RESEARCH HUB
;; ===============================

;; Research Project Management
(define-data-var research-project-counter uint u0)
(define-data-var total-research-funding uint u0)

(define-map research-projects
  { project-id: uint }
  {
    researcher: principal,
    title: (string-ascii 100),
    description-hash: (buff 32),
    funding-goal: uint,
    current-funding: uint,
    start-block: uint,
    duration-blocks: uint,
    status: (string-ascii 20),
    community-support: uint,
    data-contributions: uint
  }
)

(define-map project-contributors
  { project-id: uint, contributor: principal }
  { contribution-amount: uint, data-points: uint, join-block: uint }
)

(define-map research-data-points
  { project-id: uint, data-id: uint }
  {
    contributor: principal,
    device-id: uint,
    measurement-type: (string-ascii 50),
    value: uint,
    confidence-level: uint,
    timestamp: uint,
    verified: bool
  }
)

;; Research Project Functions
(define-public (create-research-project
  (title (string-ascii 100))
  (description-hash (buff 32))
  (funding-goal uint)
  (duration-blocks uint))
  (let
    ((project-id (+ (var-get research-project-counter) u1))
     (current-block burn-block-height))

    (asserts! (var-get platform-active) ERR_NOT_AUTHORIZED)
    (asserts! (> (len title) u0) ERR_INVALID_PARAMS)
    (asserts! (> funding-goal u0) ERR_INVALID_PARAMS)
    (asserts! (> duration-blocks u0) ERR_INVALID_PARAMS)

    (map-set research-projects
      { project-id: project-id }
      {
        researcher: tx-sender,
        title: title,
        description-hash: description-hash,
        funding-goal: funding-goal,
        current-funding: u0,
        start-block: current-block,
        duration-blocks: duration-blocks,
        status: "ACTIVE",
        community-support: u0,
        data-contributions: u0
      }
    )

    (var-set research-project-counter project-id)
    (ok project-id)
  )
)

(define-public (contribute-to-research (project-id uint) (amount uint))
  (let ((project (unwrap! (map-get? research-projects { project-id: project-id }) ERR_DEVICE_NOT_FOUND)))
    (asserts! (var-get platform-active) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status project) "ACTIVE") ERR_INVALID_PARAMS)
    (asserts! (> amount u0) ERR_INVALID_PARAMS)

    ;; Update project funding
    (map-set research-projects
      { project-id: project-id }
      (merge project {
        current-funding: (+ (get current-funding project) amount),
        community-support: (+ (get community-support project) u1)
      })
    )

    ;; Record contributor
    (map-set project-contributors
      { project-id: project-id, contributor: tx-sender }
      {
        contribution-amount: amount,
        data-points: u0,
        join-block: burn-block-height
      }
    )

    (var-set total-research-funding (+ (var-get total-research-funding) amount))
    (ok true)
  )
)

(define-public (submit-research-data
  (project-id uint)
  (device-id uint)
  (measurement-type (string-ascii 50))
  (value uint)
  (confidence-level uint))
  (let
    ((project (unwrap! (map-get? research-projects { project-id: project-id }) ERR_DEVICE_NOT_FOUND))
     (device (unwrap! (map-get? device-registry { device-id: device-id }) ERR_DEVICE_NOT_FOUND))
     (data-id (+ (get data-contributions project) u1)))

    (asserts! (var-get platform-active) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status project) "ACTIVE") ERR_INVALID_PARAMS)
    (asserts! (is-eq tx-sender (get owner device)) ERR_NOT_AUTHORIZED)
    (asserts! (<= confidence-level u100) ERR_INVALID_PARAMS)

    (map-set research-data-points
      { project-id: project-id, data-id: data-id }
      {
        contributor: tx-sender,
        device-id: device-id,
        measurement-type: measurement-type,
        value: value,
        confidence-level: confidence-level,
        timestamp: burn-block-height,
        verified: false
      }
    )

    ;; Update project data count
    (map-set research-projects
      { project-id: project-id }
      (merge project { data-contributions: data-id })
    )

    ;; Update contributor data points
    (let ((contributor-info (default-to
          { contribution-amount: u0, data-points: u0, join-block: burn-block-height }
          (map-get? project-contributors { project-id: project-id, contributor: tx-sender }))))
      (map-set project-contributors
        { project-id: project-id, contributor: tx-sender }
        (merge contributor-info { data-points: (+ (get data-points contributor-info) u1) })
      )
    )

    (ok data-id)
  )
)

(define-public (verify-research-data (project-id uint) (data-id uint))
  (let
    ((project (unwrap! (map-get? research-projects { project-id: project-id }) ERR_DEVICE_NOT_FOUND))
     (data-point (unwrap! (map-get? research-data-points { project-id: project-id, data-id: data-id }) ERR_DEVICE_NOT_FOUND)))

    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (get verified data-point)) ERR_INVALID_PARAMS)

    (map-set research-data-points
      { project-id: project-id, data-id: data-id }
      (merge data-point { verified: true })
    )
    (ok true)
  )
)

;; Project Status Management
(define-public (complete-research-project (project-id uint))
  (let ((project (unwrap! (map-get? research-projects { project-id: project-id }) ERR_DEVICE_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get researcher project)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status project) "ACTIVE") ERR_INVALID_PARAMS)

    (map-set research-projects
      { project-id: project-id }
      (merge project { status: "COMPLETED" })
    )
    (ok true)
  )
)

;; Research Read-only Functions
(define-read-only (get-research-project (project-id uint))
  (map-get? research-projects { project-id: project-id })
)

(define-read-only (get-research-data (project-id uint) (data-id uint))
  (map-get? research-data-points { project-id: project-id, data-id: data-id })
)

(define-read-only (get-contributor-info (project-id uint) (contributor principal))
  (map-get? project-contributors { project-id: project-id, contributor: contributor })
)

(define-read-only (get-total-research-projects)
  (var-get research-project-counter)
)

(define-read-only (get-total-research-funding)
  (var-get total-research-funding)
)

;; Platform Administration
(define-public (toggle-platform-status)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set platform-active (not (var-get platform-active)))
    (ok (var-get platform-active))
  )
)
