;; UV Radiation Measurement Contract
;; Manages ground-based UV sensor networks and measures increased radiation exposure from ozone depletion

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-invalid-data (err u201))
(define-constant err-sensor-not-found (err u202))
(define-constant err-unauthorized (err u203))
(define-constant err-sensor-inactive (err u204))

;; UV Index Categories
(define-constant uv-low u300) ;; 0-3
(define-constant uv-moderate u600) ;; 3-6
(define-constant uv-high u800) ;; 6-8
(define-constant uv-very-high u1100) ;; 8-11
(define-constant uv-extreme u1500) ;; 11+

;; Data Variables
(define-data-var next-sensor-id uint u1)
(define-data-var next-reading-id uint u1)
(define-data-var alert-threshold uint u800) ;; UV Index 8.0
(define-data-var calibration-interval uint u144) ;; blocks (approximately daily)

;; Data Maps
(define-map uv-sensors
  { sensor-id: uint }
  {
    operator: principal,
    latitude: int,
    longitude: int,
    elevation: uint,
    sensor-type: (string-ascii 32),
    installation-date: uint,
    active: bool,
    last-calibration: uint,
    calibration-factor: uint
  }
)

(define-map uv-readings
  { reading-id: uint }
  {
    sensor-id: uint,
    uv-index: uint, ;; UV Index * 100 for precision
    uv-a-intensity: uint, ;; uW/cm2 * 100
    uv-b-intensity: uint, ;; uW/cm2 * 100
    solar-zenith-angle: uint, ;; degrees * 100
    cloud-cover: uint, ;; percentage * 100
    timestamp: uint,
    block-height: uint,
    quality-flag: uint, ;; 0=good, 1=questionable, 2=bad
    validated: bool
  }
)

(define-map sensor-operators
  { operator: principal }
  { sensors: (list 5 uint) }
)

(define-map uv-alerts
  { alert-id: uint }
  {
    sensor-id: uint,
    alert-level: uint, ;; 1=high, 2=very-high, 3=extreme
    uv-index: uint,
    issue-time: uint,
    duration: uint, ;; expected duration in blocks
    acknowledged: bool
  }
)

(define-map regional-statistics
  { region: (string-ascii 32), date: uint }
  {
    avg-uv-index: uint,
    max-uv-index: uint,
    readings-count: uint,
    high-uv-hours: uint,
    extreme-events: uint
  }
)

;; Authorization Functions
(define-read-only (is-contract-owner (user principal))
  (is-eq user contract-owner)
)

(define-read-only (is-sensor-operator (user principal) (sensor-id uint))
  (match (map-get? uv-sensors { sensor-id: sensor-id })
    sensor (is-eq user (get operator sensor))
    false
  )
)

;; Sensor Management Functions
(define-public (register-uv-sensor
  (operator principal)
  (latitude int)
  (longitude int)
  (elevation uint)
  (sensor-type (string-ascii 32))
  (calibration-factor uint)
)
  (let (
    (sensor-id (var-get next-sensor-id))
  )
    (asserts! (is-contract-owner tx-sender) err-owner-only)
    (asserts! (and (>= latitude -90000) (<= latitude 90000)) err-invalid-data)
    (asserts! (and (>= longitude -180000) (<= longitude 180000)) err-invalid-data)
    (asserts! (<= elevation u9000) err-invalid-data) ;; Max 9000m elevation
    (asserts! (and (>= calibration-factor u50) (<= calibration-factor u150)) err-invalid-data)
    
    (map-set uv-sensors
      { sensor-id: sensor-id }
      {
        operator: operator,
        latitude: latitude,
        longitude: longitude,
        elevation: elevation,
        sensor-type: sensor-type,
        installation-date: stacks-block-height,
        active: true,
        last-calibration: stacks-block-height,
        calibration-factor: calibration-factor
      }
    )
    
    (map-set sensor-operators
      { operator: operator }
      {
        sensors: (unwrap! (as-max-len?
          (append (default-to (list) (get sensors (map-get? sensor-operators { operator: operator }))) sensor-id)
          u5)
          err-invalid-data
        )
      }
    )
    
    (var-set next-sensor-id (+ sensor-id u1))
    (ok sensor-id)
  )
)

(define-public (calibrate-sensor (sensor-id uint) (calibration-factor uint))
  (let (
    (sensor (unwrap! (map-get? uv-sensors { sensor-id: sensor-id }) err-sensor-not-found))
  )
    (asserts! (is-sensor-operator tx-sender sensor-id) err-unauthorized)
    (asserts! (and (>= calibration-factor u50) (<= calibration-factor u150)) err-invalid-data)
    
    (map-set uv-sensors
      { sensor-id: sensor-id }
      (merge sensor {
        calibration-factor: calibration-factor,
        last-calibration: stacks-block-height
      })
    )
    (ok true)
  )
)

;; UV Measurement Functions
(define-public (submit-uv-reading
  (sensor-id uint)
  (uv-index uint)
  (uv-a-intensity uint)
  (uv-b-intensity uint)
  (solar-zenith-angle uint)
  (cloud-cover uint)
)
  (let (
    (reading-id (var-get next-reading-id))
    (sensor (unwrap! (map-get? uv-sensors { sensor-id: sensor-id }) err-sensor-not-found))
    (quality-flag (calculate-quality-flag uv-index solar-zenith-angle cloud-cover))
  )
    (asserts! (is-sensor-operator tx-sender sensor-id) err-unauthorized)
    (asserts! (get active sensor) err-sensor-inactive)
    (asserts! (<= uv-index u2000) err-invalid-data) ;; Max UV Index 20
    (asserts! (<= uv-a-intensity u100000) err-invalid-data) ;; Max 1000 uW/cm2
    (asserts! (<= uv-b-intensity u50000) err-invalid-data) ;; Max 500 uW/cm2
    (asserts! (<= solar-zenith-angle u9000) err-invalid-data) ;; Max 90 degrees
    (asserts! (<= cloud-cover u10000) err-invalid-data) ;; Max 100%
    
    (map-set uv-readings
      { reading-id: reading-id }
      {
        sensor-id: sensor-id,
        uv-index: uv-index,
        uv-a-intensity: uv-a-intensity,
        uv-b-intensity: uv-b-intensity,
        solar-zenith-angle: solar-zenith-angle,
        cloud-cover: cloud-cover,
        timestamp: (unwrap-panic (get-stacks-block-info? time stacks-block-height)),
        block-height: stacks-block-height,
        quality-flag: quality-flag,
        validated: false
      }
    )
    
    ;; Check if alert should be issued
    (unwrap-panic (if (>= uv-index (var-get alert-threshold)) (issue-uv-alert sensor-id uv-index) (ok true)))
    
    (var-set next-reading-id (+ reading-id u1))
    (ok reading-id)
  )
)

;; Alert System Functions
(define-private (issue-uv-alert (sensor-id uint) (uv-index uint))
  (let (
    (alert-level (get-alert-level uv-index))
    (alert-id (var-get next-reading-id)) ;; Reuse counter for simplicity
  )
    (map-set uv-alerts
      { alert-id: alert-id }
      {
        sensor-id: sensor-id,
        alert-level: alert-level,
        uv-index: uv-index,
        issue-time: stacks-block-height,
        duration: (get-expected-duration alert-level),
        acknowledged: false
      }
    )
    (ok true)
  )
)

(define-private (get-alert-level (uv-index uint))
  (if (>= uv-index uv-extreme) u3
    (if (>= uv-index uv-very-high) u2
      (if (>= uv-index uv-high) u1 u0)
    )
  )
)

(define-private (get-expected-duration (alert-level uint))
  (if (is-eq alert-level u3) u72 ;; 12 hours for extreme
    (if (is-eq alert-level u2) u36 ;; 6 hours for very high
      u18 ;; 3 hours for high
    )
  )
)

(define-private (calculate-quality-flag (uv-index uint) (zenith-angle uint) (cloud-cover uint))
  (if (or (> zenith-angle u8500) (> cloud-cover u9000)) u2 ;; bad quality
    (if (or (> zenith-angle u7500) (> cloud-cover u7000)) u1 ;; questionable
      u0 ;; good quality
    )
  )
)

;; Statistics Functions
(define-public (update-regional-stats
  (region (string-ascii 32))
  (date uint)
  (avg-uv-index uint)
  (max-uv-index uint)
  (readings-count uint)
  (high-uv-hours uint)
  (extreme-events uint)
)
  (begin
    (asserts! (is-contract-owner tx-sender) err-owner-only)
    
    (map-set regional-statistics
      { region: region, date: date }
      {
        avg-uv-index: avg-uv-index,
        max-uv-index: max-uv-index,
        readings-count: readings-count,
        high-uv-hours: high-uv-hours,
        extreme-events: extreme-events
      }
    )
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-sensor-info (sensor-id uint))
  (map-get? uv-sensors { sensor-id: sensor-id })
)

(define-read-only (get-reading-info (reading-id uint))
  (map-get? uv-readings { reading-id: reading-id })
)

(define-read-only (get-operator-sensors (operator principal))
  (map-get? sensor-operators { operator: operator })
)

(define-read-only (get-regional-stats (region (string-ascii 32)) (date uint))
  (map-get? regional-statistics { region: region, date: date })
)

(define-read-only (get-uv-category (uv-index uint))
  (if (< uv-index uv-low) "low"
    (if (< uv-index uv-moderate) "moderate"
      (if (< uv-index uv-high) "high"
        (if (< uv-index uv-very-high) "very-high" "extreme")
      )
    )
  )
)

(define-read-only (get-contract-stats)
  {
    total-sensors: (- (var-get next-sensor-id) u1),
    total-readings: (- (var-get next-reading-id) u1),
    alert-threshold: (var-get alert-threshold),
    calibration-interval: (var-get calibration-interval)
  }
)

(define-read-only (needs-calibration (sensor-id uint))
  (match (map-get? uv-sensors { sensor-id: sensor-id })
    sensor (> (- stacks-block-height (get last-calibration sensor)) (var-get calibration-interval))
    false
  )
)

;; Admin Functions
(define-public (set-alert-threshold (threshold uint))
  (begin
    (asserts! (is-contract-owner tx-sender) err-owner-only)
    (asserts! (and (>= threshold u300) (<= threshold u1500)) err-invalid-data)
    
    (var-set alert-threshold threshold)
    (ok true)
  )
)

(define-public (acknowledge-alert (alert-id uint))
  (let (
    (alert (unwrap! (map-get? uv-alerts { alert-id: alert-id }) err-invalid-data))
  )
    (asserts! (is-contract-owner tx-sender) err-owner-only)
    
    (map-set uv-alerts
      { alert-id: alert-id }
      (merge alert { acknowledged: true })
    )
    (ok true)
  )
)

;; title: uv-radiation-measurement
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

