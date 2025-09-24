;; Ozone Layer Surveillance Contract
;; Monitors atmospheric ozone concentration levels and tracks ozone hole formation over polar regions

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-invalid-data (err u101))
(define-constant err-station-exists (err u102))
(define-constant err-station-not-found (err u103))
(define-constant err-unauthorized (err u104))

;; Data Variables
(define-data-var next-station-id uint u1)
(define-data-var next-measurement-id uint u1)
(define-data-var min-ozone-level uint u200) ;; Dobson Units minimum threshold
(define-data-var max-ozone-level uint u500) ;; Dobson Units maximum threshold

;; Data Maps
(define-map monitoring-stations
  { station-id: uint }
  {
    operator: principal,
    latitude: int,
    longitude: int,
    altitude: uint,
    station-name: (string-ascii 64),
    active: bool,
    registration-height: uint
  }
)

(define-map ozone-measurements
  { measurement-id: uint }
  {
    station-id: uint,
    ozone-level: uint, ;; Dobson Units * 100 for precision
    uv-index: uint,
    temperature: int, ;; Celsius * 100 for precision
    measurement-time: uint,
    block-height: uint,
    validated: bool
  }
)

(define-map station-operators
  { operator: principal }
  { stations: (list 10 uint) }
)

(define-map daily-averages
  { date: uint, region: (string-ascii 32) }
  {
    avg-ozone-level: uint,
    measurement-count: uint,
    min-level: uint,
    max-level: uint,
    ozone-hole-detected: bool
  }
)

;; Authorization Functions
(define-read-only (is-contract-owner (user principal))
  (is-eq user contract-owner)
)

(define-read-only (is-station-operator (user principal) (station-id uint))
  (match (map-get? monitoring-stations { station-id: station-id })
    station (is-eq user (get operator station))
    false
  )
)

;; Station Management Functions
(define-public (register-monitoring-station 
  (operator principal)
  (latitude int)
  (longitude int)
  (altitude uint)
  (station-name (string-ascii 64))
)
  (let (
    (station-id (var-get next-station-id))
  )
    (asserts! (is-contract-owner tx-sender) err-owner-only)
    (asserts! (and (>= latitude -90000) (<= latitude 90000)) err-invalid-data)
    (asserts! (and (>= longitude -180000) (<= longitude 180000)) err-invalid-data)
    (asserts! (<= altitude u10000) err-invalid-data)
    
    (map-set monitoring-stations
      { station-id: station-id }
      {
        operator: operator,
        latitude: latitude,
        longitude: longitude,
        altitude: altitude,
        station-name: station-name,
        active: true,
        registration-height: stacks-block-height
      }
    )
    
    (let (
      (current-stations (default-to (list) (get stations (map-get? station-operators { operator: operator }))))
    )
      (map-set station-operators
        { operator: operator }
        {
          stations: (unwrap! (as-max-len? 
            (append current-stations station-id) 
            u10) 
            err-invalid-data
          )
        }
      )
    )
    
    (var-set next-station-id (+ station-id u1))
    (ok station-id)
  )
)

(define-public (deactivate-station (station-id uint))
  (let (
    (station (unwrap! (map-get? monitoring-stations { station-id: station-id }) err-station-not-found))
  )
    (asserts! (or (is-contract-owner tx-sender) (is-station-operator tx-sender station-id)) err-unauthorized)
    
    (map-set monitoring-stations
      { station-id: station-id }
      (merge station { active: false })
    )
    (ok true)
  )
)

;; Measurement Functions
(define-public (submit-measurement
  (station-id uint)
  (ozone-level uint)
  (uv-index uint)
  (temperature int)
)
  (let (
    (measurement-id (var-get next-measurement-id))
    (station (unwrap! (map-get? monitoring-stations { station-id: station-id }) err-station-not-found))
  )
    (asserts! (is-station-operator tx-sender station-id) err-unauthorized)
    (asserts! (get active station) err-invalid-data)
    (asserts! (and (>= ozone-level u0) (<= ozone-level u60000)) err-invalid-data) ;; Max 600 DU
    (asserts! (<= uv-index u1500) err-invalid-data) ;; Max UV index 15
    (asserts! (and (>= temperature -10000) (<= temperature 5000)) err-invalid-data) ;; -100C to 50C
    
    (map-set ozone-measurements
      { measurement-id: measurement-id }
      {
        station-id: station-id,
        ozone-level: ozone-level,
        uv-index: uv-index,
        temperature: temperature,
        measurement-time: (unwrap-panic (get-stacks-block-info? time stacks-block-height)),
        block-height: stacks-block-height,
        validated: false
      }
    )
    
    (var-set next-measurement-id (+ measurement-id u1))
    (ok measurement-id)
  )
)

(define-public (validate-measurement (measurement-id uint))
  (let (
    (measurement (unwrap! (map-get? ozone-measurements { measurement-id: measurement-id }) err-invalid-data))
  )
    (asserts! (is-contract-owner tx-sender) err-owner-only)
    
    (map-set ozone-measurements
      { measurement-id: measurement-id }
      (merge measurement { validated: true })
    )
    (ok true)
  )
)

;; Data Analysis Functions
(define-public (update-daily-average
  (date uint)
  (region (string-ascii 32))
  (avg-ozone-level uint)
  (measurement-count uint)
  (min-level uint)
  (max-level uint)
  (ozone-hole-detected bool)
)
  (begin
    (asserts! (is-contract-owner tx-sender) err-owner-only)
    (asserts! (> measurement-count u0) err-invalid-data)
    
    (map-set daily-averages
      { date: date, region: region }
      {
        avg-ozone-level: avg-ozone-level,
        measurement-count: measurement-count,
        min-level: min-level,
        max-level: max-level,
        ozone-hole-detected: ozone-hole-detected
      }
    )
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-station-info (station-id uint))
  (map-get? monitoring-stations { station-id: station-id })
)

(define-read-only (get-measurement-info (measurement-id uint))
  (map-get? ozone-measurements { measurement-id: measurement-id })
)

(define-read-only (get-operator-stations (operator principal))
  (map-get? station-operators { operator: operator })
)

(define-read-only (get-daily-average (date uint) (region (string-ascii 32)))
  (map-get? daily-averages { date: date, region: region })
)

(define-read-only (get-contract-stats)
  {
    total-stations: (- (var-get next-station-id) u1),
    total-measurements: (- (var-get next-measurement-id) u1),
    min-ozone-threshold: (var-get min-ozone-level),
    max-ozone-threshold: (var-get max-ozone-level)
  }
)

(define-read-only (is-ozone-depletion-detected (ozone-level uint))
  (< ozone-level (var-get min-ozone-level))
)

;; Admin Functions
(define-public (set-ozone-thresholds (min-level uint) (max-level uint))
  (begin
    (asserts! (is-contract-owner tx-sender) err-owner-only)
    (asserts! (< min-level max-level) err-invalid-data)
    
    (var-set min-ozone-level min-level)
    (var-set max-ozone-level max-level)
    (ok true)
  )
)

;; title: ozone-layer-surveillance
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

