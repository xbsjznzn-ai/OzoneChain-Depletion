;; Marine Phytoplankton Monitoring Contract
;; Tracks ocean productivity and phytoplankton population changes from increased UV exposure

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u300))
(define-constant err-invalid-data (err u301))
(define-constant err-site-not-found (err u302))
(define-constant err-unauthorized (err u303))
(define-constant err-site-inactive (err u304))
(define-constant err-sampling-too-frequent (err u305))

;; Productivity thresholds (mg C/m3/day)
(define-constant low-productivity u100)
(define-constant moderate-productivity u300)
(define-constant high-productivity u500)
(define-constant bloom-threshold u1000)

;; Data Variables
(define-data-var next-site-id uint u1)
(define-data-var next-sample-id uint u1)
(define-data-var minimum-sampling-interval uint u6) ;; blocks between samples
(define-data-var bloom-alert-threshold uint u800) ;; productivity threshold for alerts

;; Data Maps
(define-map monitoring-sites
  { site-id: uint }
  {
    operator: principal,
    site-name: (string-ascii 64),
    latitude: int,
    longitude: int,
    depth: uint, ;; meters
    ocean-region: (string-ascii 32),
    site-type: (string-ascii 32), ;; coastal, open-ocean, polar
    established-date: uint,
    active: bool,
    last-sample-time: uint
  }
)

(define-map phytoplankton-samples
  { sample-id: uint }
  {
    site-id: uint,
    chlorophyll-a: uint, ;; mg/m3 * 100 for precision
    primary-productivity: uint, ;; mg C/m3/day * 100
    cell-concentration: uint, ;; cells/mL * 1000
    species-diversity: uint, ;; Shannon index * 1000
    dominant-species: (string-ascii 64),
    water-temperature: int, ;; Celsius * 100
    salinity: uint, ;; PSU * 100
    ph-level: uint, ;; pH * 100
    dissolved-oxygen: uint, ;; mg/L * 100
    uv-penetration-depth: uint, ;; meters * 100
    sampling-date: uint,
    block-height: uint,
    quality-checked: bool
  }
)

(define-map site-operators
  { operator: principal }
  { sites: (list 5 uint) }
)

(define-map productivity-alerts
  { alert-id: uint }
  {
    site-id: uint,
    alert-type: (string-ascii 32), ;; "bloom", "decline", "uv-damage"
    productivity-level: uint,
    severity: uint, ;; 1=low, 2=medium, 3=high
    timestamp: uint,
    resolved: bool
  }
)

(define-map ecosystem-health
  { region: (string-ascii 32), month: uint, year: uint }
  {
    avg-productivity: uint,
    biodiversity-index: uint,
    bloom-events: uint,
    decline-events: uint,
    total-samples: uint,
    health-score: uint ;; 0-100 composite score
  }
)

;; Authorization Functions
(define-read-only (is-contract-owner (user principal))
  (is-eq user contract-owner)
)

(define-read-only (is-site-operator (user principal) (site-id uint))
  (match (map-get? monitoring-sites { site-id: site-id })
    site (is-eq user (get operator site))
    false
  )
)

;; Site Management Functions
(define-public (register-monitoring-site
  (operator principal)
  (site-name (string-ascii 64))
  (latitude int)
  (longitude int)
  (depth uint)
  (ocean-region (string-ascii 32))
  (site-type (string-ascii 32))
)
  (let (
    (site-id (var-get next-site-id))
  )
    (asserts! (is-contract-owner tx-sender) err-owner-only)
    (asserts! (and (>= latitude -90000) (<= latitude 90000)) err-invalid-data)
    (asserts! (and (>= longitude -180000) (<= longitude 180000)) err-invalid-data)
    (asserts! (<= depth u11000) err-invalid-data) ;; Max 11km depth
    
    (map-set monitoring-sites
      { site-id: site-id }
      {
        operator: operator,
        site-name: site-name,
        latitude: latitude,
        longitude: longitude,
        depth: depth,
        ocean-region: ocean-region,
        site-type: site-type,
        established-date: stacks-block-height,
        active: true,
        last-sample-time: u0
      }
    )
    
    (map-set site-operators
      { operator: operator }
      {
        sites: (unwrap! (as-max-len?
          (append (default-to (list) (get sites (map-get? site-operators { operator: operator }))) site-id)
          u5)
          err-invalid-data
        )
      }
    )
    
    (var-set next-site-id (+ site-id u1))
    (ok site-id)
  )
)

;; Sampling Functions
(define-public (submit-phytoplankton-sample
  (site-id uint)
  (chlorophyll-a uint)
  (primary-productivity uint)
  (cell-concentration uint)
  (species-diversity uint)
  (dominant-species (string-ascii 64))
  (water-temperature int)
  (salinity uint)
  (ph-level uint)
  (dissolved-oxygen uint)
  (uv-penetration-depth uint)
)
  (let (
    (sample-id (var-get next-sample-id))
    (site (unwrap! (map-get? monitoring-sites { site-id: site-id }) err-site-not-found))
    (time-since-last (- stacks-block-height (get last-sample-time site)))
  )
    (asserts! (is-site-operator tx-sender site-id) err-unauthorized)
    (asserts! (get active site) err-site-inactive)
    (asserts! (> time-since-last (var-get minimum-sampling-interval)) err-sampling-too-frequent)
    (asserts! (<= chlorophyll-a u10000) err-invalid-data) ;; Max 100 mg/m3
    (asserts! (<= primary-productivity u500000) err-invalid-data) ;; Max 5000 mg C/m3/day
    (asserts! (<= cell-concentration u1000000) err-invalid-data) ;; Max 1M cells/mL
    (asserts! (<= species-diversity u10000) err-invalid-data) ;; Max Shannon index 10
    (asserts! (and (>= water-temperature -500) (<= water-temperature 4000)) err-invalid-data) ;; -5C to 40C
    (asserts! (<= salinity u4000) err-invalid-data) ;; Max 40 PSU
    (asserts! (and (>= ph-level u700) (<= ph-level u900)) err-invalid-data) ;; pH 7.0 to 9.0
    (asserts! (<= dissolved-oxygen u2000) err-invalid-data) ;; Max 20 mg/L
    (asserts! (<= uv-penetration-depth u20000) err-invalid-data) ;; Max 200m
    
    (map-set phytoplankton-samples
      { sample-id: sample-id }
      {
        site-id: site-id,
        chlorophyll-a: chlorophyll-a,
        primary-productivity: primary-productivity,
        cell-concentration: cell-concentration,
        species-diversity: species-diversity,
        dominant-species: dominant-species,
        water-temperature: water-temperature,
        salinity: salinity,
        ph-level: ph-level,
        dissolved-oxygen: dissolved-oxygen,
        uv-penetration-depth: uv-penetration-depth,
        sampling-date: (unwrap-panic (get-stacks-block-info? time stacks-block-height)),
        block-height: stacks-block-height,
        quality-checked: false
      }
    )
    
    ;; Update site's last sample time
    (map-set monitoring-sites
      { site-id: site-id }
      (merge site { last-sample-time: stacks-block-height })
    )
    
    ;; Check for alert conditions
    (unwrap-panic (check-productivity-alerts site-id primary-productivity))
    
    (var-set next-sample-id (+ sample-id u1))
    (ok sample-id)
  )
)

;; Alert System Functions
(define-private (check-productivity-alerts (site-id uint) (productivity uint))
  (let (
    (alert-id (var-get next-sample-id))
    (alert-type (get-productivity-alert-type productivity))
    (severity (get-productivity-severity productivity))
  )
    (if (> severity u0)
      (begin
        (map-set productivity-alerts
          { alert-id: alert-id }
          {
            site-id: site-id,
            alert-type: alert-type,
            productivity-level: productivity,
            severity: severity,
            timestamp: stacks-block-height,
            resolved: false
          }
        )
        (ok true)
      )
      (ok false)
    )
  )
)

(define-private (get-productivity-alert-type (productivity uint))
  (if (>= productivity bloom-threshold) "bloom"
    (if (<= productivity low-productivity) "decline"
      "normal"
    )
  )
)

(define-private (get-productivity-severity (productivity uint))
  (if (>= productivity (* bloom-threshold u2)) u3 ;; extreme bloom
    (if (>= productivity bloom-threshold) u2 ;; bloom
      (if (<= productivity (/ low-productivity u2)) u3 ;; severe decline
        (if (<= productivity low-productivity) u1 u0) ;; decline or normal
      )
    )
  )
)

;; Health Assessment Functions
(define-public (update-ecosystem-health
  (region (string-ascii 32))
  (month uint)
  (year uint)
  (avg-productivity uint)
  (biodiversity-index uint)
  (bloom-events uint)
  (decline-events uint)
  (total-samples uint)
  (health-score uint)
)
  (begin
    (asserts! (is-contract-owner tx-sender) err-owner-only)
    (asserts! (and (<= month u12) (> month u0)) err-invalid-data)
    (asserts! (<= health-score u100) err-invalid-data)
    
    (map-set ecosystem-health
      { region: region, month: month, year: year }
      {
        avg-productivity: avg-productivity,
        biodiversity-index: biodiversity-index,
        bloom-events: bloom-events,
        decline-events: decline-events,
        total-samples: total-samples,
        health-score: health-score
      }
    )
    (ok true)
  )
)

(define-private (calculate-health-score (productivity uint) (diversity uint) (bloom-events uint) (decline-events uint))
  (let (
    (prod-score (if (and (>= productivity low-productivity) (<= productivity high-productivity)) u30 u10))
    (diversity-score (if (>= diversity u2000) u30 u15)) ;; Shannon index >= 2.0
    (event-penalty (* (+ bloom-events decline-events) u5))
  )
    (if (>= (+ prod-score diversity-score) event-penalty)
      (- (+ prod-score diversity-score) event-penalty)
      u0
    )
  )
)

;; Read-only Functions
(define-read-only (get-site-info (site-id uint))
  (map-get? monitoring-sites { site-id: site-id })
)

(define-read-only (get-sample-info (sample-id uint))
  (map-get? phytoplankton-samples { sample-id: sample-id })
)

(define-read-only (get-operator-sites (operator principal))
  (map-get? site-operators { operator: operator })
)

(define-read-only (get-ecosystem-health (region (string-ascii 32)) (month uint) (year uint))
  (map-get? ecosystem-health { region: region, month: month, year: year })
)

(define-read-only (get-productivity-category (productivity uint))
  (if (>= productivity bloom-threshold) "bloom"
    (if (>= productivity high-productivity) "high"
      (if (>= productivity moderate-productivity) "moderate"
        (if (>= productivity low-productivity) "low" "very-low")
      )
    )
  )
)

(define-read-only (get-contract-stats)
  {
    total-sites: (- (var-get next-site-id) u1),
    total-samples: (- (var-get next-sample-id) u1),
    sampling-interval: (var-get minimum-sampling-interval),
    bloom-threshold: (var-get bloom-alert-threshold)
  }
)

(define-read-only (is-uv-damage-indicated (uv-penetration uint) (productivity uint))
  (and (> uv-penetration u5000) (< productivity moderate-productivity)) ;; Deep UV + low productivity
)

;; Admin Functions
(define-public (set-bloom-threshold (threshold uint))
  (begin
    (asserts! (is-contract-owner tx-sender) err-owner-only)
    (asserts! (and (>= threshold u500) (<= threshold u2000)) err-invalid-data)
    
    (var-set bloom-alert-threshold threshold)
    (ok true)
  )
)

(define-public (quality-check-sample (sample-id uint) (approved bool))
  (let (
    (sample (unwrap! (map-get? phytoplankton-samples { sample-id: sample-id }) err-invalid-data))
  )
    (asserts! (is-contract-owner tx-sender) err-owner-only)
    
    (map-set phytoplankton-samples
      { sample-id: sample-id }
      (merge sample { quality-checked: true })
    )
    (ok approved)
  )
)

(define-public (resolve-alert (alert-id uint))
  (let (
    (alert (unwrap! (map-get? productivity-alerts { alert-id: alert-id }) err-invalid-data))
  )
    (asserts! (is-contract-owner tx-sender) err-owner-only)
    
    (map-set productivity-alerts
      { alert-id: alert-id }
      (merge alert { resolved: true })
    )
    (ok true)
  )
)

;; title: marine-phytoplankton-monitoring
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

