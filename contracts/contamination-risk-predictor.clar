;; Contamination Risk Predictor Contract
;; Early warning system using sensor data and historical patterns to identify food safety risks

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u1))
(define-constant ERR-SENSOR-NOT-FOUND (err u2))
(define-constant ERR-INVALID-SENSOR-DATA (err u3))
(define-constant ERR-INVALID-RISK-LEVEL (err u4))
(define-constant ERR-ALERT-NOT-FOUND (err u5))
(define-constant ERR-INVALID-THRESHOLD (err u6))
(define-constant ERR-SENSOR-EXISTS (err u7))
(define-constant ERR-FACILITY-NOT-FOUND (err u8))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Sensor types
(define-constant TEMPERATURE-SENSOR u1)
(define-constant HUMIDITY-SENSOR u2)
(define-constant PH-SENSOR u3)
(define-constant BACTERIA-SENSOR u4)
(define-constant CHEMICAL-SENSOR u5)
(define-constant AIR-QUALITY-SENSOR u6)

;; Risk levels
(define-constant LOW-RISK u1)
(define-constant MEDIUM-RISK u2)
(define-constant HIGH-RISK u3)
(define-constant CRITICAL-RISK u4)

;; Facility types
(define-constant FARM u1)
(define-constant PROCESSING-PLANT u2)
(define-constant WAREHOUSE u3)
(define-constant TRANSPORT-VEHICLE u4)
(define-constant RETAIL-STORE u5)

;; Alert statuses
(define-constant ALERT-ACTIVE u1)
(define-constant ALERT-ACKNOWLEDGED u2)
(define-constant ALERT-RESOLVED u3)

;; Data structures
(define-map facilities
  { facility-id: uint }
  {
    owner: principal,
    facility-type: uint,
    name: (string-ascii 50),
    location: { lat: int, lng: int },
    active: bool,
    registration-date: uint,
    compliance-score: uint
  }
)

(define-map sensors
  { sensor-id: uint }
  {
    facility-id: uint,
    sensor-type: uint,
    location-description: (string-ascii 100),
    installed-by: principal,
    installation-date: uint,
    active: bool,
    calibration-date: uint
  }
)

(define-map sensor-data
  { sensor-id: uint, reading-id: uint }
  {
    value: int,
    timestamp: uint,
    quality-score: uint,
    environmental-conditions: (string-ascii 50),
    recorded-by: principal
  }
)

(define-map risk-assessments
  { assessment-id: uint }
  {
    facility-id: uint,
    risk-level: uint,
    risk-score: uint,
    contributing-factors: (list 5 uint),
    assessment-date: uint,
    assessor: principal,
    validity-period: uint
  }
)

(define-map contamination-alerts
  { alert-id: uint }
  {
    facility-id: uint,
    sensor-id: uint,
    alert-type: uint,
    severity: uint,
    description: (string-ascii 200),
    triggered-at: uint,
    status: uint,
    acknowledged-by: (optional principal),
    resolved-at: (optional uint)
  }
)

(define-map risk-thresholds
  { facility-type: uint, sensor-type: uint }
  {
    min-safe-value: int,
    max-safe-value: int,
    warning-threshold: int,
    critical-threshold: int,
    last-updated: uint
  }
)

(define-map contamination-history
  { incident-id: uint }
  {
    facility-id: uint,
    contamination-type: uint,
    severity-level: uint,
    affected-products: uint,
    incident-date: uint,
    resolution-date: uint,
    lessons-learned: (string-ascii 200),
    reported-by: principal
  }
)

;; Data variables
(define-data-var next-facility-id uint u1)
(define-data-var next-sensor-id uint u1)
(define-data-var next-reading-id uint u1)
(define-data-var next-assessment-id uint u1)
(define-data-var next-alert-id uint u1)
(define-data-var next-incident-id uint u1)
(define-data-var total-facilities uint u0)
(define-data-var total-sensors uint u0)
(define-data-var total-alerts uint u0)

;; Private functions
(define-private (is-authorized (caller principal))
  (or (is-eq caller CONTRACT-OWNER)
      (is-some (map-get? facilities { facility-id: u1 })))
)

(define-private (is-valid-sensor-type (sensor-type uint))
  (or (is-eq sensor-type TEMPERATURE-SENSOR)
      (is-eq sensor-type HUMIDITY-SENSOR)
      (is-eq sensor-type PH-SENSOR)
      (is-eq sensor-type BACTERIA-SENSOR)
      (is-eq sensor-type CHEMICAL-SENSOR)
      (is-eq sensor-type AIR-QUALITY-SENSOR))
)

(define-private (is-valid-facility-type (facility-type uint))
  (or (is-eq facility-type FARM)
      (is-eq facility-type PROCESSING-PLANT)
      (is-eq facility-type WAREHOUSE)
      (is-eq facility-type TRANSPORT-VEHICLE)
      (is-eq facility-type RETAIL-STORE))
)

(define-private (calculate-risk-score (sensor-value int) (sensor-type uint) (facility-type uint) (historical-data (list 5 uint)))
  (let
    (
      (threshold (default-to { min-safe-value: -1000, max-safe-value: 1000, warning-threshold: 800, critical-threshold: 950, last-updated: u0 }
                            (map-get? risk-thresholds { facility-type: facility-type, sensor-type: sensor-type })))
      (base-risk (if (or (< sensor-value (get min-safe-value threshold)) (> sensor-value (get max-safe-value threshold))) u50 u10))
      (trend-risk (fold + historical-data u0))
      (facility-risk (if (is-eq facility-type PROCESSING-PLANT) u20 u10))
    )
    (+ base-risk (+ (/ trend-risk u5) facility-risk))
  )
)

(define-private (determine-risk-level (risk-score uint))
  (if (>= risk-score u80) CRITICAL-RISK
      (if (>= risk-score u60) HIGH-RISK
          (if (>= risk-score u40) MEDIUM-RISK LOW-RISK)))
)

(define-private (should-trigger-alert (sensor-value int) (facility-type uint) (sensor-type uint))
  (let
    (
      (threshold (map-get? risk-thresholds { facility-type: facility-type, sensor-type: sensor-type }))
    )
    (match threshold
      threshold-data
      (or (< sensor-value (get min-safe-value threshold-data))
          (> sensor-value (get max-safe-value threshold-data)))
      false
    )
  )
)

;; Public functions
(define-public (register-facility (facility-type uint) (name (string-ascii 50)) (lat int) (lng int))
  (let
    (
      (new-facility-id (var-get next-facility-id))
    )
    (asserts! (is-valid-facility-type facility-type) ERR-INVALID-SENSOR-DATA)
    
    (map-set facilities
      { facility-id: new-facility-id }
      {
        owner: tx-sender,
        facility-type: facility-type,
        name: name,
        location: { lat: lat, lng: lng },
        active: true,
        registration-date: stacks-block-height,
        compliance-score: u100
      }
    )
    
    ;; Initialize default thresholds for this facility type
    (map-set risk-thresholds
      { facility-type: facility-type, sensor-type: TEMPERATURE-SENSOR }
      {
        min-safe-value: 20,
        max-safe-value: 250,
        warning-threshold: 300,
        critical-threshold: 350,
        last-updated: stacks-block-height
      }
    )
    
    (var-set next-facility-id (+ new-facility-id u1))
    (var-set total-facilities (+ (var-get total-facilities) u1))
    (ok new-facility-id)
  )
)

(define-public (register-sensor (facility-id uint) (sensor-type uint) (location-description (string-ascii 100)))
  (let
    (
      (facility (unwrap! (map-get? facilities { facility-id: facility-id }) ERR-FACILITY-NOT-FOUND))
      (new-sensor-id (var-get next-sensor-id))
    )
    (asserts! (is-valid-sensor-type sensor-type) ERR-INVALID-SENSOR-DATA)
    (asserts! (get active facility) ERR-FACILITY-NOT-FOUND)
    
    (map-set sensors
      { sensor-id: new-sensor-id }
      {
        facility-id: facility-id,
        sensor-type: sensor-type,
        location-description: location-description,
        installed-by: tx-sender,
        installation-date: stacks-block-height,
        active: true,
        calibration-date: stacks-block-height
      }
    )
    
    (var-set next-sensor-id (+ new-sensor-id u1))
    (var-set total-sensors (+ (var-get total-sensors) u1))
    (ok new-sensor-id)
  )
)

(define-public (record-sensor-data (sensor-id uint) (value int) (quality-score uint) (environmental-conditions (string-ascii 50)))
  (let
    (
      (sensor (unwrap! (map-get? sensors { sensor-id: sensor-id }) ERR-SENSOR-NOT-FOUND))
      (facility (unwrap! (map-get? facilities { facility-id: (get facility-id sensor) }) ERR-FACILITY-NOT-FOUND))
      (reading-id (var-get next-reading-id))
      (should-alert false)
    )
    (asserts! (get active sensor) ERR-SENSOR-NOT-FOUND)
    (asserts! (>= quality-score u1) ERR-INVALID-SENSOR-DATA)
    (asserts! (<= quality-score u10) ERR-INVALID-SENSOR-DATA)
    
    (map-set sensor-data
      { sensor-id: sensor-id, reading-id: reading-id }
      {
        value: value,
        timestamp: stacks-block-height,
        quality-score: quality-score,
        environmental-conditions: environmental-conditions,
        recorded-by: tx-sender
      }
    )
    
    ;; Update counter early
    (var-set next-reading-id (+ reading-id u1))
    
    (if (should-trigger-alert value (get facility-type facility) (get sensor-type sensor))
      (begin
        (try! (trigger-alert sensor-id value))
        (ok reading-id)
      )
      (ok reading-id)
    )
  )
)

(define-public (assess-contamination-risk (facility-id uint) (contributing-factors (list 5 uint)))
  (let
    (
      (facility (unwrap! (map-get? facilities { facility-id: facility-id }) ERR-FACILITY-NOT-FOUND))
      (assessment-id (var-get next-assessment-id))
      (base-risk-score u30)
      (factor-impact (fold + contributing-factors u0))
      (total-risk-score (+ base-risk-score (/ factor-impact u5)))
      (risk-level (determine-risk-level total-risk-score))
    )
    (asserts! (get active facility) ERR-FACILITY-NOT-FOUND)
    
    (map-set risk-assessments
      { assessment-id: assessment-id }
      {
        facility-id: facility-id,
        risk-level: risk-level,
        risk-score: total-risk-score,
        contributing-factors: contributing-factors,
        assessment-date: stacks-block-height,
        assessor: tx-sender,
        validity-period: u144 ;; Valid for ~1 day
      }
    )
    
    (var-set next-assessment-id (+ assessment-id u1))
    (ok assessment-id)
  )
)

(define-public (trigger-alert (sensor-id uint) (sensor-value int))
  (let
    (
      (sensor (unwrap! (map-get? sensors { sensor-id: sensor-id }) ERR-SENSOR-NOT-FOUND))
      (facility (unwrap! (map-get? facilities { facility-id: (get facility-id sensor) }) ERR-FACILITY-NOT-FOUND))
      (alert-id (var-get next-alert-id))
      (severity (if (>= (to-uint sensor-value) u90) CRITICAL-RISK HIGH-RISK))
    )
    (map-set contamination-alerts
      { alert-id: alert-id }
      {
        facility-id: (get facility-id sensor),
        sensor-id: sensor-id,
        alert-type: (get sensor-type sensor),
        severity: severity,
        description: "Sensor threshold exceeded - immediate attention required",
        triggered-at: stacks-block-height,
        status: ALERT-ACTIVE,
        acknowledged-by: none,
        resolved-at: none
      }
    )
    
    (var-set next-alert-id (+ alert-id u1))
    (var-set total-alerts (+ (var-get total-alerts) u1))
    (ok alert-id)
  )
)

(define-public (acknowledge-alert (alert-id uint))
  (let
    (
      (alert (unwrap! (map-get? contamination-alerts { alert-id: alert-id }) ERR-ALERT-NOT-FOUND))
    )
    (asserts! (is-eq (get status alert) ALERT-ACTIVE) ERR-ALERT-NOT-FOUND)
    
    (map-set contamination-alerts
      { alert-id: alert-id }
      (merge alert {
        status: ALERT-ACKNOWLEDGED,
        acknowledged-by: (some tx-sender)
      })
    )
    (ok true)
  )
)

(define-public (resolve-alert (alert-id uint))
  (let
    (
      (alert (unwrap! (map-get? contamination-alerts { alert-id: alert-id }) ERR-ALERT-NOT-FOUND))
    )
    (asserts! (is-eq (get status alert) ALERT-ACKNOWLEDGED) ERR-ALERT-NOT-FOUND)
    
    (map-set contamination-alerts
      { alert-id: alert-id }
      (merge alert {
        status: ALERT-RESOLVED,
        resolved-at: (some stacks-block-height)
      })
    )
    (ok true)
  )
)

(define-public (update-risk-thresholds (facility-type uint) (sensor-type uint) (min-safe int) (max-safe int) (warning int) (critical int))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-facility-type facility-type) ERR-INVALID-SENSOR-DATA)
    (asserts! (is-valid-sensor-type sensor-type) ERR-INVALID-SENSOR-DATA)
    
    (map-set risk-thresholds
      { facility-type: facility-type, sensor-type: sensor-type }
      {
        min-safe-value: min-safe,
        max-safe-value: max-safe,
        warning-threshold: warning,
        critical-threshold: critical,
        last-updated: stacks-block-height
      }
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-facility (facility-id uint))
  (map-get? facilities { facility-id: facility-id })
)

(define-read-only (get-sensor (sensor-id uint))
  (map-get? sensors { sensor-id: sensor-id })
)

(define-read-only (get-sensor-reading (sensor-id uint) (reading-id uint))
  (map-get? sensor-data { sensor-id: sensor-id, reading-id: reading-id })
)

(define-read-only (get-risk-assessment (assessment-id uint))
  (map-get? risk-assessments { assessment-id: assessment-id })
)

(define-read-only (get-alert (alert-id uint))
  (map-get? contamination-alerts { alert-id: alert-id })
)

(define-read-only (get-risk-thresholds (facility-type uint) (sensor-type uint))
  (map-get? risk-thresholds { facility-type: facility-type, sensor-type: sensor-type })
)

(define-read-only (get-contamination-incident (incident-id uint))
  (map-get? contamination-history { incident-id: incident-id })
)

(define-read-only (get-total-facilities)
  (var-get total-facilities)
)

(define-read-only (get-total-sensors)
  (var-get total-sensors)
)

(define-read-only (get-total-alerts)
  (var-get total-alerts)
)

(define-read-only (get-contract-info)
  {
    total-facilities: (var-get total-facilities),
    total-sensors: (var-get total-sensors),
    total-alerts: (var-get total-alerts),
    next-facility-id: (var-get next-facility-id),
    contract-owner: CONTRACT-OWNER
  }
)
