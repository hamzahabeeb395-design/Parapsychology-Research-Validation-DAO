;; Consciousness Field Mapper
;; Research into potential consciousness fields and non-local awareness
;; This contract manages field measurements, spatial-temporal correlations, and environmental analysis

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u300))
(define-constant ERR_INVALID_COORDINATES (err u301))
(define-constant ERR_INVALID_MEASUREMENT (err u302))
(define-constant ERR_SENSOR_NOT_FOUND (err u303))
(define-constant ERR_FIELD_NOT_FOUND (err u304))
(define-constant ERR_INSUFFICIENT_DATA (err u305))
(define-constant ERR_CORRELATION_EXISTS (err u306))
(define-constant MAX_SENSORS u1000)
(define-constant MIN_FIELD_STRENGTH u1)
(define-constant MAX_FIELD_STRENGTH u10000)
(define-constant CORRELATION_THRESHOLD u70) ;; 0.7 correlation coefficient * 100
(define-constant TEMPORAL_WINDOW u3600) ;; 1 hour in blocks (assuming 10 min blocks)
(define-constant SPATIAL_RESOLUTION u1000) ;; 1km resolution in meters

;; Data Variables
(define-data-var next-sensor-id uint u1)
(define-data-var next-field-id uint u1)
(define-data-var next-correlation-id uint u1)
(define-data-var total-measurements uint u0)
(define-data-var active-sensors uint u0)
(define-data-var global-field-baseline uint u50) ;; Baseline field strength

;; Data Maps

;; Sensor network registration and status
(define-map consciousness-sensors
  { sensor-id: uint }
  {
    operator: principal,
    latitude: int, ;; Latitude * 1000000 (6 decimal places)
    longitude: int, ;; Longitude * 1000000 (6 decimal places)
    altitude: uint, ;; Altitude in meters
    sensor-type: (string-ascii 30),
    calibration-date: uint,
    sensitivity: uint, ;; Sensitivity rating 1-100
    is-active: bool,
    installation-block: uint,
    last-measurement: uint
  }
)

;; Field strength measurements with temporal data
(define-map field-measurements
  { measurement-id: uint }
  {
    sensor-id: uint,
    field-strength: uint, ;; Field strength * 100
    measurement-timestamp: uint,
    environmental-factors: {
      temperature: int, ;; Temperature * 10 (Celsius)
      humidity: uint, ;; Humidity percentage
      electromagnetic-noise: uint, ;; EM noise level 0-100
      solar-activity: uint, ;; Solar activity index 0-200
      lunar-phase: uint ;; Lunar phase 0-100 (0=new, 50=full)
    },
    quality-score: uint, ;; Measurement quality 0-100
    anomaly-detected: bool,
    raw-data-hash: (buff 32)
  }
)

;; Spatial-temporal correlation analysis
(define-map field-correlations
  { correlation-id: uint }
  {
    primary-sensor: uint,
    secondary-sensor: uint,
    correlation-coefficient: int, ;; Correlation * 1000 (-1000 to 1000)
    temporal-offset: int, ;; Time offset in blocks (+ or -)
    spatial-distance: uint, ;; Distance in meters
    analysis-period-start: uint,
    analysis-period-end: uint,
    significance-level: uint, ;; p-value * 10000
    correlation-type: (string-ascii 20),
    researcher: principal
  }
)

;; Consciousness field mapping regions
(define-map field-regions
  { region-id: uint }
  {
    center-latitude: int,
    center-longitude: int,
    radius: uint, ;; Radius in meters
    average-field-strength: uint,
    peak-field-strength: uint,
    minimum-field-strength: uint,
    total-measurements: uint,
    active-period-start: uint,
    active-period-end: (optional uint),
    region-type: (string-ascii 25), ;; "hotspot", "void", "normal", "fluctuating"
    discovery-block: uint,
    researcher: principal
  }
)

;; Environmental factor correlations
(define-map environmental-correlations
  { env-correlation-id: uint }
  {
    factor-type: (string-ascii 20), ;; "temperature", "humidity", "em-noise", etc.
    correlation-strength: int, ;; Correlation with field strength * 1000
    sample-size: uint,
    confidence-interval-low: int,
    confidence-interval-high: int,
    seasonal-variation: uint, ;; Seasonal variation coefficient * 100
    analysis-method: (string-ascii 20),
    validation-status: (string-ascii 15)
  }
)

;; Anomaly detection and classification
(define-map field-anomalies
  { anomaly-id: uint }
  {
    sensor-id: uint,
    anomaly-type: (string-ascii 25),
    intensity: uint, ;; Anomaly intensity 0-1000
    duration: uint, ;; Duration in blocks
    start-block: uint,
    end-block: (optional uint),
    affected-radius: uint, ;; Estimated affected area in meters
    contributing-factors: (list 10 (string-ascii 20)),
    verification-count: uint,
    is-verified: bool
  }
)

;; Public Functions

;; Register a new consciousness field sensor
(define-public (register-sensor
  (latitude int)
  (longitude int)
  (altitude uint)
  (sensor-type (string-ascii 30))
  (sensitivity uint)
)
  (let (
    (sensor-id (var-get next-sensor-id))
  )
    (asserts! (and (>= latitude -90000000) (<= latitude 90000000)) ERR_INVALID_COORDINATES) ;; Valid latitude
    (asserts! (and (>= longitude -180000000) (<= longitude 180000000)) ERR_INVALID_COORDINATES) ;; Valid longitude
    (asserts! (and (>= sensitivity u1) (<= sensitivity u100)) ERR_INVALID_MEASUREMENT)
    (asserts! (< (var-get active-sensors) MAX_SENSORS) ERR_UNAUTHORIZED)
    
    (map-set consciousness-sensors
      { sensor-id: sensor-id }
      {
        operator: tx-sender,
        latitude: latitude,
        longitude: longitude,
        altitude: altitude,
        sensor-type: sensor-type,
        calibration-date: stacks-block-height,
        sensitivity: sensitivity,
        is-active: true,
        installation-block: stacks-block-height,
        last-measurement: u0
      }
    )
    
    (var-set next-sensor-id (+ sensor-id u1))
    (var-set active-sensors (+ (var-get active-sensors) u1))
    
    (ok sensor-id)
  )
)

;; Submit field strength measurement
(define-public (submit-field-measurement
  (sensor-id uint)
  (field-strength uint)
  (temperature int)
  (humidity uint)
  (em-noise uint)
  (solar-activity uint)
  (lunar-phase uint)
  (raw-data-hash (buff 32))
)
  (let (
    (sensor (unwrap! (map-get? consciousness-sensors { sensor-id: sensor-id }) ERR_SENSOR_NOT_FOUND))
    (measurement-id (var-get total-measurements))
  )
    (asserts! (is-eq (get operator sensor) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (get is-active sensor) ERR_UNAUTHORIZED)
    (asserts! (and (>= field-strength MIN_FIELD_STRENGTH) (<= field-strength MAX_FIELD_STRENGTH)) ERR_INVALID_MEASUREMENT)
    (asserts! (and (<= humidity u100) (<= em-noise u100) (<= solar-activity u200) (<= lunar-phase u100)) ERR_INVALID_MEASUREMENT)
    
    ;; Calculate quality score based on environmental factors
    (let (
      (quality (calculate-measurement-quality em-noise solar-activity))
      (anomaly-flag (detect-field-anomaly field-strength (var-get global-field-baseline)))
    )
      
      (map-set field-measurements
        { measurement-id: measurement-id }
        {
          sensor-id: sensor-id,
          field-strength: field-strength,
          measurement-timestamp: stacks-block-height,
          environmental-factors: {
            temperature: temperature,
            humidity: humidity,
            electromagnetic-noise: em-noise,
            solar-activity: solar-activity,
            lunar-phase: lunar-phase
          },
          quality-score: quality,
          anomaly-detected: anomaly-flag,
          raw-data-hash: raw-data-hash
        }
      )
      
      ;; Update sensor last measurement
      (map-set consciousness-sensors
        { sensor-id: sensor-id }
        (merge sensor { last-measurement: stacks-block-height })
      )
      
      ;; Update global statistics
      (var-set total-measurements (+ measurement-id u1))
      
      ;; Update global baseline if significant deviation
      (if (and anomaly-flag (> field-strength (* (var-get global-field-baseline) u2)))
        (var-set global-field-baseline (/ (+ (var-get global-field-baseline) field-strength) u2))
        false
      )
      
      (ok { measurement-id: measurement-id, quality-score: quality, anomaly-detected: anomaly-flag })
    )
  )
)

;; Analyze spatial-temporal correlations between sensors
(define-public (analyze-field-correlation
  (primary-sensor-id uint)
  (secondary-sensor-id uint)
  (analysis-period uint)
)
  (let (
    (primary-sensor (unwrap! (map-get? consciousness-sensors { sensor-id: primary-sensor-id }) ERR_SENSOR_NOT_FOUND))
    (secondary-sensor (unwrap! (map-get? consciousness-sensors { sensor-id: secondary-sensor-id }) ERR_SENSOR_NOT_FOUND))
    (correlation-id (var-get next-correlation-id))
  )
    (asserts! (not (is-eq primary-sensor-id secondary-sensor-id)) ERR_INVALID_MEASUREMENT)
    (asserts! (> analysis-period u0) ERR_INVALID_MEASUREMENT)
    
    (let (
      (spatial-distance (calculate-distance primary-sensor secondary-sensor))
      (correlation-coeff (calculate-correlation primary-sensor-id secondary-sensor-id analysis-period))
      (temporal-offset (calculate-temporal-offset primary-sensor-id secondary-sensor-id analysis-period))
      (significance (calculate-correlation-significance correlation-coeff analysis-period))
    )
      
      (map-set field-correlations
        { correlation-id: correlation-id }
        {
          primary-sensor: primary-sensor-id,
          secondary-sensor: secondary-sensor-id,
          correlation-coefficient: correlation-coeff,
          temporal-offset: temporal-offset,
          spatial-distance: spatial-distance,
          analysis-period-start: (- stacks-block-height analysis-period),
          analysis-period-end: stacks-block-height,
          significance-level: significance,
          correlation-type: (classify-correlation-type correlation-coeff temporal-offset),
          researcher: tx-sender
        }
      )
      
      (var-set next-correlation-id (+ correlation-id u1))
      
      (ok {
        correlation-id: correlation-id,
        correlation-coefficient: correlation-coeff,
        spatial-distance: spatial-distance,
        significance: significance
      })
    )
  )
)

;; Map consciousness field regions
(define-public (map-field-region
  (center-lat int)
  (center-lon int)
  (radius uint)
  (region-type (string-ascii 25))
)
  (let (
    (region-id (var-get next-field-id))
  )
    (asserts! (and (>= center-lat -90000000) (<= center-lat 90000000)) ERR_INVALID_COORDINATES)
    (asserts! (and (>= center-lon -180000000) (<= center-lon 180000000)) ERR_INVALID_COORDINATES)
    (asserts! (and (> radius u0) (<= radius u100000)) ERR_INVALID_MEASUREMENT) ;; Max 100km radius
    
    (let (
      (region-stats (calculate-region-statistics center-lat center-lon radius))
    )
      
      (map-set field-regions
        { region-id: region-id }
        {
          center-latitude: center-lat,
          center-longitude: center-lon,
          radius: radius,
          average-field-strength: (get average region-stats),
          peak-field-strength: (get peak region-stats),
          minimum-field-strength: (get minimum region-stats),
          total-measurements: (get count region-stats),
          active-period-start: stacks-block-height,
          active-period-end: none,
          region-type: region-type,
          discovery-block: stacks-block-height,
          researcher: tx-sender
        }
      )
      
      (var-set next-field-id (+ region-id u1))
      (ok region-id)
    )
  )
)

;; Report field anomaly
(define-public (report-anomaly
  (sensor-id uint)
  (anomaly-type (string-ascii 25))
  (intensity uint)
  (estimated-radius uint)
  (contributing-factors (list 10 (string-ascii 20)))
)
  (let (
    (sensor (unwrap! (map-get? consciousness-sensors { sensor-id: sensor-id }) ERR_SENSOR_NOT_FOUND))
    (anomaly-id (var-get next-field-id))
  )
    (asserts! (and (> intensity u0) (<= intensity u1000)) ERR_INVALID_MEASUREMENT)
    (asserts! (<= estimated-radius u50000) ERR_INVALID_MEASUREMENT) ;; Max 50km radius
    
    (map-set field-anomalies
      { anomaly-id: anomaly-id }
      {
        sensor-id: sensor-id,
        anomaly-type: anomaly-type,
        intensity: intensity,
        duration: u1, ;; Initial duration
        start-block: stacks-block-height,
        end-block: none,
        affected-radius: estimated-radius,
        contributing-factors: contributing-factors,
        verification-count: u0,
        is-verified: false
      }
    )
    
    (var-set next-field-id (+ anomaly-id u1))
    (ok anomaly-id)
  )
)

;; Verify anomaly report
(define-public (verify-anomaly (anomaly-id uint))
  (let (
    (anomaly (unwrap! (map-get? field-anomalies { anomaly-id: anomaly-id }) ERR_FIELD_NOT_FOUND))
  )
    (map-set field-anomalies
      { anomaly-id: anomaly-id }
      (merge anomaly {
        verification-count: (+ (get verification-count anomaly) u1),
        is-verified: (>= (+ (get verification-count anomaly) u1) u3) ;; Require 3 verifications
      })
    )
    
    (ok (>= (+ (get verification-count anomaly) u1) u3))
  )
)

;; Read Only Functions

;; Get sensor information
(define-read-only (get-sensor (sensor-id uint))
  (map-get? consciousness-sensors { sensor-id: sensor-id })
)

;; Get field measurement
(define-read-only (get-field-measurement (measurement-id uint))
  (map-get? field-measurements { measurement-id: measurement-id })
)

;; Get correlation analysis
(define-read-only (get-field-correlation (correlation-id uint))
  (map-get? field-correlations { correlation-id: correlation-id })
)

;; Get field region mapping
(define-read-only (get-field-region (region-id uint))
  (map-get? field-regions { region-id: region-id })
)

;; Get anomaly report
(define-read-only (get-field-anomaly (anomaly-id uint))
  (map-get? field-anomalies { anomaly-id: anomaly-id })
)

;; Get network statistics
(define-read-only (get-network-stats)
  {
    total-sensors: (var-get next-sensor-id),
    active-sensors: (var-get active-sensors),
    total-measurements: (var-get total-measurements),
    global-baseline: (var-get global-field-baseline),
    total-correlations: (var-get next-correlation-id),
    total-regions: (var-get next-field-id)
  }
)

;; Private Functions

;; Calculate distance between two sensors
(define-private (calculate-distance (sensor1 (tuple (operator principal) (latitude int) (longitude int) (altitude uint) (sensor-type (string-ascii 30)) (calibration-date uint) (sensitivity uint) (is-active bool) (installation-block uint) (last-measurement uint))) (sensor2 (tuple (operator principal) (latitude int) (longitude int) (altitude uint) (sensor-type (string-ascii 30)) (calibration-date uint) (sensitivity uint) (is-active bool) (installation-block uint) (last-measurement uint))))
  ;; Simplified distance calculation using Pythagorean theorem
  ;; In reality would use haversine formula for accurate geodesic distance
  (let (
    (lat-diff (- (get latitude sensor1) (get latitude sensor2)))
    (lon-diff (- (get longitude sensor1) (get longitude sensor2)))
    (lat-diff-abs (if (< lat-diff 0) (* lat-diff -1) lat-diff))
    (lon-diff-abs (if (< lon-diff 0) (* lon-diff -1) lon-diff))
  )
    ;; Approximate distance in meters (simplified)
    (/ (+ (* (to-uint lat-diff-abs) u111) (* (to-uint lon-diff-abs) u85)) u1000) ;; Rough conversion
  )
)

;; Calculate correlation coefficient between two sensors
(define-private (calculate-correlation (sensor1-id uint) (sensor2-id uint) (period uint))
  ;; Simplified correlation calculation
  ;; In practice would analyze actual measurement data over the period
  ;; Returns correlation coefficient * 1000
  (let (
    (distance (var-get next-sensor-id)) ;; Placeholder for actual distance calc
  )
    ;; Inverse relationship with distance (closer sensors more correlated)
    (if (< distance u1000)
      (to-int (- u1000 distance)) ;; High correlation for close sensors
      (if (< distance u10000)
        0 ;; Medium correlation
        -100 ;; Low/negative correlation for distant sensors
      )
    )
  )
)

;; Calculate temporal offset for correlation
(define-private (calculate-temporal-offset (sensor1-id uint) (sensor2-id uint) (period uint))
  ;; Simplified temporal offset calculation
  ;; Returns offset in blocks (positive means sensor2 leads sensor1)
  (if (< sensor1-id sensor2-id)
    2 ;; 2 block lead
    -1 ;; 1 block lag
  )
)

;; Calculate correlation significance
(define-private (calculate-correlation-significance (correlation int) (sample-size uint))
  ;; Simplified significance calculation
  ;; Returns p-value * 10000
  (let (
    (abs-corr (if (< correlation 0) (* correlation -1) correlation))
  )
    (if (> abs-corr 700) ;; |r| > 0.7
      u50 ;; p < 0.005
      (if (> abs-corr 500) ;; |r| > 0.5
        u200 ;; p < 0.02
        u500 ;; p >= 0.05
      )
    )
  )
)

;; Classify correlation type
(define-private (classify-correlation-type (correlation int) (temporal-offset int))
  (if (> correlation 700)
    (if (is-eq temporal-offset 0)
      "synchronous"
      "leading"
    )
    (if (> correlation 300)
      "moderate"
      (if (< correlation -300)
        "inverse"
        "weak"
      )
    )
  )
)

;; Calculate measurement quality score
(define-private (calculate-measurement-quality (em-noise uint) (solar-activity uint))
  ;; Quality decreases with higher noise and solar activity
  (let (
    (noise-penalty (/ em-noise u2))
    (solar-penalty (/ solar-activity u4))
    (base-quality u100)
  )
    (let (
      (adjusted-quality (- base-quality (+ noise-penalty solar-penalty)))
    )
      (if (< adjusted-quality u10) u10 adjusted-quality)
    )
  )
)

;; Detect field anomaly
(define-private (detect-field-anomaly (field-strength uint) (baseline uint))
  ;; Anomaly if field strength deviates significantly from baseline
  (let (
    (deviation (if (> field-strength baseline)
                   (- field-strength baseline)
                   (- baseline field-strength)))
    (threshold (/ baseline u2)) ;; 50% deviation threshold
  )
    (> deviation threshold)
  )
)

;; Calculate region statistics
(define-private (calculate-region-statistics (center-lat int) (center-lon int) (radius uint))
  ;; Simplified region analysis - would query actual measurements in practice
  {
    average: (var-get global-field-baseline),
    peak: (* (var-get global-field-baseline) u2),
    minimum: (/ (var-get global-field-baseline) u2),
    count: u10
  }
)

