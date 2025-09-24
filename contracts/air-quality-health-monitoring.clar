;; Air Quality Health Monitoring Contract
;; Particulate matter sensors and health data correlation during dust storm events

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u3001))
(define-constant ERR_INVALID_DATA (err u3002))
(define-constant ERR_STATION_NOT_FOUND (err u3003))
(define-constant ERR_DUPLICATE_READING (err u3004))
(define-constant ERR_PATIENT_NOT_FOUND (err u3005))
(define-constant MAX_PM25_READING u500) ;; Maximum PM2.5 reading ug/m3
(define-constant MAX_PM10_READING u1000) ;; Maximum PM10 reading ug/m3
(define-constant CRITICAL_PM25_THRESHOLD u150) ;; Critical PM2.5 level
(define-constant CRITICAL_PM10_THRESHOLD u250) ;; Critical PM10 level

;; Data Variables
(define-data-var next-station-id uint u1)
(define-data-var next-reading-id uint u1)
(define-data-var next-patient-id uint u1)
(define-data-var next-alert-id uint u1)
(define-data-var total-active-stations uint u0)
(define-data-var total-health-alerts uint u0)

;; Data Structures
(define-map air-quality-stations
    { station-id: uint }
    {
        location: { latitude: int, longitude: int },
        station-type: (string-ascii 20), ;; "government", "community", "hospital", "school"
        equipment: (list 5 (string-ascii 15)), ;; Types of sensors
        owner: principal,
        installation-date: uint,
        calibration-date: uint,
        operational-status: (string-ascii 10), ;; "active", "maintenance", "offline"
        data-quality: uint ;; Quality score 0-100
    }
)

(define-map air-quality-readings
    { reading-id: uint }
    {
        station-id: uint,
        timestamp: uint,
        pm25-level: uint, ;; PM2.5 in ug/m3
        pm10-level: uint, ;; PM10 in ug/m3
        aqi-score: uint, ;; Air Quality Index 0-500
        temperature: uint, ;; Temperature in Celsius (offset by 100)
        humidity: uint, ;; Relative humidity percentage
        wind-speed: uint, ;; Wind speed in km/h
        wind-direction: uint, ;; Wind direction in degrees
        visibility: uint, ;; Visibility in meters
        atmospheric-pressure: uint, ;; Pressure in hPa
        recorded-by: principal,
        validated: bool
    }
)

(define-map health-records
    { patient-id: uint }
    {
        age-group: (string-ascii 10), ;; "child", "adult", "elderly"
        condition: (string-ascii 20), ;; "healthy", "asthma", "copd", "heart-disease"
        location: { latitude: int, longitude: int },
        consent-provided: bool,
        registered-date: uint,
        last-updated: uint
    }
)

(define-map health-incidents
    { incident-id: uint }
    {
        patient-id: uint,
        incident-date: uint,
        incident-type: (string-ascii 20), ;; "respiratory", "cardiovascular", "emergency"
        severity: (string-ascii 10), ;; "mild", "moderate", "severe", "critical"
        symptoms: (list 5 (string-ascii 20)), ;; List of symptoms
        exposure-duration: uint, ;; Hours of dust exposure
        pm25-exposure: uint, ;; Average PM2.5 during exposure
        pm10-exposure: uint, ;; Average PM10 during exposure
        medical-intervention: bool, ;; Required medical care
        reported-by: principal
    }
)

(define-map health-alerts
    { alert-id: uint }
    {
        location: { latitude: int, longitude: int },
        alert-type: (string-ascii 15), ;; "warning", "emergency", "evacuation"
        affected-population: uint, ;; Estimated affected people
        risk-level: uint, ;; Risk level 1-10
        pm25-level: uint, ;; Current PM2.5 level
        pm10-level: uint, ;; Current PM10 level
        recommended-actions: (list 3 (string-ascii 30)),
        issued-date: uint,
        expiry-date: uint,
        issuer: principal,
        active: bool
    }
)

(define-map correlation-studies
    { study-id: uint }
    {
        title: (string-ascii 50),
        researcher: principal,
        start-date: uint,
        end-date: uint,
        sample-size: uint,
        correlation-coefficient: uint, ;; Correlation * 100 (e.g., 75 = 0.75)
        findings: (string-ascii 100),
        peer-reviewed: bool
    }
)

(define-map station-permissions
    { station-id: uint, user: principal }
    { permission-level: (string-ascii 10), granted-date: uint } ;; "read", "write", "admin"
)

;; Private Functions
(define-private (calculate-aqi (pm25 uint) (pm10 uint))
    (let (
        (pm25-aqi (if (>= pm25 u250) u300
                  (if (>= pm25 u150) u200
                  (if (>= pm25 u55) u150
                  (if (>= pm25 u35) u100
                  (if (>= pm25 u12) u50 u25))))))
        (pm10-aqi (if (>= pm10 u425) u300
                  (if (>= pm10 u250) u200
                  (if (>= pm10 u150) u150
                  (if (>= pm10 u100) u100
                  (if (>= pm10 u50) u50 u25))))))
    )
    (if (> pm25-aqi pm10-aqi) pm25-aqi pm10-aqi)
    )
)

(define-private (assess-health-risk (pm25 uint) (pm10 uint) (age-group (string-ascii 10)) (condition (string-ascii 20)))
    (let (
        (base-risk (calculate-aqi pm25 pm10))
        (age-multiplier (if (is-eq age-group "elderly") u130
                       (if (is-eq age-group "child") u120 u100)))
        (condition-multiplier (if (is-eq condition "asthma") u150
                             (if (is-eq condition "copd") u140
                             (if (is-eq condition "heart-disease") u130 u100))))
        (adjusted-risk (/ (* base-risk age-multiplier condition-multiplier) u10000))
    )
    (if (> adjusted-risk u500) u500 adjusted-risk)
    )
)

(define-private (is-authorized-for-station (station-id uint) (user principal))
    (let ((station-data (unwrap! (map-get? air-quality-stations { station-id: station-id }) false)))
        (or 
            (is-eq (get owner station-data) user)
            (is-eq CONTRACT_OWNER user)
            (is-some (map-get? station-permissions { station-id: station-id, user: user }))
        )
    )
)

(define-private (should-generate-alert (pm25 uint) (pm10 uint) (population uint))
    (or 
        (>= pm25 CRITICAL_PM25_THRESHOLD)
        (>= pm10 CRITICAL_PM10_THRESHOLD)
        (and (>= pm25 u75) (> population u1000))
    )
)

;; Public Functions

;; Register new air quality monitoring station
(define-public (register-station
    (location-lat int)
    (location-lon int)
    (station-type (string-ascii 20))
    (equipment (list 5 (string-ascii 15)))
)
    (let ((station-id (var-get next-station-id)))
    (asserts! (> (len equipment) u0) ERR_INVALID_DATA)
    
    (map-set air-quality-stations
        { station-id: station-id }
        {
            location: { latitude: location-lat, longitude: location-lon },
            station-type: station-type,
            equipment: equipment,
            owner: tx-sender,
            installation-date: stacks-block-height,
            calibration-date: stacks-block-height,
            operational-status: "active",
            data-quality: u85
        }
    )
    
    (var-set next-station-id (+ station-id u1))
    (var-set total-active-stations (+ (var-get total-active-stations) u1))
    (ok station-id)
    )
)

;; Submit air quality reading
(define-public (submit-air-quality-reading
    (station-id uint)
    (pm25-level uint)
    (pm10-level uint)
    (temperature uint)
    (humidity uint)
    (wind-speed uint)
    (wind-direction uint)
    (visibility uint)
    (atmospheric-pressure uint)
)
    (let (
        (reading-id (var-get next-reading-id))
        (aqi (calculate-aqi pm25-level pm10-level))
        (station-data (unwrap! (map-get? air-quality-stations { station-id: station-id }) ERR_STATION_NOT_FOUND))
    )
    (asserts! (is-authorized-for-station station-id tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (<= pm25-level MAX_PM25_READING) ERR_INVALID_DATA)
    (asserts! (<= pm10-level MAX_PM10_READING) ERR_INVALID_DATA)
    (asserts! (<= humidity u100) ERR_INVALID_DATA)
    (asserts! (<= wind-direction u360) ERR_INVALID_DATA)
    
    (map-set air-quality-readings
        { reading-id: reading-id }
        {
            station-id: station-id,
            timestamp: stacks-block-height,
            pm25-level: pm25-level,
            pm10-level: pm10-level,
            aqi-score: aqi,
            temperature: temperature,
            humidity: humidity,
            wind-speed: wind-speed,
            wind-direction: wind-direction,
            visibility: visibility,
            atmospheric-pressure: atmospheric-pressure,
            recorded-by: tx-sender,
            validated: (>= (get data-quality station-data) u80)
        }
    )
    
    (var-set next-reading-id (+ reading-id u1))
    
    ;; Check if health alert should be generated
    (if (should-generate-alert pm25-level pm10-level u5000)
        (begin
            (try! (generate-health-alert 
                (get location station-data)
                pm25-level
                pm10-level
                u5000
            ))
            (ok true)
        )
        (ok true)
    )
    
    (ok reading-id)
    )
)

;; Register anonymous health record (privacy-preserving)
(define-public (register-health-record
    (age-group (string-ascii 10))
    (condition (string-ascii 20))
    (location-lat int)
    (location-lon int)
)
    (let ((patient-id (var-get next-patient-id)))
    (asserts! (or (is-eq age-group "child") (is-eq age-group "adult") (is-eq age-group "elderly")) ERR_INVALID_DATA)
    
    (map-set health-records
        { patient-id: patient-id }
        {
            age-group: age-group,
            condition: condition,
            location: { latitude: location-lat, longitude: location-lon },
            consent-provided: true,
            registered-date: stacks-block-height,
            last-updated: stacks-block-height
        }
    )
    
    (var-set next-patient-id (+ patient-id u1))
    (ok patient-id)
    )
)

;; Report health incident
(define-public (report-health-incident
    (patient-id uint)
    (incident-type (string-ascii 20))
    (severity (string-ascii 10))
    (symptoms (list 5 (string-ascii 20)))
    (exposure-duration uint)
    (pm25-exposure uint)
    (pm10-exposure uint)
    (medical-intervention bool)
)
    (let ((incident-id (var-get next-reading-id)))
    (asserts! (is-some (map-get? health-records { patient-id: patient-id })) ERR_PATIENT_NOT_FOUND)
    (asserts! (> (len symptoms) u0) ERR_INVALID_DATA)
    (asserts! (<= pm25-exposure MAX_PM25_READING) ERR_INVALID_DATA)
    (asserts! (<= pm10-exposure MAX_PM10_READING) ERR_INVALID_DATA)
    
    (map-set health-incidents
        { incident-id: incident-id }
        {
            patient-id: patient-id,
            incident-date: block-height,
            incident-type: incident-type,
            severity: severity,
            symptoms: symptoms,
            exposure-duration: exposure-duration,
            pm25-exposure: pm25-exposure,
            pm10-exposure: pm10-exposure,
            medical-intervention: medical-intervention,
            reported-by: tx-sender
        }
    )
    
    (ok incident-id)
    )
)

;; Generate health alert
(define-public (generate-health-alert
    (location { latitude: int, longitude: int })
    (pm25-level uint)
    (pm10-level uint)
    (affected-population uint)
)
    (let (
        (alert-id (var-get next-alert-id))
        (risk-level (/ (calculate-aqi pm25-level pm10-level) u50)) ;; Convert AQI to 1-10 scale
        (alert-type (if (>= risk-level u8) "emergency"
                   (if (>= risk-level u6) "warning" "advisory")))
    )
    (asserts! (or (is-eq tx-sender CONTRACT_OWNER) 
                  (>= pm25-level u75)) ERR_NOT_AUTHORIZED)
    
    (map-set health-alerts
        { alert-id: alert-id }
        {
            location: location,
            alert-type: alert-type,
            affected-population: affected-population,
            risk-level: risk-level,
            pm25-level: pm25-level,
            pm10-level: pm10-level,
            recommended-actions: (list "stay-indoors" "wear-n95-mask" "avoid-exercise"),
            issued-date: stacks-block-height,
            expiry-date: (+ stacks-block-height u144), ;; ~24 hours
            issuer: tx-sender,
            active: true
        }
    )
    
    (var-set next-alert-id (+ alert-id u1))
    (var-set total-health-alerts (+ (var-get total-health-alerts) u1))
    (ok alert-id)
    )
)

;; Create correlation study
(define-public (create-correlation-study
    (title (string-ascii 50))
    (sample-size uint)
    (correlation-coefficient uint)
    (findings (string-ascii 100))
)
    (let ((study-id (var-get next-reading-id)))
    (asserts! (> sample-size u0) ERR_INVALID_DATA)
    (asserts! (<= correlation-coefficient u100) ERR_INVALID_DATA)
    
    (map-set correlation-studies
        { study-id: study-id }
        {
            title: title,
            researcher: tx-sender,
            start-date: stacks-block-height,
            end-date: (+ stacks-block-height u1000), ;; Default study duration
            sample-size: sample-size,
            correlation-coefficient: correlation-coefficient,
            findings: findings,
            peer-reviewed: false
        }
    )
    
    (ok study-id)
    )
)

;; Grant station permissions
(define-public (grant-station-permission (station-id uint) (user principal) (permission-level (string-ascii 10)))
    (let ((station-data (unwrap! (map-get? air-quality-stations { station-id: station-id }) ERR_STATION_NOT_FOUND)))
    (asserts! (is-eq (get owner station-data) tx-sender) ERR_NOT_AUTHORIZED)
    
    (map-set station-permissions
        { station-id: station-id, user: user }
        { permission-level: permission-level, granted-date: stacks-block-height }
    )
    
    (ok true)
    )
)

;; Read-only functions

(define-read-only (get-station-info (station-id uint))
    (map-get? air-quality-stations { station-id: station-id })
)

(define-read-only (get-air-quality-reading (reading-id uint))
    (map-get? air-quality-readings { reading-id: reading-id })
)

(define-read-only (get-health-record (patient-id uint))
    (map-get? health-records { patient-id: patient-id })
)

(define-read-only (get-health-incident (incident-id uint))
    (map-get? health-incidents { incident-id: incident-id })
)

(define-read-only (get-health-alert (alert-id uint))
    (map-get? health-alerts { alert-id: alert-id })
)

(define-read-only (get-correlation-study (study-id uint))
    (map-get? correlation-studies { study-id: study-id })
)

(define-read-only (get-system-stats)
    {
        total-stations: (var-get next-station-id),
        active-stations: (var-get total-active-stations),
        total-readings: (var-get next-reading-id),
        total-patients: (var-get next-patient-id),
        total-alerts: (var-get total-health-alerts)
    }
)

(define-read-only (calculate-health-risk-for-patient (patient-id uint) (pm25 uint) (pm10 uint))
    (let (
        (patient-data (unwrap! (map-get? health-records { patient-id: patient-id }) (err "Patient not found")))
        (age-group (get age-group patient-data))
        (condition (get condition patient-data))
    )
    (ok (assess-health-risk pm25 pm10 age-group condition))
    )
)

(define-read-only (is-station-authorized (station-id uint) (user principal))
    (is-authorized-for-station station-id user)
)

;; title: air-quality-health-monitoring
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

