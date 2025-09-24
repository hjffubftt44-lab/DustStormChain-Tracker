;; Dust Plume Surveillance Contract
;; Satellite imagery and LIDAR tracking of dust storm formation, movement, and particle concentration

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u1001))
(define-constant ERR_INVALID_DATA (err u1002))
(define-constant ERR_SENSOR_NOT_FOUND (err u1003))
(define-constant ERR_DUPLICATE_REPORT (err u1004))
(define-constant MAX_PARTICLE_CONCENTRATION u10000) ;; Maximum PM concentration in ug/m3
(define-constant MIN_CONFIDENCE_SCORE u70) ;; Minimum confidence score for data validation

;; Data Variables
(define-data-var next-sensor-id uint u1)
(define-data-var next-report-id uint u1)
(define-data-var total-active-sensors uint u0)
(define-data-var system-status bool true)

;; Data Structures
(define-map dust-sensors
    { sensor-id: uint }
    {
        location: { latitude: int, longitude: int },
        sensor-type: (string-ascii 20), ;; "satellite", "lidar", "ground"
        owner: principal,
        status: (string-ascii 10), ;; "active", "inactive", "maintenance"
        installation-date: uint,
        last-calibration: uint,
        accuracy-rating: uint
    }
)

(define-map dust-storm-reports
    { report-id: uint }
    {
        sensor-id: uint,
        timestamp: uint,
        particle-concentration: uint, ;; PM2.5/PM10 in ug/m3
        wind-speed: uint, ;; km/h
        wind-direction: uint, ;; degrees 0-360
        visibility: uint, ;; meters
        storm-intensity: (string-ascii 10), ;; "low", "moderate", "high", "severe"
        affected-area: uint, ;; square kilometers
        confidence-score: uint, ;; 0-100
        validated: bool,
        reporter: principal
    }
)

(define-map storm-trajectories
    { trajectory-id: uint }
    {
        storm-id: uint,
        predicted-path: (list 10 { lat: int, lon: int, timestamp: uint }),
        prediction-accuracy: uint,
        created-at: uint,
        predictor: principal
    }
)

(define-map sensor-authorizations
    { sensor-id: uint, authorized-by: principal }
    { authorized: bool, authorization-date: uint }
)

(define-map validation-votes
    { report-id: uint, validator: principal }
    { vote: bool, timestamp: uint, weight: uint }
)

;; Private Functions
(define-private (is-authorized-sensor (sensor-id uint) (user principal))
    (let ((sensor-data (unwrap! (map-get? dust-sensors { sensor-id: sensor-id }) false)))
        (or 
            (is-eq (get owner sensor-data) user)
            (is-eq CONTRACT_OWNER user)
            (default-to false (get authorized (map-get? sensor-authorizations { sensor-id: sensor-id, authorized-by: user })))
        )
    )
)

(define-private (calculate-storm-severity (concentration uint) (wind-speed uint) (visibility uint))
    (let (
        (concentration-score (if (>= concentration u150) u4
                            (if (>= concentration u75) u3
                            (if (>= concentration u35) u2 u1))))
        (wind-score (if (>= wind-speed u60) u4
                   (if (>= wind-speed u40) u3
                   (if (>= wind-speed u25) u2 u1))))
        (visibility-score (if (<= visibility u1000) u4
                         (if (<= visibility u5000) u3
                         (if (<= visibility u10000) u2 u1))))
        (total-score (+ concentration-score wind-score visibility-score))
    )
    (if (>= total-score u10) "severe"
    (if (>= total-score u8) "high"
    (if (>= total-score u6) "moderate" "low")))
    )
)

(define-private (validate-sensor-data (concentration uint) (wind-speed uint) (visibility uint) (confidence uint))
    (and 
        (<= concentration MAX_PARTICLE_CONCENTRATION)
        (<= wind-speed u200) ;; Max wind speed 200 km/h
        (<= visibility u50000) ;; Max visibility 50km
        (>= confidence MIN_CONFIDENCE_SCORE)
        (<= confidence u100)
    )
)

;; Public Functions

;; Register a new dust monitoring sensor
(define-public (register-sensor (location-lat int) (location-lon int) (sensor-type (string-ascii 20)))
    (let (
        (sensor-id (var-get next-sensor-id))
        (current-block-height stacks-block-height)
    )
    (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-eq sensor-type "ground")) ERR_NOT_AUTHORIZED)
    (asserts! (or (is-eq sensor-type "satellite") (is-eq sensor-type "lidar") (is-eq sensor-type "ground")) ERR_INVALID_DATA)
    
    (map-set dust-sensors
        { sensor-id: sensor-id }
        {
            location: { latitude: location-lat, longitude: location-lon },
            sensor-type: sensor-type,
            owner: tx-sender,
            status: "active",
            installation-date: current-block-height,
            last-calibration: current-block-height,
            accuracy-rating: u85
        }
    )
    
    (var-set next-sensor-id (+ sensor-id u1))
    (var-set total-active-sensors (+ (var-get total-active-sensors) u1))
    (ok sensor-id)
    )
)

;; Submit dust storm monitoring report
(define-public (submit-dust-report 
    (sensor-id uint) 
    (particle-concentration uint) 
    (wind-speed uint) 
    (wind-direction uint) 
    (visibility uint)
    (affected-area uint)
    (confidence-score uint)
)
    (let (
        (report-id (var-get next-report-id))
        (current-time stacks-block-height)
        (storm-intensity (calculate-storm-severity particle-concentration wind-speed visibility))
    )
    (asserts! (is-some (map-get? dust-sensors { sensor-id: sensor-id })) ERR_SENSOR_NOT_FOUND)
    (asserts! (is-authorized-sensor sensor-id tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (validate-sensor-data particle-concentration wind-speed visibility confidence-score) ERR_INVALID_DATA)
    (asserts! (<= wind-direction u360) ERR_INVALID_DATA)
    
    (map-set dust-storm-reports
        { report-id: report-id }
        {
            sensor-id: sensor-id,
            timestamp: current-time,
            particle-concentration: particle-concentration,
            wind-speed: wind-speed,
            wind-direction: wind-direction,
            visibility: visibility,
            storm-intensity: storm-intensity,
            affected-area: affected-area,
            confidence-score: confidence-score,
            validated: (>= confidence-score u90),
            reporter: tx-sender
        }
    )
    
    (var-set next-report-id (+ report-id u1))
    (ok report-id)
    )
)

;; Validate a dust storm report through community consensus
(define-public (validate-report (report-id uint) (vote bool) (validator-weight uint))
    (let ((report-data (unwrap! (map-get? dust-storm-reports { report-id: report-id }) ERR_INVALID_DATA)))
    (asserts! (is-some (map-get? dust-sensors { sensor-id: (get sensor-id report-data) })) ERR_SENSOR_NOT_FOUND)
    (asserts! (is-none (map-get? validation-votes { report-id: report-id, validator: tx-sender })) ERR_DUPLICATE_REPORT)
    (asserts! (<= validator-weight u100) ERR_INVALID_DATA)
    
    (map-set validation-votes
        { report-id: report-id, validator: tx-sender }
        { vote: vote, timestamp: stacks-block-height, weight: validator-weight }
    )
    
    (ok true)
    )
)

;; Create storm trajectory prediction
(define-public (create-trajectory-prediction 
    (storm-id uint) 
    (predicted-path (list 10 { lat: int, lon: int, timestamp: uint }))
    (prediction-accuracy uint)
)
    (let ((trajectory-id (var-get next-report-id)))
    (asserts! (is-some (map-get? dust-storm-reports { report-id: storm-id })) ERR_INVALID_DATA)
    (asserts! (<= prediction-accuracy u100) ERR_INVALID_DATA)
    (asserts! (> (len predicted-path) u0) ERR_INVALID_DATA)
    
    (map-set storm-trajectories
        { trajectory-id: trajectory-id }
        {
            storm-id: storm-id,
            predicted-path: predicted-path,
            prediction-accuracy: prediction-accuracy,
            created-at: stacks-block-height,
            predictor: tx-sender
        }
    )
    
    (ok trajectory-id)
    )
)

;; Authorize sensor operator
(define-public (authorize-sensor-operator (sensor-id uint) (operator principal))
    (let ((sensor-data (unwrap! (map-get? dust-sensors { sensor-id: sensor-id }) ERR_SENSOR_NOT_FOUND)))
    (asserts! (or (is-eq (get owner sensor-data) tx-sender) (is-eq CONTRACT_OWNER tx-sender)) ERR_NOT_AUTHORIZED)
    
    (map-set sensor-authorizations
        { sensor-id: sensor-id, authorized-by: operator }
        { authorized: true, authorization-date: stacks-block-height }
    )
    
    (ok true)
    )
)

;; Update sensor status
(define-public (update-sensor-status (sensor-id uint) (new-status (string-ascii 10)))
    (let ((sensor-data (unwrap! (map-get? dust-sensors { sensor-id: sensor-id }) ERR_SENSOR_NOT_FOUND)))
    (asserts! (is-authorized-sensor sensor-id tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (or (is-eq new-status "active") (is-eq new-status "inactive") (is-eq new-status "maintenance")) ERR_INVALID_DATA)
    
    (map-set dust-sensors
        { sensor-id: sensor-id }
        (merge sensor-data { status: new-status })
    )
    
    (ok true)
    )
)

;; Read-only functions

(define-read-only (get-sensor-info (sensor-id uint))
    (map-get? dust-sensors { sensor-id: sensor-id })
)

(define-read-only (get-dust-report (report-id uint))
    (map-get? dust-storm-reports { report-id: report-id })
)

(define-read-only (get-trajectory-prediction (trajectory-id uint))
    (map-get? storm-trajectories { trajectory-id: trajectory-id })
)

(define-read-only (get-system-stats)
    {
        total-sensors: (var-get next-sensor-id),
        active-sensors: (var-get total-active-sensors),
        total-reports: (var-get next-report-id),
        system-status: (var-get system-status)
    }
)

(define-read-only (get-validation-vote (report-id uint) (validator principal))
    (map-get? validation-votes { report-id: report-id, validator: validator })
)

(define-read-only (is-sensor-authorized (sensor-id uint) (user principal))
    (is-authorized-sensor sensor-id user)
)

