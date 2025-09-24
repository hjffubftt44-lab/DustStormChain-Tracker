;; Soil Erosion Assessment Contract
;; Ground-based sensors measuring topsoil loss and agricultural productivity impact

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u2001))
(define-constant ERR_INVALID_DATA (err u2002))
(define-constant ERR_SITE_NOT_FOUND (err u2003))
(define-constant ERR_DUPLICATE_MEASUREMENT (err u2004))
(define-constant ERR_INSUFFICIENT_STAKE (err u2005))
(define-constant MAX_EROSION_RATE u1000) ;; Maximum erosion rate cm/year
(define-constant MIN_SOIL_DEPTH u10) ;; Minimum measurable soil depth in cm
(define-constant STAKE_AMOUNT u1000000) ;; Required stake for site registration (1 STX)

;; Data Variables
(define-data-var next-site-id uint u1)
(define-data-var next-measurement-id uint u1)
(define-data-var total-active-sites uint u0)
(define-data-var total-erosion-alerts uint u0)

;; Data Structures
(define-map monitoring-sites
    { site-id: uint }
    {
        location: { latitude: int, longitude: int },
        land-type: (string-ascii 15), ;; "farmland", "rangeland", "desert", "urban"
        soil-type: (string-ascii 15), ;; "clay", "sandy", "loamy", "rocky"
        owner: principal,
        installation-date: uint,
        baseline-depth: uint, ;; Initial topsoil depth in cm
        area-size: uint, ;; Monitored area in square meters
        status: (string-ascii 10), ;; "active", "inactive", "archived"
        stake-amount: uint,
        last-measurement: uint
    }
)

(define-map erosion-measurements
    { measurement-id: uint }
    {
        site-id: uint,
        timestamp: uint,
        soil-depth: uint, ;; Current topsoil depth in cm
        erosion-rate: uint, ;; Annual erosion rate in cm/year
        vegetation-cover: uint, ;; Percentage 0-100
        moisture-level: uint, ;; Percentage 0-100
        wind-exposure: uint, ;; Wind exposure factor 1-10
        slope-angle: uint, ;; Degrees 0-90
        temperature: uint, ;; Temperature in Celsius (offset by 100 for negative temps)
        ph-level: uint, ;; pH * 10 (e.g., 65 = pH 6.5)
        organic-matter: uint, ;; Percentage * 10 (e.g., 35 = 3.5%)
        measured-by: principal,
        validated: bool
    }
)

(define-map productivity-assessments
    { assessment-id: uint }
    {
        site-id: uint,
        crop-type: (string-ascii 20),
        yield-estimate: uint, ;; kg per hectare
        quality-score: uint, ;; 0-100
        growth-stage: (string-ascii 15), ;; "seedling", "vegetative", "flowering", "harvest"
        stress-indicators: (list 5 (string-ascii 15)), ;; Stress factors observed
        assessment-date: uint,
        assessor: principal
    }
)

(define-map soil-conservation-measures
    { measure-id: uint }
    {
        site-id: uint,
        measure-type: (string-ascii 20), ;; "contour", "terracing", "windbreak", "cover-crop"
        implementation-date: uint,
        effectiveness: uint, ;; Percentage reduction in erosion 0-100
        cost: uint, ;; Implementation cost in micro-STX
        maintenance-schedule: (string-ascii 20),
        implemented-by: principal
    }
)

(define-map erosion-alerts
    { alert-id: uint }
    {
        site-id: uint,
        alert-type: (string-ascii 15), ;; "critical", "warning", "moderate"
        severity-score: uint, ;; 1-100
        projected-loss: uint, ;; Projected soil loss in cm over next year
        recommended-actions: (list 3 (string-ascii 25)),
        issued-date: uint,
        resolved: bool
    }
)

(define-map site-stakeholders
    { site-id: uint, stakeholder: principal }
    { role: (string-ascii 15), permissions: (list 5 (string-ascii 15)), added-date: uint }
)

;; Private Functions
(define-private (calculate-erosion-risk (slope uint) (vegetation uint) (wind-exposure uint) (soil-type (string-ascii 15)))
    (let (
        (slope-factor (if (>= slope u30) u4
                     (if (>= slope u20) u3
                     (if (>= slope u10) u2 u1))))
        (vegetation-factor (if (<= vegetation u20) u4
                          (if (<= vegetation u40) u3
                          (if (<= vegetation u60) u2 u1))))
        (wind-factor (if (>= wind-exposure u8) u3
                    (if (>= wind-exposure u5) u2 u1)))
        (soil-factor (if (is-eq soil-type "sandy") u3
                    (if (is-eq soil-type "loamy") u2 u1)))
        (total-risk (+ slope-factor vegetation-factor wind-factor soil-factor))
    )
    (if (>= total-risk u12) u4
    (if (>= total-risk u9) u3
    (if (>= total-risk u6) u2 u1)))
    )
)

(define-private (calculate-productivity-impact (current-depth uint) (baseline-depth uint) (erosion-rate uint))
    (let (
        (depth-loss (if (> baseline-depth current-depth) (- baseline-depth current-depth) u0))
        (depth-percentage (if (> baseline-depth u0) (/ (* depth-loss u100) baseline-depth) u0))
        (rate-impact (if (>= erosion-rate u10) u30
                    (if (>= erosion-rate u5) u20
                    (if (>= erosion-rate u2) u10 u0))))
        (total-impact (+ depth-percentage rate-impact))
    )
    (if (> total-impact u100) u100 total-impact)
    )
)

(define-private (is-authorized-for-site (site-id uint) (user principal))
    (let ((site-data (unwrap! (map-get? monitoring-sites { site-id: site-id }) false)))
        (or 
            (is-eq (get owner site-data) user)
            (is-eq CONTRACT_OWNER user)
            (is-some (map-get? site-stakeholders { site-id: site-id, stakeholder: user }))
        )
    )
)

;; Public Functions

;; Register a new soil monitoring site
(define-public (register-monitoring-site 
    (location-lat int) 
    (location-lon int) 
    (land-type (string-ascii 15)) 
    (soil-type (string-ascii 15))
    (baseline-depth uint)
    (area-size uint)
)
    (let (
        (site-id (var-get next-site-id))
        (stake-amount STAKE_AMOUNT)
    )
    (asserts! (>= (stx-get-balance tx-sender) stake-amount) ERR_INSUFFICIENT_STAKE)
    (asserts! (>= baseline-depth MIN_SOIL_DEPTH) ERR_INVALID_DATA)
    (asserts! (> area-size u0) ERR_INVALID_DATA)
    
    ;; Transfer stake to contract
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    (map-set monitoring-sites
        { site-id: site-id }
        {
            location: { latitude: location-lat, longitude: location-lon },
            land-type: land-type,
            soil-type: soil-type,
            owner: tx-sender,
            installation-date: stacks-block-height,
            baseline-depth: baseline-depth,
            area-size: area-size,
            status: "active",
            stake-amount: stake-amount,
            last-measurement: stacks-block-height
        }
    )
    
    (var-set next-site-id (+ site-id u1))
    (var-set total-active-sites (+ (var-get total-active-sites) u1))
    (ok site-id)
    )
)

;; Submit soil erosion measurement
(define-public (submit-measurement
    (site-id uint)
    (soil-depth uint)
    (erosion-rate uint)
    (vegetation-cover uint)
    (moisture-level uint)
    (wind-exposure uint)
    (slope-angle uint)
    (temperature uint)
    (ph-level uint)
    (organic-matter uint)
)
    (let (
        (measurement-id (var-get next-measurement-id))
        (site-data (unwrap! (map-get? monitoring-sites { site-id: site-id }) ERR_SITE_NOT_FOUND))
    )
    (asserts! (is-authorized-for-site site-id tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (>= soil-depth u0) ERR_INVALID_DATA)
    (asserts! (<= erosion-rate MAX_EROSION_RATE) ERR_INVALID_DATA)
    (asserts! (<= vegetation-cover u100) ERR_INVALID_DATA)
    (asserts! (<= moisture-level u100) ERR_INVALID_DATA)
    (asserts! (<= wind-exposure u10) ERR_INVALID_DATA)
    (asserts! (<= slope-angle u90) ERR_INVALID_DATA)
    
    (map-set erosion-measurements
        { measurement-id: measurement-id }
        {
            site-id: site-id,
            timestamp: stacks-block-height,
            soil-depth: soil-depth,
            erosion-rate: erosion-rate,
            vegetation-cover: vegetation-cover,
            moisture-level: moisture-level,
            wind-exposure: wind-exposure,
            slope-angle: slope-angle,
            temperature: temperature,
            ph-level: ph-level,
            organic-matter: organic-matter,
            measured-by: tx-sender,
            validated: false
        }
    )
    
    ;; Update site's last measurement
    (map-set monitoring-sites
        { site-id: site-id }
        (merge site-data { last-measurement: stacks-block-height })
    )
    
    (var-set next-measurement-id (+ measurement-id u1))
    
    ;; Check if alert needs to be generated
    (let ((risk-level (calculate-erosion-risk slope-angle vegetation-cover wind-exposure (get soil-type site-data))))
        (if (>= risk-level u3)
            (try! (generate-erosion-alert site-id risk-level))
            (ok true)
        )
    )
    
    (ok measurement-id)
    )
)

;; Submit agricultural productivity assessment
(define-public (submit-productivity-assessment
    (site-id uint)
    (crop-type (string-ascii 20))
    (yield-estimate uint)
    (quality-score uint)
    (growth-stage (string-ascii 15))
    (stress-indicators (list 5 (string-ascii 15)))
)
    (let ((assessment-id (var-get next-measurement-id)))
    (asserts! (is-some (map-get? monitoring-sites { site-id: site-id })) ERR_SITE_NOT_FOUND)
    (asserts! (is-authorized-for-site site-id tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (<= quality-score u100) ERR_INVALID_DATA)
    
    (map-set productivity-assessments
        { assessment-id: assessment-id }
        {
            site-id: site-id,
            crop-type: crop-type,
            yield-estimate: yield-estimate,
            quality-score: quality-score,
            growth-stage: growth-stage,
            stress-indicators: stress-indicators,
            assessment-date: block-height,
            assessor: tx-sender
        }
    )
    
    (ok assessment-id)
    )
)

;; Implement soil conservation measure
(define-public (implement-conservation-measure
    (site-id uint)
    (measure-type (string-ascii 20))
    (effectiveness uint)
    (cost uint)
    (maintenance-schedule (string-ascii 20))
)
    (let ((measure-id (var-get next-measurement-id)))
    (asserts! (is-some (map-get? monitoring-sites { site-id: site-id })) ERR_SITE_NOT_FOUND)
    (asserts! (is-authorized-for-site site-id tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (<= effectiveness u100) ERR_INVALID_DATA)
    
    (map-set soil-conservation-measures
        { measure-id: measure-id }
        {
            site-id: site-id,
            measure-type: measure-type,
            implementation-date: block-height,
            effectiveness: effectiveness,
            cost: cost,
            maintenance-schedule: maintenance-schedule,
            implemented-by: tx-sender
        }
    )
    
    (ok measure-id)
    )
)

;; Generate erosion alert (private function made public for direct calling)
(define-public (generate-erosion-alert (site-id uint) (severity-score uint))
    (let (
        (alert-id (var-get total-erosion-alerts))
        (alert-type (if (>= severity-score u4) "critical"
                   (if (>= severity-score u3) "warning" "moderate")))
        (projected-loss (if (>= severity-score u4) u20
                       (if (>= severity-score u3) u10 u5)))
    )
    (asserts! (is-some (map-get? monitoring-sites { site-id: site-id })) ERR_SITE_NOT_FOUND)
    
    (map-set erosion-alerts
        { alert-id: alert-id }
        {
            site-id: site-id,
            alert-type: alert-type,
            severity-score: severity-score,
            projected-loss: projected-loss,
            recommended-actions: (list "reduce-tillage" "plant-cover-crop" "install-windbreak"),
            issued-date: stacks-block-height,
            resolved: false
        }
    )
    
    (var-set total-erosion-alerts (+ alert-id u1))
    (ok alert-id)
    )
)

;; Add stakeholder to site
(define-public (add-site-stakeholder (site-id uint) (stakeholder principal) (role (string-ascii 15)))
    (let ((site-data (unwrap! (map-get? monitoring-sites { site-id: site-id }) ERR_SITE_NOT_FOUND)))
    (asserts! (is-eq (get owner site-data) tx-sender) ERR_NOT_AUTHORIZED)
    
    (map-set site-stakeholders
        { site-id: site-id, stakeholder: stakeholder }
        { role: role, permissions: (list "view" "measure" "report"), added-date: block-height }
    )
    
    (ok true)
    )
)

;; Read-only functions

(define-read-only (get-site-info (site-id uint))
    (map-get? monitoring-sites { site-id: site-id })
)

(define-read-only (get-measurement (measurement-id uint))
    (map-get? erosion-measurements { measurement-id: measurement-id })
)

(define-read-only (get-productivity-assessment (assessment-id uint))
    (map-get? productivity-assessments { assessment-id: assessment-id })
)

(define-read-only (get-conservation-measure (measure-id uint))
    (map-get? soil-conservation-measures { measure-id: measure-id })
)

(define-read-only (get-erosion-alert (alert-id uint))
    (map-get? erosion-alerts { alert-id: alert-id })
)

(define-read-only (get-system-stats)
    {
        total-sites: (var-get next-site-id),
        active-sites: (var-get total-active-sites),
        total-measurements: (var-get next-measurement-id),
        total-alerts: (var-get total-erosion-alerts)
    }
)

(define-read-only (calculate-site-risk (site-id uint))
    (let (
        (site-data (unwrap! (map-get? monitoring-sites { site-id: site-id }) (err "Site not found")))
        ;; For demonstration, using default values - in real implementation, would get latest measurements
        (slope u15)
        (vegetation u50)
        (wind-exposure u5)
    )
    (ok (calculate-erosion-risk slope vegetation wind-exposure (get soil-type site-data)))
    )
)

(define-read-only (is-site-authorized (site-id uint) (user principal))
    (is-authorized-for-site site-id user)
)

;; title: soil-erosion-assessment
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

