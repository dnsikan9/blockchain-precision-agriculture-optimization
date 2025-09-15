
;; title: smart-farming-optimization-engine
;; version: 1.0.0
;; summary: Processes agricultural data from IoT sensors and satellite imagery for automated farming recommendations
;; description: AI-driven smart contract that processes agricultural data from IoT sensors and satellite imagery
;;              to provide automated farming recommendations, manages precision irrigation and fertilization
;;              schedules, and optimizes resource allocation for maximum crop yield.

;; traits

;; token definitions

;; constants
(define-constant ERR-NOT-AUTHORIZED (err u300))
(define-constant ERR-FARM-NOT-FOUND (err u301))
(define-constant ERR-SENSOR-NOT-FOUND (err u302))
(define-constant ERR-INVALID-DATA (err u303))
(define-constant ERR-INSUFFICIENT-BALANCE (err u304))
(define-constant ERR-RECOMMENDATION-NOT-FOUND (err u305))
(define-constant ERR-INVALID-COORDINATES (err u306))
(define-constant ERR-SENSOR-OFFLINE (err u307))
(define-constant ERR-WEATHER-DATA-STALE (err u308))
(define-constant ERR-CROP-NOT-SUPPORTED (err u309))

(define-constant CONTRACT-OWNER tx-sender)
(define-constant MAX-SENSORS-PER-FARM u100)
(define-constant STALE-DATA-THRESHOLD u144) ;; ~24 hours in blocks
(define-constant MIN-SOIL-MOISTURE u20) ;; 20%
(define-constant MAX-SOIL-MOISTURE u80) ;; 80%
(define-constant OPTIMAL-TEMPERATURE-MIN u15000) ;; 15.0°C * 1000
(define-constant OPTIMAL-TEMPERATURE-MAX u30000) ;; 30.0°C * 1000
(define-constant IRRIGATION-COST-PER-HECTARE u50000) ;; 0.05 STX per hectare

;; data vars
(define-data-var next-farm-id uint u1)
(define-data-var next-sensor-id uint u1)
(define-data-var next-recommendation-id uint u1)
(define-data-var total-farms uint u0)
(define-data-var total-sensors uint u0)
(define-data-var total-recommendations-generated uint u0)
(define-data-var platform-revenue uint u0)

;; data maps
(define-map farms
    { farm-id: uint }
    {
        owner: principal,
        farm-name: (string-ascii 64),
        location-lat: int,
        location-lng: int,
        total-hectares: uint,
        crop-type: (string-ascii 32),
        registration-date: uint,
        sensor-count: uint,
        last-harvest-yield: uint, ;; kg per hectare
        total-investment: uint,
        revenue-generated: uint,
        sustainability-score: uint ;; 0-1000
    }
)

(define-map farm-sensors
    { sensor-id: uint }
    {
        farm-id: uint,
        sensor-type: (string-ascii 32), ;; "soil", "weather", "moisture", "ph", "nutrient"
        location-lat: int,
        location-lng: int,
        installation-date: uint,
        last-reading: uint,
        is-active: bool,
        calibration-date: uint,
        battery-level: uint, ;; 0-100
        reading-frequency: uint ;; minutes between readings
    }
)

(define-map sensor-readings
    { sensor-id: uint, timestamp: uint }
    {
        temperature: int, ;; Celsius * 1000
        humidity: uint, ;; 0-100
        soil-moisture: uint, ;; 0-100
        ph-level: uint, ;; pH * 1000
        nitrogen-level: uint, ;; ppm
        phosphorus-level: uint, ;; ppm
        potassium-level: uint, ;; ppm
        light-intensity: uint, ;; lux
        precipitation: uint, ;; mm * 100
        wind-speed: uint ;; km/h * 100
    }
)

(define-map farming-recommendations
    { recommendation-id: uint }
    {
        farm-id: uint,
        generation-date: uint,
        recommendation-type: (string-ascii 32), ;; "irrigation", "fertilization", "pest-control", "harvest"
        priority: uint, ;; 1-5, 5 being most urgent
        description: (string-ascii 256),
        estimated-cost: uint,
        expected-benefit: uint,
        implementation-deadline: uint,
        status: (string-ascii 16), ;; "pending", "implemented", "ignored", "expired"
        ai-confidence: uint ;; 0-100
    }
)

(define-map irrigation-schedules
    { farm-id: uint }
    {
        schedule-active: bool,
        daily-water-amount: uint, ;; liters per hectare
        irrigation-times: (list 4 uint), ;; hours of day (0-23)
        last-irrigation: uint,
        next-irrigation: uint,
        seasonal-adjustments: (list 12 uint), ;; monthly multipliers * 100
        weather-responsive: bool,
        auto-adjust-enabled: bool
    }
)

(define-map fertilization-plans
    { farm-id: uint }
    {
        nitrogen-schedule: (list 12 uint), ;; monthly kg per hectare
        phosphorus-schedule: (list 12 uint),
        potassium-schedule: (list 12 uint),
        organic-matter-schedule: (list 4 uint), ;; quarterly
        last-fertilization: uint,
        next-fertilization: uint,
        soil-test-required: bool,
        custom-blend-formula: (string-ascii 128)
    }
)

(define-map yield-predictions
    { farm-id: uint, season: uint }
    {
        predicted-yield: uint, ;; kg per hectare
        confidence-level: uint, ;; 0-100
        prediction-date: uint,
        factors-considered: (list 10 (string-ascii 16)),
        weather-impact: int, ;; -100 to +100
        soil-quality-impact: int,
        management-impact: int,
        market-price-forecast: uint ;; cents per kg
    }
)

;; public functions

;; Register Farm
(define-public (register-farm (farm-name (string-ascii 64)) (location-lat int) (location-lng int)
                             (total-hectares uint) (crop-type (string-ascii 32)))
    (let 
        (
            (farm-id (var-get next-farm-id))
            (owner tx-sender)
        )
        ;; Validate coordinates
        (asserts! (and (>= location-lat -90000000) (<= location-lat 90000000)) ERR-INVALID-COORDINATES)
        (asserts! (and (>= location-lng -180000000) (<= location-lng 180000000)) ERR-INVALID-COORDINATES)
        (asserts! (> total-hectares u0) ERR-INVALID-DATA)
        
        ;; Register the farm
        (map-set farms
            { farm-id: farm-id }
            {
                owner: owner,
                farm-name: farm-name,
                location-lat: location-lat,
                location-lng: location-lng,
                total-hectares: total-hectares,
                crop-type: crop-type,
                registration-date: block-height,
                sensor-count: u0,
                last-harvest-yield: u0,
                total-investment: u0,
                revenue-generated: u0,
                sustainability-score: u500 ;; Start with neutral score
            }
        )
        
        ;; Initialize irrigation schedule
        (map-set irrigation-schedules
            { farm-id: farm-id }
            {
                schedule-active: false,
                daily-water-amount: u0,
                irrigation-times: (list u6 u12 u18), ;; Default 6AM, 12PM, 6PM
                last-irrigation: u0,
                next-irrigation: u0,
                seasonal-adjustments: (list u80 u90 u110 u120 u130 u140 u150 u140 u130 u110 u90 u80),
                weather-responsive: true,
                auto-adjust-enabled: true
            }
        )
        
        ;; Initialize fertilization plan
        (map-set fertilization-plans
            { farm-id: farm-id }
            {
                nitrogen-schedule: (list u20 u25 u30 u35 u40 u45 u40 u35 u30 u25 u20 u15),
                phosphorus-schedule: (list u10 u12 u15 u18 u20 u22 u20 u18 u15 u12 u10 u8),
                potassium-schedule: (list u15 u18 u22 u25 u28 u30 u28 u25 u22 u18 u15 u12),
                organic-matter-schedule: (list u500 u300 u200 u400),
                last-fertilization: u0,
                next-fertilization: (+ block-height u1440), ;; ~10 days
                soil-test-required: true,
                custom-blend-formula: ""
            }
        )
        
        (var-set next-farm-id (+ farm-id u1))
        (var-set total-farms (+ (var-get total-farms) u1))
        
        (ok farm-id)
    )
)

;; Install Sensor
(define-public (install-sensor (farm-id uint) (sensor-type (string-ascii 32))
                              (location-lat int) (location-lng int) (reading-frequency uint))
    (let 
        (
            (sensor-id (var-get next-sensor-id))
            (farm-data (unwrap! (map-get? farms { farm-id: farm-id }) ERR-FARM-NOT-FOUND))
        )
        ;; Verify farm ownership
        (asserts! (is-eq tx-sender (get owner farm-data)) ERR-NOT-AUTHORIZED)
        (asserts! (< (get sensor-count farm-data) MAX-SENSORS-PER-FARM) ERR-INVALID-DATA)
        
        ;; Install sensor
        (map-set farm-sensors
            { sensor-id: sensor-id }
            {
                farm-id: farm-id,
                sensor-type: sensor-type,
                location-lat: location-lat,
                location-lng: location-lng,
                installation-date: block-height,
                last-reading: u0,
                is-active: true,
                calibration-date: block-height,
                battery-level: u100,
                reading-frequency: reading-frequency
            }
        )
        
        ;; Update farm sensor count
        (map-set farms
            { farm-id: farm-id }
            (merge farm-data { sensor-count: (+ (get sensor-count farm-data) u1) })
        )
        
        (var-set next-sensor-id (+ sensor-id u1))
        (var-set total-sensors (+ (var-get total-sensors) u1))
        
        (ok sensor-id)
    )
)

;; Record Sensor Reading
(define-public (record-sensor-reading (sensor-id uint) (temperature int) (humidity uint)
                                     (soil-moisture uint) (ph-level uint) (nitrogen-level uint)
                                     (phosphorus-level uint) (potassium-level uint)
                                     (light-intensity uint) (precipitation uint) (wind-speed uint))
    (let 
        (
            (sensor-data (unwrap! (map-get? farm-sensors { sensor-id: sensor-id }) ERR-SENSOR-NOT-FOUND))
            (farm-data (unwrap! (map-get? farms { farm-id: (get farm-id sensor-data) }) ERR-FARM-NOT-FOUND))
        )
        ;; Verify sensor is active and farm ownership
        (asserts! (get is-active sensor-data) ERR-SENSOR-OFFLINE)
        (asserts! (is-eq tx-sender (get owner farm-data)) ERR-NOT-AUTHORIZED)
        
        ;; Validate reading data
        (asserts! (and (>= temperature -40000) (<= temperature 60000)) ERR-INVALID-DATA)
        (asserts! (and (>= humidity u0) (<= humidity u100)) ERR-INVALID-DATA)
        (asserts! (and (>= soil-moisture u0) (<= soil-moisture u100)) ERR-INVALID-DATA)
        
        ;; Record the reading
        (map-set sensor-readings
            { sensor-id: sensor-id, timestamp: block-height }
            {
                temperature: temperature,
                humidity: humidity,
                soil-moisture: soil-moisture,
                ph-level: ph-level,
                nitrogen-level: nitrogen-level,
                phosphorus-level: phosphorus-level,
                potassium-level: potassium-level,
                light-intensity: light-intensity,
                precipitation: precipitation,
                wind-speed: wind-speed
            }
        )
        
        ;; Update sensor last reading time
        (map-set farm-sensors
            { sensor-id: sensor-id }
            (merge sensor-data { last-reading: block-height })
        )
        
        ;; Auto-generate recommendations if needed
        (try! (auto-generate-recommendations (get farm-id sensor-data) sensor-id))
        
        (ok true)
    )
)

;; Generate Farming Recommendation
(define-public (generate-recommendation (farm-id uint) (recommendation-type (string-ascii 32))
                                       (priority uint) (description (string-ascii 256))
                                       (estimated-cost uint) (expected-benefit uint))
    (let 
        (
            (recommendation-id (var-get next-recommendation-id))
            (farm-data (unwrap! (map-get? farms { farm-id: farm-id }) ERR-FARM-NOT-FOUND))
        )
        ;; Verify farm ownership or admin access
        (asserts! (or (is-eq tx-sender (get owner farm-data))
                     (is-eq tx-sender CONTRACT-OWNER)) ERR-NOT-AUTHORIZED)
        (asserts! (and (>= priority u1) (<= priority u5)) ERR-INVALID-DATA)
        
        ;; Generate recommendation
        (map-set farming-recommendations
            { recommendation-id: recommendation-id }
            {
                farm-id: farm-id,
                generation-date: block-height,
                recommendation-type: recommendation-type,
                priority: priority,
                description: description,
                estimated-cost: estimated-cost,
                expected-benefit: expected-benefit,
                implementation-deadline: (+ block-height u2160), ;; ~15 days
                status: "pending",
                ai-confidence: u85 ;; Default confidence
            }
        )
        
        (var-set next-recommendation-id (+ recommendation-id u1))
        (var-set total-recommendations-generated (+ (var-get total-recommendations-generated) u1))
        
        (ok recommendation-id)
    )
)

;; Implement Recommendation
(define-public (implement-recommendation (recommendation-id uint))
    (let 
        (
            (rec-data (unwrap! (map-get? farming-recommendations { recommendation-id: recommendation-id }) ERR-RECOMMENDATION-NOT-FOUND))
            (farm-data (unwrap! (map-get? farms { farm-id: (get farm-id rec-data) }) ERR-FARM-NOT-FOUND))
        )
        ;; Verify farm ownership
        (asserts! (is-eq tx-sender (get owner farm-data)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status rec-data) "pending") ERR-INVALID-DATA)
        
        ;; Update recommendation status
        (map-set farming-recommendations
            { recommendation-id: recommendation-id }
            (merge rec-data { status: "implemented" })
        )
        
        ;; Update farm investment
        (map-set farms
            { farm-id: (get farm-id rec-data) }
            (merge farm-data {
                total-investment: (+ (get total-investment farm-data) (get estimated-cost rec-data))
            })
        )
        
        (var-set platform-revenue (+ (var-get platform-revenue) (/ (get estimated-cost rec-data) u20)))
        
        (ok true)
    )
)

;; Update Irrigation Schedule
(define-public (update-irrigation-schedule (farm-id uint) (daily-water-amount uint)
                                          (irrigation-times (list 4 uint)) (auto-adjust bool))
    (let 
        (
            (farm-data (unwrap! (map-get? farms { farm-id: farm-id }) ERR-FARM-NOT-FOUND))
            (schedule-data (unwrap! (map-get? irrigation-schedules { farm-id: farm-id }) ERR-FARM-NOT-FOUND))
        )
        ;; Verify farm ownership
        (asserts! (is-eq tx-sender (get owner farm-data)) ERR-NOT-AUTHORIZED)
        
        ;; Update irrigation schedule
        (map-set irrigation-schedules
            { farm-id: farm-id }
            (merge schedule-data {
                schedule-active: true,
                daily-water-amount: daily-water-amount,
                irrigation-times: irrigation-times,
                auto-adjust-enabled: auto-adjust,
                next-irrigation: (+ block-height u6) ;; ~1 hour
            })
        )
        
        (ok true)
    )
)

;; Record Harvest Data
(define-public (record-harvest (farm-id uint) (yield-per-hectare uint) (revenue uint))
    (let 
        (
            (farm-data (unwrap! (map-get? farms { farm-id: farm-id }) ERR-FARM-NOT-FOUND))
        )
        ;; Verify farm ownership
        (asserts! (is-eq tx-sender (get owner farm-data)) ERR-NOT-AUTHORIZED)
        (asserts! (> yield-per-hectare u0) ERR-INVALID-DATA)
        
        ;; Update farm harvest data
        (map-set farms
            { farm-id: farm-id }
            (merge farm-data {
                last-harvest-yield: yield-per-hectare,
                revenue-generated: (+ (get revenue-generated farm-data) revenue)
            })
        )
        
        ;; Calculate and update sustainability score
        (let 
            (
                (efficiency-score (/ (* yield-per-hectare u1000) (+ (get total-investment farm-data) u1)))
                (new-sustainability (min u1000 (+ (get sustainability-score farm-data) efficiency-score)))
            )
            (map-set farms
                { farm-id: farm-id }
                (merge farm-data { sustainability-score: new-sustainability })
            )
        )
        
        (ok true)
    )
)

;; read only functions

(define-read-only (get-farm-info (farm-id uint))
    (map-get? farms { farm-id: farm-id })
)

(define-read-only (get-sensor-info (sensor-id uint))
    (map-get? farm-sensors { sensor-id: sensor-id })
)

(define-read-only (get-latest-sensor-reading (sensor-id uint))
    (let 
        (
            (sensor-data (map-get? farm-sensors { sensor-id: sensor-id }))
        )
        (match sensor-data
            sensor-info
            (map-get? sensor-readings { sensor-id: sensor-id, timestamp: (get last-reading sensor-info) })
            none
        )
    )
)

(define-read-only (get-recommendation-info (recommendation-id uint))
    (map-get? farming-recommendations { recommendation-id: recommendation-id })
)

(define-read-only (get-irrigation-schedule (farm-id uint))
    (map-get? irrigation-schedules { farm-id: farm-id })
)

(define-read-only (get-system-stats)
    {
        total-farms: (var-get total-farms),
        total-sensors: (var-get total-sensors),
        total-recommendations: (var-get total-recommendations-generated),
        platform-revenue: (var-get platform-revenue)
    }
)

(define-read-only (calculate-irrigation-need (farm-id uint))
    (let 
        (
            (farm-data (map-get? farms { farm-id: farm-id }))
        )
        (match farm-data
            farm-info
            (let 
                (
                    (hectares (get total-hectares farm-info))
                    (base-need (* hectares IRRIGATION-COST-PER-HECTARE))
                )
                (ok base-need)
            )
            ERR-FARM-NOT-FOUND
        )
    )
)

;; private functions

(define-private (auto-generate-recommendations (farm-id uint) (sensor-id uint))
    (let 
        (
            (reading (get-latest-sensor-reading sensor-id))
        )
        (match reading
            sensor-reading
            (begin
                ;; Check soil moisture for irrigation recommendation
                (if (< (get soil-moisture sensor-reading) MIN-SOIL-MOISTURE)
                    (try! (generate-recommendation farm-id "irrigation" u4 
                           "Low soil moisture detected. Immediate irrigation recommended."
                           u100000 u200000))
                    true
                )
                
                ;; Check pH levels for fertilization recommendation
                (if (or (< (get ph-level sensor-reading) u6000) (> (get ph-level sensor-reading) u8000))
                    (try! (generate-recommendation farm-id "fertilization" u3
                           "Soil pH out of optimal range. Fertilization adjustment needed."
                           u150000 u300000))
                    true
                )
                
                (ok true)
            )
            (ok true)
        )
    )
)

(define-private (calculate-sustainability-score (farm-id uint))
    (let 
        (
            (farm-data (unwrap! (map-get? farms { farm-id: farm-id }) ERR-FARM-NOT-FOUND))
            (yield (get last-harvest-yield farm-data))
            (investment (get total-investment farm-data))
            (revenue (get revenue-generated farm-data))
        )
        (if (> investment u0)
            (let 
                (
                    (efficiency (/ (* yield u1000) investment))
                    (profitability (/ (* revenue u1000) (+ investment u1)))
                    (sustainability (/ (+ efficiency profitability) u2))
                )
                (min u1000 sustainability)
            )
            u500 ;; Default neutral score
        )
    )
)

