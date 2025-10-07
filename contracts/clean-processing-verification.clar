;; Clean Processing Verification Contract
;; Manages verification and monitoring of rare earth processing facilities
;; Ensures compliance with environmental standards and discharge regulations

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-FACILITY-NOT-FOUND (err u201))
(define-constant ERR-FACILITY-ALREADY-EXISTS (err u202))
(define-constant ERR-INVALID-DISCHARGE-LIMITS (err u203))
(define-constant ERR-INVALID-EMISSIONS (err u204))
(define-constant ERR-FACILITY-NOT-CERTIFIED (err u205))
(define-constant ERR-CERTIFICATION-EXPIRED (err u206))
(define-constant ERR-INVALID-COMPLIANCE-SCORE (err u207))
(define-constant ERR-INVALID-COORDINATES (err u208))

;; Facility status constants
(define-constant STATUS-PENDING u0)
(define-constant STATUS-CERTIFIED u1)
(define-constant STATUS-SUSPENDED u2)
(define-constant STATUS-REVOKED u3)

;; Certification types
(define-constant CERT-WATER-DISCHARGE u1)
(define-constant CERT-AIR-EMISSIONS u2)
(define-constant CERT-WASTE-MANAGEMENT u4)
(define-constant CERT-ENERGY-EFFICIENCY u8)
(define-constant CERT-FULL-COMPLIANCE u15) ;; All certifications combined

;; Contract owner
(define-data-var contract-owner principal tx-sender)

;; Facility counter
(define-data-var facility-counter uint u0)

;; Processing facility data structure
(define-map processing-facilities
  { facility-id: uint }
  {
    owner: principal,
    operator: principal,
    facility-name: (string-ascii 100),
    location: { latitude: int, longitude: int },
    capacity-tons-per-day: uint,
    certification-status: uint,
    certification-date: uint,
    certification-expiry: uint,
    processing-types: (list 10 (string-ascii 50)),
    environmental-standards: {
      water-discharge-limit: uint,
      air-emission-limit: uint,
      waste-treatment-capacity: uint,
      energy-efficiency-rating: uint
    },
    status: uint,
    registration-height: uint
  }
)

;; Water discharge monitoring
(define-map water-discharge-records
  { facility-id: uint, measurement-date: uint }
  {
    ph-level: uint,
    chemical-oxygen-demand: uint,
    suspended-solids: uint,
    heavy-metals-ppm: uint,
    temperature-celsius: uint,
    volume-liters: uint,
    compliance-status: bool,
    inspector: principal,
    verified: bool
  }
)

;; Air emissions monitoring
(define-map air-emission-records
  { facility-id: uint, measurement-date: uint }
  {
    particulate-matter-pm25: uint,
    sulfur-dioxide-ppm: uint,
    nitrogen-oxides-ppm: uint,
    volatile-organic-compounds: uint,
    carbon-monoxide-ppm: uint,
    stack-temperature: uint,
    compliance-status: bool,
    inspector: principal,
    verified: bool
  }
)

;; Facility certifications
(define-map facility-certifications
  { facility-id: uint, certification-type: uint }
  {
    issuing-authority: (string-ascii 100),
    issue-date: uint,
    expiry-date: uint,
    certification-level: (string-ascii 20), ;; A, B, C levels
    auditor: principal,
    compliance-score: uint,
    active: bool
  }
)

;; Environmental impact assessments
(define-map environmental-assessments
  { facility-id: uint, assessment-id: uint }
  {
    assessor: principal,
    assessment-date: uint,
    overall-score: uint,
    water-impact-score: uint,
    air-impact-score: uint,
    soil-impact-score: uint,
    biodiversity-impact-score: uint,
    recommendations: (list 10 (string-ascii 200)),
    next-assessment-date: uint
  }
)

;; Facility operator permissions
(define-map facility-operator-permissions
  { operator: principal, facility-id: uint }
  { authorized: bool, authorization-date: uint, authorizer: principal }
)

;; Compliance violations
(define-map compliance-violations
  { facility-id: uint, violation-id: uint }
  {
    violation-date: uint,
    violation-type: (string-ascii 100),
    severity-level: uint, ;; 1-5 scale
    description: (string-ascii 500),
    fine-amount: uint,
    corrective-action-deadline: uint,
    status: (string-ascii 20), ;; PENDING, RESOLVED, APPEALED
    reporter: principal
  }
)

;; Read-only functions

;; Get contract owner
(define-read-only (get-contract-owner)
  (var-get contract-owner)
)

;; Get total number of registered facilities
(define-read-only (get-facility-count)
  (var-get facility-counter)
)

;; Get processing facility details
(define-read-only (get-processing-facility (facility-id uint))
  (map-get? processing-facilities { facility-id: facility-id })
)

;; Get water discharge record
(define-read-only (get-water-discharge-record (facility-id uint) (measurement-date uint))
  (map-get? water-discharge-records { facility-id: facility-id, measurement-date: measurement-date })
)

;; Get air emission record
(define-read-only (get-air-emission-record (facility-id uint) (measurement-date uint))
  (map-get? air-emission-records { facility-id: facility-id, measurement-date: measurement-date })
)

;; Get facility certification
(define-read-only (get-facility-certification (facility-id uint) (certification-type uint))
  (map-get? facility-certifications { facility-id: facility-id, certification-type: certification-type })
)

;; Get environmental assessment
(define-read-only (get-environmental-assessment (facility-id uint) (assessment-id uint))
  (map-get? environmental-assessments { facility-id: facility-id, assessment-id: assessment-id })
)

;; Get compliance violation
(define-read-only (get-compliance-violation (facility-id uint) (violation-id uint))
  (map-get? compliance-violations { facility-id: facility-id, violation-id: violation-id })
)

;; Check if facility is certified
(define-read-only (is-facility-certified (facility-id uint))
  (match (get-processing-facility facility-id)
    facility-data (and 
                    (is-eq (get status facility-data) STATUS-CERTIFIED)
                    (> (get certification-expiry facility-data) stacks-block-height)
                  )
    false
  )
)

;; Check facility compliance status
(define-read-only (get-facility-compliance-status (facility-id uint))
  (match (get-processing-facility facility-id)
    facility-data (get status facility-data)
    u999 ;; Not found indicator
  )
)

;; Validation functions

;; Validate coordinates
(define-private (is-valid-coordinates (lat int) (lon int))
  (and 
    (and (>= lat -90) (<= lat 90))
    (and (>= lon -180) (<= lon 180))
  )
)

;; Validate water discharge limits
(define-private (is-valid-water-discharge (ph uint) (cod uint) (solids uint) (metals uint))
  (and
    (and (>= ph u0) (<= ph u140))      ;; pH * 10 (0.0-14.0)
    (and (>= cod u0) (<= cod u1000))   ;; Chemical Oxygen Demand mg/L
    (and (>= solids u0) (<= solids u500)) ;; Suspended solids mg/L
    (and (>= metals u0) (<= metals u100))  ;; Heavy metals ppm
  )
)

;; Validate air emissions
(define-private (is-valid-air-emissions (pm25 uint) (so2 uint) (nox uint) (voc uint))
  (and
    (and (>= pm25 u0) (<= pm25 u250))    ;; PM2.5 ug/m3
    (and (>= so2 u0) (<= so2 u1000))     ;; SO2 ppm
    (and (>= nox u0) (<= nox u500))      ;; NOx ppm
    (and (>= voc u0) (<= voc u300))      ;; VOCs ppm
  )
)

;; Authorization checks
(define-private (is-authorized-owner (facility-id uint))
  (match (get-processing-facility facility-id)
    facility-data (is-eq (get owner facility-data) tx-sender)
    false
  )
)

(define-private (is-authorized-operator (facility-id uint))
  (match (map-get? facility-operator-permissions { operator: tx-sender, facility-id: facility-id })
    permission-data (get authorized permission-data)
    false
  )
)

(define-private (is-contract-owner)
  (is-eq tx-sender (var-get contract-owner))
)

;; Public functions

;; Register a new processing facility
(define-public (register-processing-facility
                (facility-name (string-ascii 100))
                (latitude int)
                (longitude int)
                (capacity-tons-per-day uint)
                (processing-types (list 10 (string-ascii 50)))
                (water-discharge-limit uint)
                (air-emission-limit uint)
                (waste-treatment-capacity uint)
                (energy-efficiency-rating uint))
  (let 
    (
      (new-facility-id (+ (var-get facility-counter) u1))
    )
    ;; Validate inputs
    (asserts! (is-valid-coordinates latitude longitude) ERR-INVALID-COORDINATES)
    (asserts! (> (len facility-name) u0) ERR-INVALID-DISCHARGE-LIMITS)
    (asserts! (> capacity-tons-per-day u0) ERR-INVALID-DISCHARGE-LIMITS)
    (asserts! (<= energy-efficiency-rating u100) ERR-INVALID-DISCHARGE-LIMITS)
    
    ;; Check if facility already exists (simplified check)
    (asserts! (is-none (get-processing-facility new-facility-id)) ERR-FACILITY-ALREADY-EXISTS)
    
    ;; Create processing facility record
    (map-set processing-facilities
      { facility-id: new-facility-id }
      {
        owner: tx-sender,
        operator: tx-sender,
        facility-name: facility-name,
        location: { latitude: latitude, longitude: longitude },
        capacity-tons-per-day: capacity-tons-per-day,
        certification-status: u0,
        certification-date: u0,
        certification-expiry: u0,
        processing-types: processing-types,
        environmental-standards: {
          water-discharge-limit: water-discharge-limit,
          air-emission-limit: air-emission-limit,
          waste-treatment-capacity: waste-treatment-capacity,
          energy-efficiency-rating: energy-efficiency-rating
        },
        status: STATUS-PENDING,
        registration-height: stacks-block-height
      }
    )
    
    ;; Update counter
    (var-set facility-counter new-facility-id)
    
    (ok new-facility-id)
  )
)

;; Add water discharge monitoring record
(define-public (add-water-discharge-record
                (facility-id uint)
                (ph-level uint)
                (chemical-oxygen-demand uint)
                (suspended-solids uint)
                (heavy-metals-ppm uint)
                (temperature-celsius uint)
                (volume-liters uint))
  (begin
    (asserts! (or (is-authorized-owner facility-id) (is-authorized-operator facility-id) (is-contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (get-processing-facility facility-id)) ERR-FACILITY-NOT-FOUND)
    (asserts! (is-valid-water-discharge ph-level chemical-oxygen-demand suspended-solids heavy-metals-ppm) ERR-INVALID-DISCHARGE-LIMITS)
    
    (let
      (
        (compliance-status (and
                            (<= ph-level u85) ;; pH between 6.0-8.5
                            (>= ph-level u60)
                            (<= chemical-oxygen-demand u400)
                            (<= suspended-solids u100)
                            (<= heavy-metals-ppm u10)
                          ))
      )
      
      (map-set water-discharge-records
        { facility-id: facility-id, measurement-date: stacks-block-height }
        {
          ph-level: ph-level,
          chemical-oxygen-demand: chemical-oxygen-demand,
          suspended-solids: suspended-solids,
          heavy-metals-ppm: heavy-metals-ppm,
          temperature-celsius: temperature-celsius,
          volume-liters: volume-liters,
          compliance-status: compliance-status,
          inspector: tx-sender,
          verified: false
        }
      )
      
      (ok compliance-status)
    )
  )
)

;; Add air emission monitoring record
(define-public (add-air-emission-record
                (facility-id uint)
                (particulate-matter-pm25 uint)
                (sulfur-dioxide-ppm uint)
                (nitrogen-oxides-ppm uint)
                (volatile-organic-compounds uint)
                (carbon-monoxide-ppm uint)
                (stack-temperature uint))
  (begin
    (asserts! (or (is-authorized-owner facility-id) (is-authorized-operator facility-id) (is-contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (get-processing-facility facility-id)) ERR-FACILITY-NOT-FOUND)
    (asserts! (is-valid-air-emissions particulate-matter-pm25 sulfur-dioxide-ppm nitrogen-oxides-ppm volatile-organic-compounds) ERR-INVALID-EMISSIONS)
    
    (let
      (
        (compliance-status (and
                            (<= particulate-matter-pm25 u50)
                            (<= sulfur-dioxide-ppm u200)
                            (<= nitrogen-oxides-ppm u100)
                            (<= volatile-organic-compounds u50)
                          ))
      )
      
      (map-set air-emission-records
        { facility-id: facility-id, measurement-date: stacks-block-height }
        {
          particulate-matter-pm25: particulate-matter-pm25,
          sulfur-dioxide-ppm: sulfur-dioxide-ppm,
          nitrogen-oxides-ppm: nitrogen-oxides-ppm,
          volatile-organic-compounds: volatile-organic-compounds,
          carbon-monoxide-ppm: carbon-monoxide-ppm,
          stack-temperature: stack-temperature,
          compliance-status: compliance-status,
          inspector: tx-sender,
          verified: false
        }
      )
      
      (ok compliance-status)
    )
  )
)

;; Issue facility certification (contract owner only)
(define-public (issue-certification
                (facility-id uint)
                (certification-type uint)
                (certification-level (string-ascii 20))
                (compliance-score uint)
                (validity-period uint))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (get-processing-facility facility-id)) ERR-FACILITY-NOT-FOUND)
    (asserts! (<= compliance-score u100) ERR-INVALID-COMPLIANCE-SCORE)
    
    (map-set facility-certifications
      { facility-id: facility-id, certification-type: certification-type }
      {
        issuing-authority: "Environmental Compliance Authority",
        issue-date: stacks-block-height,
        expiry-date: (+ stacks-block-height validity-period),
        certification-level: certification-level,
        auditor: tx-sender,
        compliance-score: compliance-score,
        active: true
      }
    )
    
    ;; Update facility certification status if full compliance
    (if (is-eq certification-type CERT-FULL-COMPLIANCE)
      (match (get-processing-facility facility-id)
        facility-data
          (begin
            (map-set processing-facilities
              { facility-id: facility-id }
              (merge facility-data {
                certification-status: CERT-FULL-COMPLIANCE,
                certification-date: stacks-block-height,
                certification-expiry: (+ stacks-block-height validity-period),
                status: STATUS-CERTIFIED
              })
            )
            (ok true)
          )
        ERR-FACILITY-NOT-FOUND
      )
      (ok true)
    )
  )
)

;; Conduct environmental assessment (contract owner only)
(define-public (conduct-environmental-assessment
                (facility-id uint)
                (assessment-id uint)
                (overall-score uint)
                (water-impact-score uint)
                (air-impact-score uint)
                (soil-impact-score uint)
                (biodiversity-impact-score uint)
                (recommendations (list 10 (string-ascii 200)))
                (next-assessment-blocks uint))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (get-processing-facility facility-id)) ERR-FACILITY-NOT-FOUND)
    (asserts! (<= overall-score u100) ERR-INVALID-COMPLIANCE-SCORE)
    
    (map-set environmental-assessments
      { facility-id: facility-id, assessment-id: assessment-id }
      {
        assessor: tx-sender,
        assessment-date: stacks-block-height,
        overall-score: overall-score,
        water-impact-score: water-impact-score,
        air-impact-score: air-impact-score,
        soil-impact-score: soil-impact-score,
        biodiversity-impact-score: biodiversity-impact-score,
        recommendations: recommendations,
        next-assessment-date: (+ stacks-block-height next-assessment-blocks)
      }
    )
    
    (ok true)
  )
)

;; Record compliance violation
(define-public (record-compliance-violation
                (facility-id uint)
                (violation-id uint)
                (violation-type (string-ascii 100))
                (severity-level uint)
                (description (string-ascii 500))
                (fine-amount uint)
                (corrective-action-deadline uint))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (get-processing-facility facility-id)) ERR-FACILITY-NOT-FOUND)
    (asserts! (and (>= severity-level u1) (<= severity-level u5)) (err u209))
    
    (map-set compliance-violations
      { facility-id: facility-id, violation-id: violation-id }
      {
        violation-date: stacks-block-height,
        violation-type: violation-type,
        severity-level: severity-level,
        description: description,
        fine-amount: fine-amount,
        corrective-action-deadline: corrective-action-deadline,
        status: "PENDING",
        reporter: tx-sender
      }
    )
    
    ;; Suspend facility if severe violation (level 4 or 5)
    (if (>= severity-level u4)
      (match (get-processing-facility facility-id)
        facility-data
          (map-set processing-facilities
            { facility-id: facility-id }
            (merge facility-data { status: STATUS-SUSPENDED })
          )
        false
      )
      true
    )
    
    (ok true)
  )
)

;; Authorize facility operator
(define-public (authorize-facility-operator (operator principal) (facility-id uint))
  (begin
    (asserts! (is-authorized-owner facility-id) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (get-processing-facility facility-id)) ERR-FACILITY-NOT-FOUND)
    
    (map-set facility-operator-permissions
      { operator: operator, facility-id: facility-id }
      { authorized: true, authorization-date: stacks-block-height, authorizer: tx-sender }
    )
    
    (ok true)
  )
)

;; Update facility status
(define-public (update-facility-status (facility-id uint) (new-status uint))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (get-processing-facility facility-id)) ERR-FACILITY-NOT-FOUND)
    (asserts! (<= new-status u3) (err u210)) ;; Invalid status
    
    (match (get-processing-facility facility-id)
      facility-data
        (begin
          (map-set processing-facilities
            { facility-id: facility-id }
            (merge facility-data { status: new-status })
          )
          (ok true)
        )
      ERR-FACILITY-NOT-FOUND
    )
  )
)

;; Verify monitoring data (contract owner only)
(define-public (verify-monitoring-data (facility-id uint) (measurement-date uint) (data-type (string-ascii 20)))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    
    (if (is-eq data-type "water")
      (match (get-water-discharge-record facility-id measurement-date)
        water-data
          (begin
            (map-set water-discharge-records
              { facility-id: facility-id, measurement-date: measurement-date }
              (merge water-data { verified: true })
            )
            (ok true)
          )
        (err u211)
      )
      (match (get-air-emission-record facility-id measurement-date)
        air-data
          (begin
            (map-set air-emission-records
              { facility-id: facility-id, measurement-date: measurement-date }
              (merge air-data { verified: true })
            )
            (ok true)
          )
        (err u211)
      )
    )
  )
)

;; title: clean-processing-verification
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

