;; Extraction Site Registry Contract
;; Manages registration and oversight of rare earth mining operations
;; Provides comprehensive mine tracking with environmental compliance

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-SITE-NOT-FOUND (err u101))
(define-constant ERR-SITE-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-COORDINATES (err u103))
(define-constant ERR-INVALID-PERMIT (err u104))
(define-constant ERR-SITE-NOT-ACTIVE (err u105))
(define-constant ERR-INVALID-BASELINE (err u106))
(define-constant ERR-PERMIT-EXPIRED (err u107))

;; Site status constants
(define-constant STATUS-PENDING u0)
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-SUSPENDED u2)
(define-constant STATUS-CLOSED u3)

;; Contract owner (deployer)
(define-data-var contract-owner principal tx-sender)

;; Site registration counter
(define-data-var site-counter uint u0)

;; Mining site data structure
(define-map mining-sites
  { site-id: uint }
  {
    owner: principal,
    operator: principal,
    site-name: (string-ascii 100),
    latitude: int,
    longitude: int,
    permit-id: (string-ascii 50),
    permit-expiry: uint,
    status: uint,
    registration-height: uint,
    environmental-baseline: {
      water-ph: uint,
      soil-contamination: uint,
      air-quality-index: uint,
      biodiversity-score: uint
    },
    production-capacity: uint,
    mineral-types: (list 10 (string-ascii 30))
  }
)

;; Site ownership verification
(define-map site-ownership
  { site-id: uint }
  { owner: principal, verified: bool, verification-date: uint }
)

;; Environmental monitoring data
(define-map environmental-monitoring
  { site-id: uint, measurement-date: uint }
  {
    water-ph: uint,
    soil-contamination: uint,
    air-quality-index: uint,
    biodiversity-score: uint,
    reporter: principal,
    verified: bool
  }
)

;; Permit tracking
(define-map permit-registry
  { permit-id: (string-ascii 50) }
  {
    site-id: uint,
    issuing-authority: (string-ascii 100),
    issue-date: uint,
    expiry-date: uint,
    permit-type: (string-ascii 50),
    active: bool
  }
)

;; Compliance tracking
(define-map compliance-history
  { site-id: uint, inspection-id: uint }
  {
    inspector: principal,
    inspection-date: uint,
    compliance-score: uint,
    violations: (list 5 (string-ascii 200)),
    corrective-actions: (list 5 (string-ascii 200)),
    next-inspection: uint
  }
)

;; Site operator permissions
(define-map operator-permissions
  { operator: principal, site-id: uint }
  { authorized: bool, authorization-date: uint, authorizer: principal }
)

;; Read-only functions

;; Get contract owner
(define-read-only (get-contract-owner)
  (var-get contract-owner)
)

;; Get total number of registered sites
(define-read-only (get-site-count)
  (var-get site-counter)
)

;; Get mining site details
(define-read-only (get-mining-site (site-id uint))
  (map-get? mining-sites { site-id: site-id })
)

;; Get site ownership information
(define-read-only (get-site-ownership (site-id uint))
  (map-get? site-ownership { site-id: site-id })
)

;; Get environmental monitoring data
(define-read-only (get-environmental-data (site-id uint) (measurement-date uint))
  (map-get? environmental-monitoring { site-id: site-id, measurement-date: measurement-date })
)

;; Get permit information
(define-read-only (get-permit-info (permit-id (string-ascii 50)))
  (map-get? permit-registry { permit-id: permit-id })
)

;; Get compliance history
(define-read-only (get-compliance-record (site-id uint) (inspection-id uint))
  (map-get? compliance-history { site-id: site-id, inspection-id: inspection-id })
)

;; Check if site is active
(define-read-only (is-site-active (site-id uint))
  (match (get-mining-site site-id)
    site-data (is-eq (get status site-data) STATUS-ACTIVE)
    false
  )
)

;; Check if permit is valid
(define-read-only (is-permit-valid (permit-id (string-ascii 50)))
  (match (get-permit-info permit-id)
    permit-data (and 
                  (get active permit-data)
                  (> (get expiry-date permit-data) stacks-block-height)
                )
    false
  )
)

;; Validation functions

;; Validate coordinates (simplified validation)
(define-private (is-valid-coordinates (lat int) (lon int))
  (and 
    (and (>= lat -90) (<= lat 90))
    (and (>= lon -180) (<= lon 180))
  )
)

;; Validate environmental baseline values
(define-private (is-valid-baseline (water-ph uint) (soil-contamination uint) 
                                    (air-quality uint) (biodiversity uint))
  (and
    (and (>= water-ph u0) (<= water-ph u140))    ;; pH * 10 (0.0-14.0)
    (and (>= soil-contamination u0) (<= soil-contamination u1000))
    (and (>= air-quality u0) (<= air-quality u500))
    (and (>= biodiversity u0) (<= biodiversity u100))
  )
)

;; Authorization checks
(define-private (is-authorized-owner (site-id uint))
  (match (get-mining-site site-id)
    site-data (is-eq (get owner site-data) tx-sender)
    false
  )
)

(define-private (is-authorized-operator (site-id uint))
  (match (map-get? operator-permissions { operator: tx-sender, site-id: site-id })
    permission-data (get authorized permission-data)
    false
  )
)

(define-private (is-contract-owner)
  (is-eq tx-sender (var-get contract-owner))
)

;; Public functions

;; Register a new mining site
(define-public (register-mining-site 
                (site-name (string-ascii 100))
                (latitude int)
                (longitude int)
                (permit-id (string-ascii 50))
                (permit-expiry uint)
                (water-ph uint)
                (soil-contamination uint)
                (air-quality-index uint)
                (biodiversity-score uint)
                (production-capacity uint)
                (mineral-types (list 10 (string-ascii 30))))
  (let 
    (
      (new-site-id (+ (var-get site-counter) u1))
    )
    ;; Validate inputs
    (asserts! (is-valid-coordinates latitude longitude) ERR-INVALID-COORDINATES)
    (asserts! (is-valid-baseline water-ph soil-contamination air-quality-index biodiversity-score) ERR-INVALID-BASELINE)
    (asserts! (> permit-expiry stacks-block-height) ERR-PERMIT-EXPIRED)
    (asserts! (> (len site-name) u0) ERR-INVALID-PERMIT)
    
    ;; Check if site already exists (simplified check)
    (asserts! (is-none (get-mining-site new-site-id)) ERR-SITE-ALREADY-EXISTS)
    
    ;; Create mining site record
    (map-set mining-sites
      { site-id: new-site-id }
      {
        owner: tx-sender,
        operator: tx-sender,
        site-name: site-name,
        latitude: latitude,
        longitude: longitude,
        permit-id: permit-id,
        permit-expiry: permit-expiry,
        status: STATUS-PENDING,
        registration-height: stacks-block-height,
        environmental-baseline: {
          water-ph: water-ph,
          soil-contamination: soil-contamination,
          air-quality-index: air-quality-index,
          biodiversity-score: biodiversity-score
        },
        production-capacity: production-capacity,
        mineral-types: mineral-types
      }
    )
    
    ;; Set ownership record
    (map-set site-ownership
      { site-id: new-site-id }
      { owner: tx-sender, verified: false, verification-date: u0 }
    )
    
    ;; Register permit
    (map-set permit-registry
      { permit-id: permit-id }
      {
        site-id: new-site-id,
        issuing-authority: "Environmental Protection Agency",
        issue-date: stacks-block-height,
        expiry-date: permit-expiry,
        permit-type: "Mining Operation License",
        active: true
      }
    )
    
    ;; Update counter
    (var-set site-counter new-site-id)
    
    (ok new-site-id)
  )
)

;; Update site status (owner or contract owner only)
(define-public (update-site-status (site-id uint) (new-status uint))
  (begin
    (asserts! (or (is-authorized-owner site-id) (is-contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (get-mining-site site-id)) ERR-SITE-NOT-FOUND)
    (asserts! (<= new-status u3) (err u108)) ;; Invalid status
    
    (match (get-mining-site site-id)
      site-data 
        (begin
          (map-set mining-sites
            { site-id: site-id }
            (merge site-data { status: new-status })
          )
          (ok true)
        )
      ERR-SITE-NOT-FOUND
    )
  )
)

;; Add environmental monitoring data
(define-public (add-environmental-monitoring
                (site-id uint)
                (water-ph uint)
                (soil-contamination uint)
                (air-quality-index uint)
                (biodiversity-score uint))
  (begin
    (asserts! (or (is-authorized-owner site-id) (is-authorized-operator site-id)) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (get-mining-site site-id)) ERR-SITE-NOT-FOUND)
    (asserts! (is-valid-baseline water-ph soil-contamination air-quality-index biodiversity-score) ERR-INVALID-BASELINE)
    
    (map-set environmental-monitoring
      { site-id: site-id, measurement-date: stacks-block-height }
      {
        water-ph: water-ph,
        soil-contamination: soil-contamination,
        air-quality-index: air-quality-index,
        biodiversity-score: biodiversity-score,
        reporter: tx-sender,
        verified: false
      }
    )
    
    (ok true)
  )
)

;; Verify site ownership (contract owner only)
(define-public (verify-site-ownership (site-id uint))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (get-mining-site site-id)) ERR-SITE-NOT-FOUND)
    
    (match (get-site-ownership site-id)
      ownership-data
        (begin
          (map-set site-ownership
            { site-id: site-id }
            (merge ownership-data { verified: true, verification-date: stacks-block-height })
          )
          (ok true)
        )
      ERR-SITE-NOT-FOUND
    )
  )
)

;; Authorize site operator
(define-public (authorize-operator (operator principal) (site-id uint))
  (begin
    (asserts! (is-authorized-owner site-id) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (get-mining-site site-id)) ERR-SITE-NOT-FOUND)
    
    (map-set operator-permissions
      { operator: operator, site-id: site-id }
      { authorized: true, authorization-date: stacks-block-height, authorizer: tx-sender }
    )
    
    (ok true)
  )
)

;; Add compliance inspection record (contract owner only)
(define-public (add-compliance-record
                (site-id uint)
                (inspection-id uint)
                (compliance-score uint)
                (violations (list 5 (string-ascii 200)))
                (corrective-actions (list 5 (string-ascii 200)))
                (next-inspection uint))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (get-mining-site site-id)) ERR-SITE-NOT-FOUND)
    (asserts! (<= compliance-score u100) (err u109)) ;; Invalid compliance score
    
    (map-set compliance-history
      { site-id: site-id, inspection-id: inspection-id }
      {
        inspector: tx-sender,
        inspection-date: stacks-block-height,
        compliance-score: compliance-score,
        violations: violations,
        corrective-actions: corrective-actions,
        next-inspection: next-inspection
      }
    )
    
    (ok true)
  )
)

;; Transfer site ownership
(define-public (transfer-site-ownership (site-id uint) (new-owner principal))
  (begin
    (asserts! (is-authorized-owner site-id) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (get-mining-site site-id)) ERR-SITE-NOT-FOUND)
    
    (match (get-mining-site site-id)
      site-data
        (begin
          ;; Update site owner
          (map-set mining-sites
            { site-id: site-id }
            (merge site-data { owner: new-owner })
          )
          
          ;; Update ownership record (unverified after transfer)
          (map-set site-ownership
            { site-id: site-id }
            { owner: new-owner, verified: false, verification-date: u0 }
          )
          
          (ok true)
        )
      ERR-SITE-NOT-FOUND
    )
  )
)

;; Emergency site closure (contract owner only)
(define-public (emergency-closure (site-id uint))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (get-mining-site site-id)) ERR-SITE-NOT-FOUND)
    
    (update-site-status site-id STATUS-SUSPENDED)
  )
)

;; title: extraction-site-registry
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

