;; Renewable Energy Registry Contract
;; Manages renewable energy certificates with automatic verification

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_CERTIFICATE (err u101))
(define-constant ERR_CERTIFICATE_EXISTS (err u102))
(define-constant ERR_CERTIFICATE_NOT_FOUND (err u103))
(define-constant ERR_INVALID_ENERGY_TYPE (err u104))

;; Data Maps
(define-map certificates
  { certificate-id: uint }
  {
    generator: principal,
    energy-type: (string-ascii 50),
    energy-amount: uint, ;; in MWh
    generation-date: uint,
    verified: bool,
    issued-date: uint,
    status: (string-ascii 20) ;; "active", "retired", "traded"
  }
)

(define-map verified-generators
  { generator: principal }
  {
    name: (string-ascii 100),
    capacity: uint,
    location: (string-ascii 100),
    energy-types: (list 10 (string-ascii 50)),
    verified-date: uint
  }
)

;; Data Variables
(define-data-var next-certificate-id uint u1)
(define-data-var total-certificates uint u0)
(define-data-var total-energy-generated uint u0)

;; Private Functions
(define-private (is-valid-energy-type (energy-type (string-ascii 50)))
  (or
    (is-eq energy-type "solar")
    (is-eq energy-type "wind")
    (is-eq energy-type "hydro")
    (is-eq energy-type "geothermal")
    (is-eq energy-type "biomass")
  )
)

(define-private (increment-certificate-id)
  (let ((current-id (var-get next-certificate-id)))
    (var-set next-certificate-id (+ current-id u1))
    current-id
  )
)

;; Public Functions

;; Register a verified renewable energy generator
(define-public (register-generator 
  (name (string-ascii 100))
  (capacity uint)
  (location (string-ascii 100))
  (energy-types (list 10 (string-ascii 50)))
)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (map-set verified-generators
      { generator: tx-sender }
      {
        name: name,
        capacity: capacity,
        location: location,
        energy-types: energy-types,
        verified-date: stacks-block-height
      }
    )
    (ok true)
  )
)

;; Issue a renewable energy certificate
(define-public (issue-certificate
  (energy-type (string-ascii 50))
  (energy-amount uint)
  (generation-date uint)
)
  (let
    (
      (certificate-id (increment-certificate-id))
      (generator-info (map-get? verified-generators { generator: tx-sender }))
    )
    (asserts! (is-some generator-info) ERR_UNAUTHORIZED)
    (asserts! (is-valid-energy-type energy-type) ERR_INVALID_ENERGY_TYPE)
    (asserts! (> energy-amount u0) ERR_INVALID_CERTIFICATE)
    
    (map-set certificates
      { certificate-id: certificate-id }
      {
        generator: tx-sender,
        energy-type: energy-type,
        energy-amount: energy-amount,
        generation-date: generation-date,
        verified: true,
        issued-date: stacks-block-height,
        status: "active"
      }
    )
    
    (var-set total-certificates (+ (var-get total-certificates) u1))
    (var-set total-energy-generated (+ (var-get total-energy-generated) energy-amount))
    
    (ok certificate-id)
  )
)

;; Update certificate status (for trading/retirement)
(define-public (update-certificate-status
  (certificate-id uint)
  (new-status (string-ascii 20))
)
  (let
    ((certificate (map-get? certificates { certificate-id: certificate-id })))
    (asserts! (is-some certificate) ERR_CERTIFICATE_NOT_FOUND)
    
    (let ((cert-data (unwrap-panic certificate)))
      (asserts! (is-eq (get generator cert-data) tx-sender) ERR_UNAUTHORIZED)
      
      (map-set certificates
        { certificate-id: certificate-id }
        (merge cert-data { status: new-status })
      )
      
      (ok true)
    )
  )
)

;; Read-only Functions

;; Get certificate details
(define-read-only (get-certificate (certificate-id uint))
  (map-get? certificates { certificate-id: certificate-id })
)

;; Get generator info
(define-read-only (get-generator-info (generator principal))
  (map-get? verified-generators { generator: generator })
)

;; Get total statistics
(define-read-only (get-total-stats)
  {
    total-certificates: (var-get total-certificates),
    total-energy-generated: (var-get total-energy-generated),
    next-certificate-id: (var-get next-certificate-id)
  }
)
