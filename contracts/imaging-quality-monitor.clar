;; title: imaging-quality-monitor
;; version: 1.0.0
;; summary: Monitor radiology equipment quality and radiation safety
;; description: Track equipment calibration, radiation doses, image quality, and compliance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-params (err u104))
(define-constant err-equipment-not-active (err u105))
(define-constant err-dose-exceeded (err u108))
(define-constant err-calibration-overdue (err u109))

;; Data Variables
(define-data-var facility-count uint u0)
(define-data-var equipment-count uint u0)
(define-data-var exam-count uint u0)
(define-data-var calibration-count uint u0)
(define-data-var quality-assessment-count uint u0)

;; Facility registry
(define-map facilities
  uint
  {
    facility-id: uint,
    owner: principal,
    name: (string-ascii 100),
    accreditation-number: (string-ascii 50),
    registered-at: uint,
    active: bool,
    equipment-count: uint
  }
)

;; Equipment registry
(define-map equipment
  uint
  {
    equipment-id: uint,
    facility-id: uint,
    modality: (string-ascii 20),
    manufacturer: (string-ascii 50),
    model: (string-ascii 50),
    serial-number: (string-ascii 50),
    installation-date: uint,
    last-calibration: uint,
    next-calibration: uint,
    active: bool,
    total-exams: uint
  }
)

;; Radiation dose records
(define-map radiation-doses
  uint
  {
    exam-id: uint,
    equipment-id: uint,
    patient-id: (string-ascii 50),
    exam-type: (string-ascii 50),
    exam-date: uint,
    dose-value: uint,
    dose-unit: (string-ascii 10),
    within-reference: bool,
    recorded-by: principal
  }
)

;; Equipment calibration records
(define-map calibrations
  uint
  {
    calibration-id: uint,
    equipment-id: uint,
    calibration-date: uint,
    next-due-date: uint,
    performed-by: (string-ascii 100),
    certification-number: (string-ascii 50),
    results-hash: (string-ascii 64),
    passed: bool
  }
)

;; Image quality assessments
(define-map quality-assessments
  uint
  {
    assessment-id: uint,
    equipment-id: uint,
    assessment-date: uint,
    resolution-score: uint,
    contrast-score: uint,
    noise-score: uint,
    artifact-score: uint,
    overall-score: uint,
    meets-standards: bool,
    assessed-by: principal
  }
)

;; Equipment performance metrics
(define-map equipment-metrics
  uint
  {
    equipment-id: uint,
    total-exams: uint,
    average-dose: uint,
    dose-alerts: uint,
    last-quality-score: uint,
    calibration-status: (string-ascii 20),
    uptime-percentage: uint
  }
)

;; Dose reference levels by exam type
(define-map dose-reference-levels
  (string-ascii 50)
  {
    exam-type: (string-ascii 50),
    reference-dose: uint,
    max-dose: uint,
    dose-unit: (string-ascii 10)
  }
)

;; Public Functions

;; Register a medical facility
(define-public (register-facility
    (name (string-ascii 100))
    (accreditation-number (string-ascii 50))
  )
  (let
    (
      (current-count (var-get facility-count))
      (new-facility-id (+ current-count u1))
    )
    (asserts! (> (len name) u0) err-invalid-params)
    
    (map-set facilities new-facility-id {
      facility-id: new-facility-id,
      owner: tx-sender,
      name: name,
      accreditation-number: accreditation-number,
      registered-at: block-height,
      active: true,
      equipment-count: u0
    })
    
    (var-set facility-count new-facility-id)
    (ok new-facility-id)
  )
)

;; Register imaging equipment
(define-public (register-equipment
    (facility-id uint)
    (modality (string-ascii 20))
    (manufacturer (string-ascii 50))
    (model (string-ascii 50))
    (serial-number (string-ascii 50))
    (installation-date uint)
  )
  (let
    (
      (current-count (var-get equipment-count))
      (new-equipment-id (+ current-count u1))
    )
    (asserts! (is-facility-owner facility-id tx-sender) err-unauthorized)
    (asserts! (> (len serial-number) u0) err-invalid-params)
    
    (map-set equipment new-equipment-id {
      equipment-id: new-equipment-id,
      facility-id: facility-id,
      modality: modality,
      manufacturer: manufacturer,
      model: model,
      serial-number: serial-number,
      installation-date: installation-date,
      last-calibration: u0,
      next-calibration: (+ block-height u5000),
      active: true,
      total-exams: u0
    })
    
    (map-set equipment-metrics new-equipment-id {
      equipment-id: new-equipment-id,
      total-exams: u0,
      average-dose: u0,
      dose-alerts: u0,
      last-quality-score: u0,
      calibration-status: "pending",
      uptime-percentage: u100
    })
    
    ;; Update facility equipment count
    (match (map-get? facilities facility-id)
      facility-data
        (map-set facilities facility-id
          (merge facility-data { equipment-count: (+ (get equipment-count facility-data) u1) })
        )
      false
    )
    
    (var-set equipment-count new-equipment-id)
    (ok new-equipment-id)
  )
)

;; Record radiation dose
(define-public (record-radiation-dose
    (equipment-id uint)
    (patient-id (string-ascii 50))
    (exam-type (string-ascii 50))
    (dose-value uint)
    (dose-unit (string-ascii 10))
  )
  (let
    (
      (current-count (var-get exam-count))
      (new-exam-id (+ current-count u1))
      (reference-level (map-get? dose-reference-levels exam-type))
    )
    ;; Verify equipment exists and is active
    (asserts! (is-equipment-active equipment-id) err-equipment-not-active)
    
    (let
      (
        (within-reference
          (match reference-level
            ref (< dose-value (get max-dose ref))
            true
          )
        )
      )
      
      (map-set radiation-doses new-exam-id {
        exam-id: new-exam-id,
        equipment-id: equipment-id,
        patient-id: patient-id,
        exam-type: exam-type,
        exam-date: block-height,
        dose-value: dose-value,
        dose-unit: dose-unit,
        within-reference: within-reference,
        recorded-by: tx-sender
      })
      
      ;; Update equipment metrics
      (match (map-get? equipment-metrics equipment-id)
        metrics
          (map-set equipment-metrics equipment-id
            (merge metrics {
              total-exams: (+ (get total-exams metrics) u1),
              dose-alerts: (if within-reference (get dose-alerts metrics) (+ (get dose-alerts metrics) u1))
            })
          )
        false
      )
      
      ;; Update equipment exam count
      (match (map-get? equipment equipment-id)
        equip-data
          (map-set equipment equipment-id
            (merge equip-data { total-exams: (+ (get total-exams equip-data) u1) })
          )
        false
      )
      
      (var-set exam-count new-exam-id)
      (ok new-exam-id)
    )
  )
)

;; Record equipment calibration
(define-public (record-calibration
    (equipment-id uint)
    (performed-by (string-ascii 100))
    (certification-number (string-ascii 50))
    (results-hash (string-ascii 64))
    (passed bool)
    (next-due-blocks uint)
  )
  (let
    (
      (current-count (var-get calibration-count))
      (new-calibration-id (+ current-count u1))
    )
    (asserts! (is-equipment-active equipment-id) err-equipment-not-active)
    
    (map-set calibrations new-calibration-id {
      calibration-id: new-calibration-id,
      equipment-id: equipment-id,
      calibration-date: block-height,
      next-due-date: (+ block-height next-due-blocks),
      performed-by: performed-by,
      certification-number: certification-number,
      results-hash: results-hash,
      passed: passed
    })
    
    ;; Update equipment calibration dates
    (match (map-get? equipment equipment-id)
      equip-data
        (map-set equipment equipment-id
          (merge equip-data {
            last-calibration: block-height,
            next-calibration: (+ block-height next-due-blocks)
          })
        )
      false
    )
    
    ;; Update metrics
    (match (map-get? equipment-metrics equipment-id)
      metrics
        (map-set equipment-metrics equipment-id
          (merge metrics {
            calibration-status: (if passed "current" "failed")
          })
        )
      false
    )
    
    (var-set calibration-count new-calibration-id)
    (ok new-calibration-id)
  )
)

;; Record image quality assessment
(define-public (assess-image-quality
    (equipment-id uint)
    (resolution-score uint)
    (contrast-score uint)
    (noise-score uint)
    (artifact-score uint)
  )
  (let
    (
      (current-count (var-get quality-assessment-count))
      (new-assessment-id (+ current-count u1))
      (overall-score (/ (+ resolution-score contrast-score noise-score artifact-score) u4))
      (meets-standards (>= overall-score u70))
    )
    (asserts! (is-equipment-active equipment-id) err-equipment-not-active)
    (asserts! (<= resolution-score u100) err-invalid-params)
    (asserts! (<= contrast-score u100) err-invalid-params)
    
    (map-set quality-assessments new-assessment-id {
      assessment-id: new-assessment-id,
      equipment-id: equipment-id,
      assessment-date: block-height,
      resolution-score: resolution-score,
      contrast-score: contrast-score,
      noise-score: noise-score,
      artifact-score: artifact-score,
      overall-score: overall-score,
      meets-standards: meets-standards,
      assessed-by: tx-sender
    })
    
    ;; Update equipment metrics
    (match (map-get? equipment-metrics equipment-id)
      metrics
        (map-set equipment-metrics equipment-id
          (merge metrics { last-quality-score: overall-score })
        )
      false
    )
    
    (var-set quality-assessment-count new-assessment-id)
    (ok new-assessment-id)
  )
)

;; Set dose reference level
(define-public (set-dose-reference
    (exam-type (string-ascii 50))
    (reference-dose uint)
    (max-dose uint)
    (dose-unit (string-ascii 10))
  )
  (begin
    (asserts! (> reference-dose u0) err-invalid-params)
    (asserts! (> max-dose reference-dose) err-invalid-params)
    
    (map-set dose-reference-levels exam-type {
      exam-type: exam-type,
      reference-dose: reference-dose,
      max-dose: max-dose,
      dose-unit: dose-unit
    })
    
    (ok true)
  )
)

;; Read-only Functions

(define-read-only (get-facility (facility-id uint))
  (ok (map-get? facilities facility-id))
)

(define-read-only (get-equipment (equipment-id uint))
  (ok (map-get? equipment equipment-id))
)

(define-read-only (get-radiation-dose (exam-id uint))
  (ok (map-get? radiation-doses exam-id))
)

(define-read-only (get-calibration (calibration-id uint))
  (ok (map-get? calibrations calibration-id))
)

(define-read-only (get-quality-assessment (assessment-id uint))
  (ok (map-get? quality-assessments assessment-id))
)

(define-read-only (get-equipment-metrics (equipment-id uint))
  (ok (map-get? equipment-metrics equipment-id))
)

(define-read-only (get-dose-reference (exam-type (string-ascii 50)))
  (ok (map-get? dose-reference-levels exam-type))
)

(define-read-only (check-calibration-status (equipment-id uint))
  (match (map-get? equipment equipment-id)
    equip-data
      (ok {
        is-current: (< block-height (get next-calibration equip-data)),
        last-calibration: (get last-calibration equip-data),
        next-calibration: (get next-calibration equip-data)
      })
    err-not-found
  )
)

;; Private Functions

(define-private (is-facility-owner (facility-id uint) (caller principal))
  (match (map-get? facilities facility-id)
    facility (is-eq caller (get owner facility))
    false
  )
)

(define-private (is-equipment-active (equipment-id uint))
  (match (map-get? equipment equipment-id)
    equip-data (get active equip-data)
    false
  )
)

