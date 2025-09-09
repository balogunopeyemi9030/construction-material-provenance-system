;; Inspector Management Contract
;; Manages building inspectors and inspection scheduling

(define-constant ERR_NOT_AUTHORIZED (err u401))
(define-constant ERR_INSPECTOR_NOT_FOUND (err u404))
(define-constant ERR_INSPECTION_NOT_FOUND (err u405))
(define-constant ERR_INVALID_INPUT (err u400))
(define-constant ERR_INVALID_STATUS (err u406))
(define-constant ERR_CONTRACT_PAUSED (err u407))
(define-constant ERR_NOT_AVAILABLE (err u408))

;; Inspection status constants
(define-constant STATUS_SCHEDULED "scheduled")
(define-constant STATUS_IN_PROGRESS "in-progress")
(define-constant STATUS_COMPLETED "completed")
(define-constant STATUS_FAILED "failed")
(define-constant STATUS_CANCELLED "cancelled")

;; Inspector specializations
(define-constant SPEC_STRUCTURAL "structural")
(define-constant SPEC_ELECTRICAL "electrical")
(define-constant SPEC_PLUMBING "plumbing")
(define-constant SPEC_MECHANICAL "mechanical")
(define-constant SPEC_FIRE_SAFETY "fire-safety")

(define-data-var contract-owner principal tx-sender)
(define-data-var contract-paused bool false)
(define-data-var next-inspector-id uint u1)
(define-data-var next-inspection-id uint u1)
(define-data-var total-inspectors uint u0)
(define-data-var total-inspections uint u0)

;; Inspector data structure
(define-map inspectors
  uint
  {
    wallet: principal,
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    specializations: (list 5 (string-ascii 50)),
    contact-info: (string-ascii 200),
    is-active: bool,
    is-available: bool,
    rating-sum: uint,
    rating-count: uint,
    total-inspections: uint,
    joined-date: uint
  }
)

;; Inspection data structure
(define-map inspections
  uint
  {
    permit-id: uint,
    inspector-id: uint,
    property-address: (string-ascii 200),
    inspection-type: (string-ascii 50),
    scheduled-date: uint,
    scheduled-time: (string-ascii 20),
    status: (string-ascii 20),
    result: (optional (string-ascii 20)),
    notes: (string-ascii 500),
    violations: (list 10 (string-ascii 200)),
    photos: (list 5 (string-ascii 200)),
    completion-date: (optional uint),
    follow-up-required: bool
  }
)

;; Inspector wallet to ID mapping
(define-map inspector-wallets principal uint)

;; Inspector schedules
(define-map inspector-schedule uint (list 30 uint)) ;; inspector-id -> list of inspection dates

;; Permit inspections mapping
(define-map permit-inspections uint (list 10 uint))

;; Inspection ratings
(define-map inspection-ratings uint {
  rater: principal,
  rating: uint,
  feedback: (string-ascii 300),
  date: uint
})

(define-data-var next-rating-id uint u1)

;; Read-only functions
(define-read-only (get-inspector (inspector-id uint))
  (ok (map-get? inspectors inspector-id))
)

(define-read-only (get-inspector-by-wallet (wallet principal))
  (match (map-get? inspector-wallets wallet)
    inspector-id (get-inspector inspector-id)
    (err ERR_INSPECTOR_NOT_FOUND)
  )
)

(define-read-only (get-inspection (inspection-id uint))
  (ok (map-get? inspections inspection-id))
)

(define-read-only (get-permit-inspections (permit-id uint))
  (ok (default-to (list) (map-get? permit-inspections permit-id)))
)

(define-read-only (get-inspector-schedule (inspector-id uint))
  (ok (default-to (list) (map-get? inspector-schedule inspector-id)))
)

(define-read-only (get-contract-stats)
  (ok {
    total-inspectors: (var-get total-inspectors),
    total-inspections: (var-get total-inspections),
    next-inspector-id: (var-get next-inspector-id),
    next-inspection-id: (var-get next-inspection-id),
    is-paused: (var-get contract-paused)
  })
)

(define-read-only (get-inspector-rating (inspector-id uint))
  (match (map-get? inspectors inspector-id)
    inspector-data 
      (let (
        (sum (get rating-sum inspector-data))
        (count (get rating-count inspector-data))
      )
        (if (> count u0)
          (ok (/ sum count))
          (ok u0)
        )
      )
    (err ERR_INSPECTOR_NOT_FOUND)
  )
)

;; Private functions
(define-private (is-contract-owner)
  (is-eq tx-sender (var-get contract-owner))
)

(define-private (is-contract-active)
  (not (var-get contract-paused))
)

(define-private (is-inspector (inspector-id uint))
  (match (map-get? inspectors inspector-id)
    inspector-data (is-eq tx-sender (get wallet inspector-data))
    false
  )
)

(define-private (add-inspection-to-permit (permit-id uint) (inspection-id uint))
  (let (
    (current-inspections (default-to (list) (map-get? permit-inspections permit-id)))
  )
    (map-set permit-inspections permit-id 
      (unwrap! (as-max-len? (append current-inspections inspection-id) u10) ERR_INVALID_INPUT))
    (ok true)
  )
)

;; Public functions
(define-public (register-inspector
  (name (string-ascii 100))
  (license-number (string-ascii 50))
  (specializations (list 5 (string-ascii 50)))
  (contact-info (string-ascii 200))
)
  (let (
    (inspector-id (var-get next-inspector-id))
  )
    (asserts! (is-contract-active) ERR_CONTRACT_PAUSED)
    (asserts! (> (len name) u0) ERR_INVALID_INPUT)
    (asserts! (> (len license-number) u0) ERR_INVALID_INPUT)
    (asserts! (> (len specializations) u0) ERR_INVALID_INPUT)
    (asserts! (is-none (map-get? inspector-wallets tx-sender)) ERR_INVALID_INPUT)
    
    ;; Create inspector record
    (map-set inspectors inspector-id {
      wallet: tx-sender,
      name: name,
      license-number: license-number,
      specializations: specializations,
      contact-info: contact-info,
      is-active: true,
      is-available: true,
      rating-sum: u0,
      rating-count: u0,
      total-inspections: u0,
      joined-date: block-height
    })
    
    ;; Map wallet to inspector ID
    (map-set inspector-wallets tx-sender inspector-id)
    
    ;; Update counters
    (var-set next-inspector-id (+ inspector-id u1))
    (var-set total-inspectors (+ (var-get total-inspectors) u1))
    
    (ok inspector-id)
  )
)

(define-public (schedule-inspection
  (permit-id uint)
  (inspector-id uint)
  (property-address (string-ascii 200))
  (inspection-type (string-ascii 50))
  (scheduled-date uint)
  (scheduled-time (string-ascii 20))
)
  (let (
    (inspection-id (var-get next-inspection-id))
    (inspector-data (unwrap! (map-get? inspectors inspector-id) ERR_INSPECTOR_NOT_FOUND))
  )
    (asserts! (is-contract-active) ERR_CONTRACT_PAUSED)
    (asserts! (get is-active inspector-data) ERR_NOT_AVAILABLE)
    (asserts! (get is-available inspector-data) ERR_NOT_AVAILABLE)
    (asserts! (> scheduled-date block-height) ERR_INVALID_INPUT)
    
    ;; Create inspection record
    (map-set inspections inspection-id {
      permit-id: permit-id,
      inspector-id: inspector-id,
      property-address: property-address,
      inspection-type: inspection-type,
      scheduled-date: scheduled-date,
      scheduled-time: scheduled-time,
      status: STATUS_SCHEDULED,
      result: none,
      notes: "",
      violations: (list),
      photos: (list),
      completion-date: none,
      follow-up-required: false
    })
    
    ;; Add to inspector's schedule
    (let (
      (current-schedule (default-to (list) (map-get? inspector-schedule inspector-id)))
    )
      (map-set inspector-schedule inspector-id 
        (unwrap! (as-max-len? (append current-schedule scheduled-date) u30) ERR_INVALID_INPUT))
    )
    
    ;; Link to permit
    (try! (add-inspection-to-permit permit-id inspection-id))
    
    ;; Update counters
    (var-set next-inspection-id (+ inspection-id u1))
    (var-set total-inspections (+ (var-get total-inspections) u1))
    
    (ok inspection-id)
  )
)

(define-public (start-inspection (inspection-id uint))
  (let (
    (inspection-data (unwrap! (map-get? inspections inspection-id) ERR_INSPECTION_NOT_FOUND))
  )
    (asserts! (is-contract-active) ERR_CONTRACT_PAUSED)
    (asserts! (is-inspector (get inspector-id inspection-data)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status inspection-data) STATUS_SCHEDULED) ERR_INVALID_STATUS)
    
    (map-set inspections inspection-id 
      (merge inspection-data { status: STATUS_IN_PROGRESS })
    )
    (ok true)
  )
)

(define-public (complete-inspection
  (inspection-id uint)
  (result (string-ascii 20))
  (notes (string-ascii 500))
  (violations (list 10 (string-ascii 200)))
  (photos (list 5 (string-ascii 200)))
  (follow-up-required bool)
)
  (let (
    (inspection-data (unwrap! (map-get? inspections inspection-id) ERR_INSPECTION_NOT_FOUND))
    (inspector-data (unwrap! (map-get? inspectors (get inspector-id inspection-data)) ERR_INSPECTOR_NOT_FOUND))
  )
    (asserts! (is-contract-active) ERR_CONTRACT_PAUSED)
    (asserts! (is-inspector (get inspector-id inspection-data)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status inspection-data) STATUS_IN_PROGRESS) ERR_INVALID_STATUS)
    
    ;; Update inspection record
    (map-set inspections inspection-id 
      (merge inspection-data {
        status: STATUS_COMPLETED,
        result: (some result),
        notes: notes,
        violations: violations,
        photos: photos,
        completion-date: (some block-height),
        follow-up-required: follow-up-required
      })
    )
    
    ;; Update inspector stats
    (map-set inspectors (get inspector-id inspection-data)
      (merge inspector-data {
        total-inspections: (+ (get total-inspections inspector-data) u1)
      })
    )
    
    (ok true)
  )
)

(define-public (rate-inspection
  (inspection-id uint)
  (rating uint)
  (feedback (string-ascii 300))
)
  (let (
    (inspection-data (unwrap! (map-get? inspections inspection-id) ERR_INSPECTION_NOT_FOUND))
    (inspector-data (unwrap! (map-get? inspectors (get inspector-id inspection-data)) ERR_INSPECTOR_NOT_FOUND))
    (rating-id (var-get next-rating-id))
  )
    (asserts! (is-contract-active) ERR_CONTRACT_PAUSED)
    (asserts! (is-eq (get status inspection-data) STATUS_COMPLETED) ERR_INVALID_STATUS)
    (asserts! (and (>= rating u1) (<= rating u5)) ERR_INVALID_INPUT)
    
    ;; Record rating
    (map-set inspection-ratings rating-id {
      rater: tx-sender,
      rating: rating,
      feedback: feedback,
      date: block-height
    })
    
    ;; Update inspector rating
    (map-set inspectors (get inspector-id inspection-data)
      (merge inspector-data {
        rating-sum: (+ (get rating-sum inspector-data) rating),
        rating-count: (+ (get rating-count inspector-data) u1)
      })
    )
    
    (var-set next-rating-id (+ rating-id u1))
    (ok rating-id)
  )
)

(define-public (toggle-availability)
  (let (
    (inspector-id (unwrap! (map-get? inspector-wallets tx-sender) ERR_INSPECTOR_NOT_FOUND))
    (inspector-data (unwrap! (map-get? inspectors inspector-id) ERR_INSPECTOR_NOT_FOUND))
  )
    (asserts! (is-contract-active) ERR_CONTRACT_PAUSED)
    
    (map-set inspectors inspector-id 
      (merge inspector-data { is-available: (not (get is-available inspector-data)) })
    )
    (ok (not (get is-available inspector-data)))
  )
)

;; Admin functions
(define-public (deactivate-inspector (inspector-id uint))
  (let (
    (inspector-data (unwrap! (map-get? inspectors inspector-id) ERR_INSPECTOR_NOT_FOUND))
  )
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    
    (map-set inspectors inspector-id 
      (merge inspector-data { is-active: false })
    )
    (ok true)
  )
)

(define-public (pause-contract)
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (var-set contract-paused true)
    (ok true)
  )
)

(define-public (unpause-contract)
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (var-set contract-paused false)
    (ok true)
  )
)
