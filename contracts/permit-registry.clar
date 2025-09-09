;; Permit Registry Contract
;; Digital building permit system

(define-constant ERR_NOT_AUTHORIZED (err u401))
(define-constant ERR_PERMIT_NOT_FOUND (err u404))
(define-constant ERR_INVALID_INPUT (err u400))
(define-constant ERR_PERMIT_EXISTS (err u405))
(define-constant ERR_INVALID_STATUS (err u406))
(define-constant ERR_CONTRACT_PAUSED (err u407))
(define-constant ERR_INSUFFICIENT_FEE (err u408))

;; Status constants
(define-constant STATUS_PENDING "pending")
(define-constant STATUS_UNDER_REVIEW "under-review")
(define-constant STATUS_APPROVED "approved")
(define-constant STATUS_DENIED "denied")
(define-constant STATUS_EXPIRED "expired")
(define-constant STATUS_REVOKED "revoked")

;; Permit types
(define-constant TYPE_RESIDENTIAL "residential")
(define-constant TYPE_COMMERCIAL "commercial")
(define-constant TYPE_INDUSTRIAL "industrial")
(define-constant TYPE_RENOVATION "renovation")

(define-data-var contract-owner principal tx-sender)
(define-data-var contract-paused bool false)
(define-data-var next-permit-id uint u1)
(define-data-var total-permits uint u0)
(define-data-var total-fees-collected uint u0)
(define-data-var base-permit-fee uint u1000000) ;; 1 STX

;; Permit data structure
(define-map permits
  uint
  {
    applicant: principal,
    property-address: (string-ascii 200),
    permit-type: (string-ascii 50),
    project-description: (string-ascii 500),
    estimated-value: uint,
    contractor: (optional (string-ascii 100)),
    status: (string-ascii 20),
    application-date: uint,
    approval-date: (optional uint),
    expiry-date: (optional uint),
    fee-paid: uint,
    reviewer: (optional principal),
    conditions: (string-ascii 300)
  }
)

;; Applicant permits mapping
(define-map applicant-permits principal (list 20 uint))

;; Document attachments
(define-map permit-documents uint (list 10 (string-ascii 200)))

;; Fee structure by permit type
(define-map permit-fees (string-ascii 50) uint)

;; Reviewers list
(define-map authorized-reviewers principal bool)

;; Approval history
(define-map approval-history uint {
  reviewer: principal,
  decision: (string-ascii 20),
  comments: (string-ascii 300),
  date: uint
})

;; Read-only functions
(define-read-only (get-permit (permit-id uint))
  (ok (map-get? permits permit-id))
)

(define-read-only (get-applicant-permits (applicant principal))
  (ok (default-to (list) (map-get? applicant-permits applicant)))
)

(define-read-only (get-permit-documents (permit-id uint))
  (ok (default-to (list) (map-get? permit-documents permit-id)))
)

(define-read-only (get-permit-fee (permit-type (string-ascii 50)))
  (ok (default-to (var-get base-permit-fee) (map-get? permit-fees permit-type)))
)

(define-read-only (get-contract-stats)
  (ok {
    total-permits: (var-get total-permits),
    total-fees: (var-get total-fees-collected),
    next-permit-id: (var-get next-permit-id),
    is-paused: (var-get contract-paused)
  })
)

(define-read-only (is-reviewer (reviewer principal))
  (default-to false (map-get? authorized-reviewers reviewer))
)

;; Private functions
(define-private (is-contract-owner)
  (is-eq tx-sender (var-get contract-owner))
)

(define-private (is-contract-active)
  (not (var-get contract-paused))
)

(define-private (add-permit-to-applicant (applicant principal) (permit-id uint))
  (let (
    (current-permits (default-to (list) (map-get? applicant-permits applicant)))
  )
    (map-set applicant-permits applicant 
      (unwrap! (as-max-len? (append current-permits permit-id) u20) ERR_INVALID_INPUT))
    (ok true)
  )
)

(define-private (calculate-permit-fee (permit-type (string-ascii 50)) (estimated-value uint))
  (let (
    (base-fee (default-to (var-get base-permit-fee) (map-get? permit-fees permit-type)))
    (value-fee (/ (* estimated-value u5) u1000)) ;; 0.5% of project value
  )
    (+ base-fee value-fee)
  )
)

;; Public functions
(define-public (apply-for-permit
  (property-address (string-ascii 200))
  (permit-type (string-ascii 50))
  (project-description (string-ascii 500))
  (estimated-value uint)
  (contractor (optional (string-ascii 100)))
  (documents (list 10 (string-ascii 200)))
)
  (let (
    (permit-id (var-get next-permit-id))
    (required-fee (calculate-permit-fee permit-type estimated-value))
  )
    (asserts! (is-contract-active) ERR_CONTRACT_PAUSED)
    (asserts! (> (len property-address) u0) ERR_INVALID_INPUT)
    (asserts! (> estimated-value u0) ERR_INVALID_INPUT)
    (asserts! (>= (stx-get-balance tx-sender) required-fee) ERR_INSUFFICIENT_FEE)
    
    ;; Transfer permit fee
    (try! (stx-transfer? required-fee tx-sender (as-contract tx-sender)))
    
    ;; Create permit record
    (map-set permits permit-id {
      applicant: tx-sender,
      property-address: property-address,
      permit-type: permit-type,
      project-description: project-description,
      estimated-value: estimated-value,
      contractor: contractor,
      status: STATUS_PENDING,
      application-date: block-height,
      approval-date: none,
      expiry-date: none,
      fee-paid: required-fee,
      reviewer: none,
      conditions: ""
    })
    
    ;; Store documents
    (map-set permit-documents permit-id documents)
    
    ;; Add to applicant's permits
    (try! (add-permit-to-applicant tx-sender permit-id))
    
    ;; Update counters
    (var-set next-permit-id (+ permit-id u1))
    (var-set total-permits (+ (var-get total-permits) u1))
    (var-set total-fees-collected (+ (var-get total-fees-collected) required-fee))
    
    (ok permit-id)
  )
)

(define-public (start-review (permit-id uint))
  (let (
    (permit-data (unwrap! (map-get? permits permit-id) ERR_PERMIT_NOT_FOUND))
  )
    (asserts! (is-contract-active) ERR_CONTRACT_PAUSED)
    (asserts! (is-reviewer tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status permit-data) STATUS_PENDING) ERR_INVALID_STATUS)
    
    (map-set permits permit-id 
      (merge permit-data {
        status: STATUS_UNDER_REVIEW,
        reviewer: (some tx-sender)
      })
    )
    (ok true)
  )
)

(define-public (approve-permit (permit-id uint) (conditions (string-ascii 300)) (validity-months uint))
  (let (
    (permit-data (unwrap! (map-get? permits permit-id) ERR_PERMIT_NOT_FOUND))
    (expiry-date (+ block-height (* validity-months u144000))) ;; ~1 month = 144k blocks
  )
    (asserts! (is-contract-active) ERR_CONTRACT_PAUSED)
    (asserts! (is-reviewer tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status permit-data) STATUS_UNDER_REVIEW) ERR_INVALID_STATUS)
    
    (map-set permits permit-id 
      (merge permit-data {
        status: STATUS_APPROVED,
        approval-date: (some block-height),
        expiry-date: (some expiry-date),
        conditions: conditions
      })
    )
    
    ;; Record approval decision
    (map-set approval-history permit-id {
      reviewer: tx-sender,
      decision: STATUS_APPROVED,
      comments: conditions,
      date: block-height
    })
    
    (ok expiry-date)
  )
)

(define-public (deny-permit (permit-id uint) (reason (string-ascii 300)))
  (let (
    (permit-data (unwrap! (map-get? permits permit-id) ERR_PERMIT_NOT_FOUND))
  )
    (asserts! (is-contract-active) ERR_CONTRACT_PAUSED)
    (asserts! (is-reviewer tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status permit-data) STATUS_UNDER_REVIEW) ERR_INVALID_STATUS)
    
    (map-set permits permit-id 
      (merge permit-data { status: STATUS_DENIED })
    )
    
    ;; Record denial decision
    (map-set approval-history permit-id {
      reviewer: tx-sender,
      decision: STATUS_DENIED,
      comments: reason,
      date: block-height
    })
    
    ;; Refund partial fee (50%)
    (let ((refund-amount (/ (get fee-paid permit-data) u2)))
      (try! (as-contract (stx-transfer? refund-amount tx-sender (get applicant permit-data))))
      (ok refund-amount)
    )
  )
)

(define-public (revoke-permit (permit-id uint) (reason (string-ascii 300)))
  (let (
    (permit-data (unwrap! (map-get? permits permit-id) ERR_PERMIT_NOT_FOUND))
  )
    (asserts! (is-contract-active) ERR_CONTRACT_PAUSED)
    (asserts! (is-reviewer tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status permit-data) STATUS_APPROVED) ERR_INVALID_STATUS)
    
    (map-set permits permit-id 
      (merge permit-data { status: STATUS_REVOKED })
    )
    
    ;; Record revocation
    (map-set approval-history permit-id {
      reviewer: tx-sender,
      decision: STATUS_REVOKED,
      comments: reason,
      date: block-height
    })
    
    (ok true)
  )
)

;; Admin functions
(define-public (add-reviewer (reviewer principal))
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (map-set authorized-reviewers reviewer true)
    (ok true)
  )
)

(define-public (set-permit-fee (permit-type (string-ascii 50)) (fee uint))
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (map-set permit-fees permit-type fee)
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

(define-public (withdraw-fees (amount uint))
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (try! (as-contract (stx-transfer? amount tx-sender (var-get contract-owner))))
    (ok true)
  )
)

;; Initialize default fees
(begin
  (map-set permit-fees TYPE_RESIDENTIAL u1000000) ;; 1 STX
  (map-set permit-fees TYPE_COMMERCIAL u2000000) ;; 2 STX
  (map-set permit-fees TYPE_INDUSTRIAL u5000000) ;; 5 STX
  (map-set permit-fees TYPE_RENOVATION u500000) ;; 0.5 STX
  (map-set authorized-reviewers tx-sender true)
)
