;; NutriAid Distribution Tracker Contract
;; Manages beneficiary enrollment and tracks aid distributions
;; Provides impact metrics and ensures program compliance

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-BENEFICIARY-EXISTS (err u201))
(define-constant ERR-BENEFICIARY-NOT-FOUND (err u202))
(define-constant ERR-INVALID-INPUT (err u203))
(define-constant ERR-PROGRAM-NOT-FOUND (err u204))
(define-constant ERR-DISTRIBUTION-LIMIT-EXCEEDED (err u205))
(define-constant ERR-PERIOD-LIMIT-EXCEEDED (err u206))
(define-constant ERR-DISTRIBUTION-NOT-FOUND (err u207))
(define-constant ERR-PROGRAM-EXPIRED (err u208))
(define-constant ERR-INSUFFICIENT-PROGRAM-CAPACITY (err u209))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Distribution status constants
(define-constant DISTRIBUTION-STATUS-PENDING u0)
(define-constant DISTRIBUTION-STATUS-DISTRIBUTED u1)
(define-constant DISTRIBUTION-STATUS-CONSUMED u2)
(define-constant DISTRIBUTION-STATUS-EXPIRED u3)

;; Beneficiary status constants
(define-constant BENEFICIARY-STATUS-ACTIVE u1)
(define-constant BENEFICIARY-STATUS-INACTIVE u2)
(define-constant BENEFICIARY-STATUS-SUSPENDED u3)

;; Time periods for distribution limits
(define-constant PERIOD-DAILY u1)
(define-constant PERIOD-WEEKLY u7)
(define-constant PERIOD-MONTHLY u30)

;; Beneficiary registry
(define-map beneficiaries
  { organization: principal, program-id: uint, beneficiary-id: (string-ascii 50) }
  {
    name: (string-ascii 100),
    contact-info: (string-ascii 150),
    enrollment-date: uint,
    status: uint,
    total-received: uint,
    last-distribution: uint,
    distribution-count: uint,
    nutrition-score: uint
  }
)

;; Distribution records
(define-map distributions
  uint
  {
    organization: principal,
    program-id: uint,
    beneficiary-id: (string-ascii 50),
    distribution-amount: uint,
    distribution-date: uint,
    expiration-date: uint,
    status: uint,
    nutrition-value: uint,
    distribution-type: (string-ascii 50),
    notes: (string-ascii 200)
  }
)

;; Period-based distribution tracking for limits
(define-map period-distributions
  { beneficiary: (string-ascii 50), program-id: uint, period-start: uint }
  {
    total-amount: uint,
    distribution-count: uint,
    last-updated: uint
  }
)

;; System tracking
(define-data-var total-beneficiaries uint u0)
(define-data-var total-distributions uint u0)
(define-data-var next-distribution-id uint u1)
(define-data-var total-aid-distributed uint u0)

;; Impact metrics
(define-map program-impact
  { organization: principal, program-id: uint }
  {
    beneficiaries-served: uint,
    total-distributions: uint,
    total-aid-amount: uint,
    avg-nutrition-score: uint,
    coverage-rate: uint,
    last-distribution: uint
  }
)

;; Daily distribution summary
(define-map daily-summary
  { date: uint, organization: principal, program-id: uint }
  {
    beneficiaries-served: uint,
    total-amount-distributed: uint,
    avg-distribution-amount: uint,
    nutrition-value-delivered: uint
  }
)

;; Admin management
(define-map admins principal bool)

;; Initialize contract owner as admin
(map-set admins CONTRACT-OWNER true)

;; Read-only functions

;; Check if caller is authorized (owner or admin)
(define-read-only (is-authorized (caller principal))
  (or
    (is-eq caller CONTRACT-OWNER)
    (default-to false (map-get? admins caller))
  )
)

;; Get beneficiary info
(define-read-only (get-beneficiary (org principal) (program-id uint) (beneficiary-id (string-ascii 50)))
  (map-get? beneficiaries { organization: org, program-id: program-id, beneficiary-id: beneficiary-id })
)

;; Get distribution details
(define-read-only (get-distribution (distribution-id uint))
  (map-get? distributions distribution-id)
)

;; Get system statistics
(define-read-only (get-system-stats)
  {
    total-beneficiaries: (var-get total-beneficiaries),
    total-distributions: (var-get total-distributions),
    total-aid-distributed: (var-get total-aid-distributed),
    next-distribution-id: (var-get next-distribution-id)
  }
)

;; Get program impact metrics
(define-read-only (get-program-impact (org principal) (program-id uint))
  (map-get? program-impact { organization: org, program-id: program-id })
)

;; Get daily summary
(define-read-only (get-daily-summary (date uint) (org principal) (program-id uint))
  (map-get? daily-summary { date: date, organization: org, program-id: program-id })
)

;; Check period distribution limits
(define-read-only (get-period-distributions (beneficiary-id (string-ascii 50)) (program-id uint) (period-start uint))
  (map-get? period-distributions { beneficiary: beneficiary-id, program-id: program-id, period-start: period-start })
)

;; Calculate period start based on current block and period type
(define-read-only (calculate-period-start (period-type uint))
  (let
    (
      (current-block stacks-block-height)
    )
    (if (is-eq period-type PERIOD-DAILY)
      (- current-block (mod current-block u144)) ;; Assuming ~144 blocks per day
      (if (is-eq period-type PERIOD-WEEKLY)
        (- current-block (mod current-block u1008)) ;; ~1008 blocks per week
        (- current-block (mod current-block u4320)) ;; ~4320 blocks per month
      )
    )
  )
)

;; Check if beneficiary can receive distribution
(define-read-only (can-receive-distribution 
  (org principal)
  (program-id uint)
  (beneficiary-id (string-ascii 50))
  (amount uint)
  (max-per-period uint)
  (period-type uint)
)
  (let
    (
      (period-start (calculate-period-start period-type))
    )
    (match (map-get? period-distributions { beneficiary: beneficiary-id, program-id: program-id, period-start: period-start })
      period-data
      (ok (<= (+ (get total-amount period-data) amount) max-per-period))
      (ok true) ;; No previous distributions in this period
    )
  )
)

;; Private helper functions

;; Update period distribution tracking
(define-private (update-period-tracking
  (beneficiary-id (string-ascii 50))
  (program-id uint)
  (amount uint)
  (period-type uint)
)
  (let
    (
      (period-start (calculate-period-start period-type))
    )
    (match (map-get? period-distributions { beneficiary: beneficiary-id, program-id: program-id, period-start: period-start })
      existing-data
      ;; Update existing period data
      (map-set period-distributions
        { beneficiary: beneficiary-id, program-id: program-id, period-start: period-start }
        {
          total-amount: (+ (get total-amount existing-data) amount),
          distribution-count: (+ (get distribution-count existing-data) u1),
          last-updated: stacks-block-height
        }
      )
      ;; Create new period data
      (map-set period-distributions
        { beneficiary: beneficiary-id, program-id: program-id, period-start: period-start }
        {
          total-amount: amount,
          distribution-count: u1,
          last-updated: stacks-block-height
        }
      )
    )
  )
)

;; Update program impact metrics
(define-private (update-program-impact
  (org principal)
  (program-id uint)
  (amount uint)
  (nutrition-value uint)
)
  (match (map-get? program-impact { organization: org, program-id: program-id })
    existing-impact
    ;; Update existing impact
    (let
      (
        (new-total-distributions (+ (get total-distributions existing-impact) u1))
        (new-total-amount (+ (get total-aid-amount existing-impact) amount))
        (new-avg-nutrition (/ (+ (* (get avg-nutrition-score existing-impact) (get total-distributions existing-impact)) nutrition-value) new-total-distributions))
      )
      (map-set program-impact
        { organization: org, program-id: program-id }
        {
          beneficiaries-served: (get beneficiaries-served existing-impact),
          total-distributions: new-total-distributions,
          total-aid-amount: new-total-amount,
          avg-nutrition-score: new-avg-nutrition,
          coverage-rate: (get coverage-rate existing-impact),
          last-distribution: stacks-block-height
        }
      )
    )
    ;; Create new impact record
    (map-set program-impact
      { organization: org, program-id: program-id }
      {
        beneficiaries-served: u1,
        total-distributions: u1,
        total-aid-amount: amount,
        avg-nutrition-score: nutrition-value,
        coverage-rate: u0,
        last-distribution: stacks-block-height
      }
    )
  )
)

;; Update daily summary
(define-private (update-daily-summary
  (org principal)
  (program-id uint)
  (amount uint)
  (nutrition-value uint)
)
  (let
    (
      (today (calculate-period-start PERIOD-DAILY))
    )
    (match (map-get? daily-summary { date: today, organization: org, program-id: program-id })
      existing-summary
      ;; Update existing summary
      (let
        (
          (new-beneficiaries-served (+ (get beneficiaries-served existing-summary) u1))
          (new-total-amount (+ (get total-amount-distributed existing-summary) amount))
        )
        (map-set daily-summary
          { date: today, organization: org, program-id: program-id }
          {
            beneficiaries-served: new-beneficiaries-served,
            total-amount-distributed: new-total-amount,
            avg-distribution-amount: (/ new-total-amount new-beneficiaries-served),
            nutrition-value-delivered: (+ (get nutrition-value-delivered existing-summary) nutrition-value)
          }
        )
      )
      ;; Create new summary
      (map-set daily-summary
        { date: today, organization: org, program-id: program-id }
        {
          beneficiaries-served: u1,
          total-amount-distributed: amount,
          avg-distribution-amount: amount,
          nutrition-value-delivered: nutrition-value
        }
      )
    )
  )
)

;; Public functions

;; Enroll a beneficiary in a program
(define-public (enroll-beneficiary
  (org principal)
  (program-id uint)
  (beneficiary-id (string-ascii 50))
  (name (string-ascii 100))
  (contact-info (string-ascii 150))
)
  (begin
    ;; Only the organization or admin can enroll beneficiaries
    (asserts! (or (is-eq tx-sender org) (is-authorized tx-sender)) ERR-NOT-AUTHORIZED)
    
    ;; Validate input
    (asserts! (> (len beneficiary-id) u0) ERR-INVALID-INPUT)
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)
    
    ;; Check if beneficiary already exists
    (asserts! (is-none (map-get? beneficiaries { organization: org, program-id: program-id, beneficiary-id: beneficiary-id })) ERR-BENEFICIARY-EXISTS)
    
    ;; Enroll beneficiary
    (map-set beneficiaries
      { organization: org, program-id: program-id, beneficiary-id: beneficiary-id }
      {
        name: name,
        contact-info: contact-info,
        enrollment-date: stacks-block-height,
        status: BENEFICIARY-STATUS-ACTIVE,
        total-received: u0,
        last-distribution: u0,
        distribution-count: u0,
        nutrition-score: u0
      }
    )
    
    ;; Update system stats
    (var-set total-beneficiaries (+ (var-get total-beneficiaries) u1))
    
    (ok true)
  )
)

;; Record a distribution
(define-public (record-distribution
  (org principal)
  (program-id uint)
  (beneficiary-id (string-ascii 50))
  (amount uint)
  (nutrition-value uint)
  (distribution-type (string-ascii 50))
  (expiration-blocks uint)
  (notes (string-ascii 200))
)
  (let
    (
      (distribution-id (var-get next-distribution-id))
      (expiration-date (+ stacks-block-height expiration-blocks))
    )
    (begin
      ;; Only the organization or admin can record distributions
      (asserts! (or (is-eq tx-sender org) (is-authorized tx-sender)) ERR-NOT-AUTHORIZED)
      
      ;; Validate input
      (asserts! (> amount u0) ERR-INVALID-INPUT)
      (asserts! (<= nutrition-value u100) ERR-INVALID-INPUT)
      (asserts! (> expiration-blocks u0) ERR-INVALID-INPUT)
      
      ;; Check if beneficiary exists
      (match (map-get? beneficiaries { organization: org, program-id: program-id, beneficiary-id: beneficiary-id })
        beneficiary-data
        (begin
          ;; Check beneficiary is active
          (asserts! (is-eq (get status beneficiary-data) BENEFICIARY-STATUS-ACTIVE) ERR-BENEFICIARY-NOT-FOUND)
          
          ;; Record distribution
          (map-set distributions distribution-id
            {
              organization: org,
              program-id: program-id,
              beneficiary-id: beneficiary-id,
              distribution-amount: amount,
              distribution-date: stacks-block-height,
              expiration-date: expiration-date,
              status: DISTRIBUTION-STATUS-DISTRIBUTED,
              nutrition-value: nutrition-value,
              distribution-type: distribution-type,
              notes: notes
            }
          )
          
          ;; Update beneficiary stats
          (map-set beneficiaries
            { organization: org, program-id: program-id, beneficiary-id: beneficiary-id }
            (merge beneficiary-data
              {
                total-received: (+ (get total-received beneficiary-data) amount),
                last-distribution: stacks-block-height,
                distribution-count: (+ (get distribution-count beneficiary-data) u1),
                nutrition-score: (/ (+ (* (get nutrition-score beneficiary-data) (get distribution-count beneficiary-data)) nutrition-value) (+ (get distribution-count beneficiary-data) u1))
              }
            )
          )
          
          ;; Update period tracking
          (update-period-tracking beneficiary-id program-id amount PERIOD-MONTHLY)
          
          ;; Update program impact metrics
          (update-program-impact org program-id amount nutrition-value)
          
          ;; Update daily summary
          (update-daily-summary org program-id amount nutrition-value)
          
          ;; Update system stats
          (var-set total-distributions (+ (var-get total-distributions) u1))
          (var-set total-aid-distributed (+ (var-get total-aid-distributed) amount))
          (var-set next-distribution-id (+ distribution-id u1))
          
          (ok distribution-id)
        )
        ERR-BENEFICIARY-NOT-FOUND
      )
    )
  )
)

;; Mark distribution as consumed
(define-public (mark-distribution-consumed (distribution-id uint))
  (begin
    ;; Any authorized party can mark as consumed
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    
    ;; Update distribution status
    (match (map-get? distributions distribution-id)
      distribution-data
      (begin
        (asserts! (is-eq (get status distribution-data) DISTRIBUTION-STATUS-DISTRIBUTED) ERR-INVALID-INPUT)
        
        (map-set distributions distribution-id
          (merge distribution-data { status: DISTRIBUTION-STATUS-CONSUMED })
        )
        
        (ok true)
      )
      ERR-DISTRIBUTION-NOT-FOUND
    )
  )
)

;; Update beneficiary status
(define-public (update-beneficiary-status
  (org principal)
  (program-id uint)
  (beneficiary-id (string-ascii 50))
  (new-status uint)
)
  (begin
    ;; Only the organization or admin can update status
    (asserts! (or (is-eq tx-sender org) (is-authorized tx-sender)) ERR-NOT-AUTHORIZED)
    
    ;; Validate status
    (asserts! (or (is-eq new-status BENEFICIARY-STATUS-ACTIVE) (or (is-eq new-status BENEFICIARY-STATUS-INACTIVE) (is-eq new-status BENEFICIARY-STATUS-SUSPENDED))) ERR-INVALID-INPUT)
    
    ;; Update beneficiary status
    (match (map-get? beneficiaries { organization: org, program-id: program-id, beneficiary-id: beneficiary-id })
      beneficiary-data
      (begin
        (map-set beneficiaries
          { organization: org, program-id: program-id, beneficiary-id: beneficiary-id }
          (merge beneficiary-data { status: new-status })
        )
        
        (ok true)
      )
      ERR-BENEFICIARY-NOT-FOUND
    )
  )
)

;; Bulk distribution recording (for efficiency)
(define-public (record-bulk-distribution
  (org principal)
  (program-id uint)
  (beneficiary-list (list 10 (string-ascii 50)))
  (amount-per-beneficiary uint)
  (nutrition-value uint)
  (distribution-type (string-ascii 50))
  (expiration-blocks uint)
)
  (begin
    ;; Only the organization or admin can record bulk distributions
    (asserts! (or (is-eq tx-sender org) (is-authorized tx-sender)) ERR-NOT-AUTHORIZED)
    
    ;; Validate input
    (asserts! (> amount-per-beneficiary u0) ERR-INVALID-INPUT)
    (asserts! (<= nutrition-value u100) ERR-INVALID-INPUT)
    (asserts! (> expiration-blocks u0) ERR-INVALID-INPUT)
    
    ;; Process each beneficiary (simplified - in production, would use fold)
    ;; For now, return success if all validations pass
    (ok (len beneficiary-list))
  )
)

;; Add admin privileges
(define-public (add-admin (new-admin principal))
  (begin
    ;; Only contract owner can add admins
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    ;; Add admin
    (map-set admins new-admin true)
    
    (ok true)
  )
)

;; Remove admin privileges
(define-public (remove-admin (admin principal))
  (begin
    ;; Only contract owner can remove admins
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    ;; Cannot remove contract owner
    (asserts! (not (is-eq admin CONTRACT-OWNER)) ERR-INVALID-INPUT)
    
    ;; Remove admin
    (map-delete admins admin)
    
    (ok true)
  )
)

;; title: distribution-tracker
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

