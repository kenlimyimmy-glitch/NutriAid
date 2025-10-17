;; NutriAid Aid Registry Contract
;; Manages registration of aid organizations and their nutrition programs
;; Provides transparent tracking of program capacity and status

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ORGANIZATION-EXISTS (err u101))
(define-constant ERR-ORGANIZATION-NOT-FOUND (err u102))
(define-constant ERR-PROGRAM-EXISTS (err u103))
(define-constant ERR-PROGRAM-NOT-FOUND (err u104))
(define-constant ERR-INVALID-INPUT (err u105))
(define-constant ERR-PROGRAM-NOT-ACTIVE (err u106))
(define-constant ERR-PROGRAM-CAPACITY-EXCEEDED (err u107))
(define-constant ERR-INVALID-STATUS (err u108))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Program status constants
(define-constant PROGRAM-STATUS-DRAFT u0)
(define-constant PROGRAM-STATUS-ACTIVE u1)
(define-constant PROGRAM-STATUS-SUSPENDED u2)
(define-constant PROGRAM-STATUS-COMPLETED u3)

;; Aid type constants
(define-constant AID-TYPE-FOOD u1)
(define-constant AID-TYPE-SUPPLEMENTS u2)
(define-constant AID-TYPE-MEALS u3)
(define-constant AID-TYPE-VOUCHERS u4)
(define-constant AID-TYPE-CASH u5)

;; Organization registry
(define-map organizations
  principal
  {
    name: (string-ascii 100),
    description: (string-ascii 200),
    contact-info: (string-ascii 150),
    registration-date: uint,
    is-verified: bool,
    total-programs: uint,
    active-programs: uint
  }
)

;; Program registry
(define-map programs
  { organization: principal, program-id: uint }
  {
    name: (string-ascii 100),
    description: (string-ascii 300),
    aid-type: uint,
    target-beneficiaries: uint,
    max-per-beneficiary: uint,
    program-duration: uint,
    nutrition-value: uint,
    start-date: uint,
    end-date: uint,
    status: uint,
    total-capacity: uint,
    distributed-amount: uint,
    enrolled-beneficiaries: uint
  }
)

;; System tracking
(define-data-var total-organizations uint u0)
(define-data-var total-programs uint u0)
(define-data-var next-program-id uint u1)

;; Admin management
(define-map admins principal bool)

;; Program analytics
(define-map program-stats
  { organization: principal, program-id: uint }
  {
    distributions-count: uint,
    unique-beneficiaries: uint,
    avg-distribution-amount: uint,
    last-distribution: uint,
    completion-rate: uint
  }
)

;; Organization summary stats
(define-map organization-summary
  principal
  {
    total-distributed: uint,
    total-beneficiaries-served: uint,
    avg-program-effectiveness: uint,
    last-activity: uint
  }
)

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

;; Get organization info
(define-read-only (get-organization (org principal))
  (map-get? organizations org)
)

;; Get program info
(define-read-only (get-program (org principal) (program-id uint))
  (map-get? programs { organization: org, program-id: program-id })
)

;; Check if organization is verified
(define-read-only (is-organization-verified (org principal))
  (match (map-get? organizations org)
    org-data (get is-verified org-data)
    false
  )
)

;; Check if program is active
(define-read-only (is-program-active (org principal) (program-id uint))
  (match (map-get? programs { organization: org, program-id: program-id })
    program-data (is-eq (get status program-data) PROGRAM-STATUS-ACTIVE)
    false
  )
)

;; Get system statistics
(define-read-only (get-system-stats)
  {
    total-organizations: (var-get total-organizations),
    total-programs: (var-get total-programs),
    next-program-id: (var-get next-program-id)
  }
)

;; Get program statistics
(define-read-only (get-program-stats (org principal) (program-id uint))
  (map-get? program-stats { organization: org, program-id: program-id })
)

;; Get organization summary
(define-read-only (get-organization-summary (org principal))
  (map-get? organization-summary org)
)

;; Get program capacity info
(define-read-only (get-program-capacity (org principal) (program-id uint))
  (match (map-get? programs { organization: org, program-id: program-id })
    program-data
    (ok {
      total-capacity: (get total-capacity program-data),
      distributed-amount: (get distributed-amount program-data),
      remaining-capacity: (- (get total-capacity program-data) (get distributed-amount program-data)),
      utilization-rate: (/ (* (get distributed-amount program-data) u100) (get total-capacity program-data))
    })
    ERR-PROGRAM-NOT-FOUND
  )
)

;; Validate aid type
(define-read-only (is-valid-aid-type (aid-type uint))
  (or
    (is-eq aid-type AID-TYPE-FOOD)
    (or
      (is-eq aid-type AID-TYPE-SUPPLEMENTS)
      (or
        (is-eq aid-type AID-TYPE-MEALS)
        (or
          (is-eq aid-type AID-TYPE-VOUCHERS)
          (is-eq aid-type AID-TYPE-CASH)
        )
      )
    )
  )
)

;; Private helper functions

;; Update organization stats
(define-private (update-org-summary (org principal) (distributed-amount uint) (beneficiary-count uint))
  (match (map-get? organization-summary org)
    existing-summary
    (map-set organization-summary org
      (merge existing-summary
        {
          total-distributed: (+ (get total-distributed existing-summary) distributed-amount),
          total-beneficiaries-served: (+ (get total-beneficiaries-served existing-summary) beneficiary-count),
          last-activity: stacks-block-height
        }
      )
    )
    ;; Create new summary
    (map-set organization-summary org
      {
        total-distributed: distributed-amount,
        total-beneficiaries-served: beneficiary-count,
        avg-program-effectiveness: u0,
        last-activity: stacks-block-height
      }
    )
  )
)

;; Public functions

;; Register a new aid organization
(define-public (register-organization
  (org principal)
  (name (string-ascii 100))
  (description (string-ascii 200))
  (contact-info (string-ascii 150))
)
  (begin
    ;; Only admins can register organizations
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    
    ;; Validate input
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)
    (asserts! (> (len description) u0) ERR-INVALID-INPUT)
    
    ;; Check if organization already exists
    (asserts! (is-none (map-get? organizations org)) ERR-ORGANIZATION-EXISTS)
    
    ;; Register organization
    (map-set organizations org
      {
        name: name,
        description: description,
        contact-info: contact-info,
        registration-date: stacks-block-height,
        is-verified: false,
        total-programs: u0,
        active-programs: u0
      }
    )
    
    ;; Update system stats
    (var-set total-organizations (+ (var-get total-organizations) u1))
    
    (ok true)
  )
)

;; Verify an organization
(define-public (verify-organization (org principal))
  (begin
    ;; Only admins can verify organizations
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    
    ;; Update organization verification status
    (match (map-get? organizations org)
      org-data
      (begin
        (map-set organizations org
          (merge org-data { is-verified: true })
        )
        (ok true)
      )
      ERR-ORGANIZATION-NOT-FOUND
    )
  )
)

;; Register a nutrition aid program
(define-public (register-program
  (name (string-ascii 100))
  (description (string-ascii 300))
  (aid-type uint)
  (target-beneficiaries uint)
  (max-per-beneficiary uint)
  (program-duration uint)
  (nutrition-value uint)
  (total-capacity uint)
)
  (let
    (
      (program-id (var-get next-program-id))
      (start-date stacks-block-height)
      (end-date (+ stacks-block-height program-duration))
    )
    (begin
      ;; Only verified organizations or admins can register programs
      (asserts! (or (is-authorized tx-sender) (is-organization-verified tx-sender)) ERR-NOT-AUTHORIZED)
      
      ;; Validate input
      (asserts! (> (len name) u0) ERR-INVALID-INPUT)
      (asserts! (> target-beneficiaries u0) ERR-INVALID-INPUT)
      (asserts! (> max-per-beneficiary u0) ERR-INVALID-INPUT)
      (asserts! (> program-duration u0) ERR-INVALID-INPUT)
      (asserts! (<= nutrition-value u100) ERR-INVALID-INPUT)
      (asserts! (> total-capacity u0) ERR-INVALID-INPUT)
      (asserts! (is-valid-aid-type aid-type) ERR-INVALID-INPUT)
      
      ;; Check if program already exists (by name for this organization)
      (asserts! (is-none (map-get? programs { organization: tx-sender, program-id: program-id })) ERR-PROGRAM-EXISTS)
      
      ;; Register program
      (map-set programs
        { organization: tx-sender, program-id: program-id }
        {
          name: name,
          description: description,
          aid-type: aid-type,
          target-beneficiaries: target-beneficiaries,
          max-per-beneficiary: max-per-beneficiary,
          program-duration: program-duration,
          nutrition-value: nutrition-value,
          start-date: start-date,
          end-date: end-date,
          status: PROGRAM-STATUS-DRAFT,
          total-capacity: total-capacity,
          distributed-amount: u0,
          enrolled-beneficiaries: u0
        }
      )
      
      ;; Initialize program stats
      (map-set program-stats
        { organization: tx-sender, program-id: program-id }
        {
          distributions-count: u0,
          unique-beneficiaries: u0,
          avg-distribution-amount: u0,
          last-distribution: u0,
          completion-rate: u0
        }
      )
      
      ;; Update organization program count
      (match (map-get? organizations tx-sender)
        org-data
        (map-set organizations tx-sender
          (merge org-data { total-programs: (+ (get total-programs org-data) u1) })
        )
        false
      )
      
      ;; Update system stats
      (var-set total-programs (+ (var-get total-programs) u1))
      (var-set next-program-id (+ program-id u1))
      
      (ok program-id)
    )
  )
)

;; Activate a program
(define-public (activate-program (program-id uint))
  (begin
    ;; Only the program owner or admin can activate
    (asserts! (or (is-authorized tx-sender) (is-organization-verified tx-sender)) ERR-NOT-AUTHORIZED)
    
    ;; Update program status
    (match (map-get? programs { organization: tx-sender, program-id: program-id })
      program-data
      (begin
        (asserts! (is-eq (get status program-data) PROGRAM-STATUS-DRAFT) ERR-INVALID-STATUS)
        
        (map-set programs
          { organization: tx-sender, program-id: program-id }
          (merge program-data { status: PROGRAM-STATUS-ACTIVE })
        )
        
        ;; Update organization active programs count
        (match (map-get? organizations tx-sender)
          org-data
          (map-set organizations tx-sender
            (merge org-data { active-programs: (+ (get active-programs org-data) u1) })
          )
          false
        )
        
        (ok true)
      )
      ERR-PROGRAM-NOT-FOUND
    )
  )
)

;; Update program distribution stats (called by distribution tracker)
(define-public (update-program-stats
  (org principal)
  (program-id uint)
  (distribution-amount uint)
  (beneficiary-count uint)
)
  (begin
    ;; Only admins can update stats (typically called by distribution tracker)
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    
    ;; Update program distributed amount and beneficiary count
    (match (map-get? programs { organization: org, program-id: program-id })
      program-data
      (begin
        (map-set programs
          { organization: org, program-id: program-id }
          (merge program-data
            {
              distributed-amount: (+ (get distributed-amount program-data) distribution-amount),
              enrolled-beneficiaries: (+ (get enrolled-beneficiaries program-data) beneficiary-count)
            }
          )
        )
        
        ;; Update program statistics
        (match (map-get? program-stats { organization: org, program-id: program-id })
          stats-data
          (let
            (
              (new-dist-count (+ (get distributions-count stats-data) u1))
              (new-total-amount (+ (get distributed-amount program-data) distribution-amount))
            )
            (map-set program-stats
              { organization: org, program-id: program-id }
              (merge stats-data
                {
                  distributions-count: new-dist-count,
                  unique-beneficiaries: (+ (get unique-beneficiaries stats-data) beneficiary-count),
                  avg-distribution-amount: (/ new-total-amount new-dist-count),
                  last-distribution: stacks-block-height
                }
              )
            )
          )
          false
        )
        
        ;; Update organization summary
        (update-org-summary org distribution-amount beneficiary-count)
        
        (ok true)
      )
      ERR-PROGRAM-NOT-FOUND
    )
  )
)

;; Suspend a program
(define-public (suspend-program (org principal) (program-id uint))
  (begin
    ;; Only admins can suspend programs
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    
    ;; Update program status
    (match (map-get? programs { organization: org, program-id: program-id })
      program-data
      (begin
        (map-set programs
          { organization: org, program-id: program-id }
          (merge program-data { status: PROGRAM-STATUS-SUSPENDED })
        )
        
        ;; Update organization active programs count
        (match (map-get? organizations org)
          org-data
          (if (> (get active-programs org-data) u0)
            (map-set organizations org
              (merge org-data { active-programs: (- (get active-programs org-data) u1) })
            )
            false
          )
          false
        )
        
        (ok true)
      )
      ERR-PROGRAM-NOT-FOUND
    )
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

;; title: aid-registry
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

