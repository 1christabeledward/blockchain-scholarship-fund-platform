
;; title: scholarship-fund-manager
;; version: 1.0
;; summary: Manages scholarship funds and disbursements
;; description: Handles donor contributions, fund allocation, and milestone-based disbursements for scholarship programs

;; traits
;;

;; token definitions
;;

;; constants
;; Scholarship statuses
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_SCHOLARSHIP (err u101))
(define-constant ERR_SCHOLARSHIP_EXISTS (err u102))
(define-constant ERR_INSUFFICIENT_FUNDS (err u103))
(define-constant ERR_INVALID_MILESTONE (err u104))
(define-constant ERR_NOT_APPROVED (err u105))
(define-constant ERR_ALREADY_DISBURSED (err u106))

;; Scholarship statuses
(define-constant STATUS_ACTIVE u1)
(define-constant STATUS_INACTIVE u2)
(define-constant STATUS_COMPLETED u3)

;; Milestone statuses
(define-constant MILESTONE_PENDING u1)
(define-constant MILESTONE_APPROVED u2)
(define-constant MILESTONE_DISBURSED u3)
(define-constant MILESTONE_REJECTED u4)

;; data vars
;; Admin principal
(define-data-var contract-owner principal tx-sender)
;; Total fund balance in the contract
(define-data-var total-funds uint u0)
;; Scholarship ID counter
(define-data-var scholarship-id-counter uint u0)
;; Milestone ID counter
(define-data-var milestone-id-counter uint u0)

;; data maps
;; Scholarship program details
(define-map scholarships
  { id: uint }
  {
    name: (string-ascii 64),
    description: (string-ascii 256),
    total-amount: uint,
    remaining-amount: uint,
    status: uint,
    creation-time: uint,
    criteria: (string-ascii 256),
    creator: principal
  }
)

;; Map to track donations to specific scholarship programs
(define-map donations
  { scholarship-id: uint, donor: principal }
  { amount: uint }
)

;; Map to track total donations by donor
(define-map donor-totals
  { donor: principal }
  { total-donated: uint }
)

;; Map to track milestone disbursements
(define-map milestones
  { id: uint }
  {
    scholarship-id: uint,
    recipient: principal,
    amount: uint,
    description: (string-ascii 256),
    status: uint, ;; PENDING, APPROVED, DISBURSED, REJECTED
    creation-time: uint,
    approval-time: (optional uint),
    disbursement-time: (optional uint)
  }
)

;; Map to track all milestone IDs for a scholarship
(define-map scholarship-milestones
  { scholarship-id: uint }
  { milestone-ids: (list 100 uint) }
)

;; Map to track recipient's awarded scholarships
(define-map recipient-scholarships
  { recipient: principal }
  { scholarship-ids: (list 100 uint) }
)

;; public functions
;; Create a new scholarship program
(define-public (create-scholarship (name (string-ascii 64)) (description (string-ascii 256)) (amount uint) (criteria (string-ascii 256)))
  (let
    (
      (next-id (+ (var-get scholarship-id-counter) u1))
    )
    (asserts! (> amount u0) ERR_INSUFFICIENT_FUNDS)
    
    ;; Update the scholarship counter
    (var-set scholarship-id-counter next-id)
    
    ;; Insert the new scholarship
    (map-insert scholarships
      { id: next-id }
      {
        name: name,
        description: description,
        total-amount: amount,
        remaining-amount: amount,
        status: STATUS_ACTIVE,
        creation-time: u0, ;; Using hardcoded block height for simplicity
        criteria: criteria,
        creator: tx-sender
      }
    )
    
    (ok next-id)
  )
)

;; Make a donation to a scholarship program
(define-public (donate-to-scholarship (scholarship-id uint) (amount uint))
  (let
    (
      (scholarship-opt (map-get? scholarships { id: scholarship-id }))
      (donor-total-opt (map-get? donor-totals { donor: tx-sender }))
      (current-donation-opt (map-get? donations { scholarship-id: scholarship-id, donor: tx-sender }))
    )
    
    ;; Check if the scholarship exists and is active
    (asserts! (is-some scholarship-opt) ERR_INVALID_SCHOLARSHIP)
    (asserts! (is-eq (get status (unwrap-panic scholarship-opt)) STATUS_ACTIVE) ERR_INVALID_SCHOLARSHIP)
    (asserts! (> amount u0) ERR_INSUFFICIENT_FUNDS)
    
    ;; Update the total funds in the contract
    (var-set total-funds (+ (var-get total-funds) amount))
    
    ;; Update the scholarship's remaining amount
    (map-set scholarships
      { id: scholarship-id }
      (merge (unwrap-panic scholarship-opt)
        { remaining-amount: (+ (get remaining-amount (unwrap-panic scholarship-opt)) amount) }
      )
    )
    
    ;; Update the donor's donation for this scholarship
    (if (is-some current-donation-opt)
      (map-set donations
        { scholarship-id: scholarship-id, donor: tx-sender }
        { amount: (+ (get amount (unwrap-panic current-donation-opt)) amount) }
      )
      (map-insert donations
        { scholarship-id: scholarship-id, donor: tx-sender }
        { amount: amount }
      )
    )
    
    ;; Update the donor's total donations
    (if (is-some donor-total-opt)
      (map-set donor-totals
        { donor: tx-sender }
        { total-donated: (+ (get total-donated (unwrap-panic donor-total-opt)) amount) }
      )
      (map-insert donor-totals
        { donor: tx-sender }
        { total-donated: amount }
      )
    )
    
    (ok true)
  )
)

;; Create a milestone for a recipient
(define-public (create-milestone (scholarship-id uint) (recipient principal) (amount uint) (description (string-ascii 256)))
  (let
    (
      (scholarship-opt (map-get? scholarships { id: scholarship-id }))
      (next-milestone-id (+ (var-get milestone-id-counter) u1))
      (scholarship-milestones-opt (map-get? scholarship-milestones { scholarship-id: scholarship-id }))
    )
    
    ;; Check if the scholarship exists and is active
    (asserts! (is-some scholarship-opt) ERR_INVALID_SCHOLARSHIP)
    (asserts! (is-eq (get status (unwrap-panic scholarship-opt)) STATUS_ACTIVE) ERR_INVALID_SCHOLARSHIP)
    
    ;; Check if creator is the contract owner or scholarship creator
    (asserts! (or
                (is-eq tx-sender (var-get contract-owner))
                (is-eq tx-sender (get creator (unwrap-panic scholarship-opt)))
              ) 
              ERR_UNAUTHORIZED)
    
    ;; Ensure there are sufficient funds
    (asserts! (<= amount (get remaining-amount (unwrap-panic scholarship-opt))) ERR_INSUFFICIENT_FUNDS)
    
    ;; Update the milestone counter
    (var-set milestone-id-counter next-milestone-id)
    
    ;; Insert the new milestone
    (map-insert milestones
      { id: next-milestone-id }
      {
        scholarship-id: scholarship-id,
        recipient: recipient,
        amount: amount,
        description: description,
        status: MILESTONE_PENDING,
        creation-time: u0, ;; Using hardcoded block height for simplicity
        approval-time: none,
        disbursement-time: none
      }
    )
    
    ;; Update the scholarship milestones list
    (if (is-some scholarship-milestones-opt)
      (map-set scholarship-milestones
        { scholarship-id: scholarship-id }
        { milestone-ids: (unwrap-panic (as-max-len? (append (get milestone-ids (unwrap-panic scholarship-milestones-opt)) next-milestone-id) u100)) }
      )
      (map-insert scholarship-milestones
        { scholarship-id: scholarship-id }
        { milestone-ids: (list next-milestone-id) }
      )
    )
    
    ;; Update recipient's scholarship list if it's their first milestone
    (let ((recipient-scholarships-opt (map-get? recipient-scholarships { recipient: recipient })))
      (if (is-some recipient-scholarships-opt)
        (let ((index-result (index-of (get scholarship-ids (unwrap-panic recipient-scholarships-opt)) scholarship-id)))
          (if (is-none index-result)
            (map-set recipient-scholarships
              { recipient: recipient }
              { scholarship-ids: (unwrap-panic (as-max-len? (append (get scholarship-ids (unwrap-panic recipient-scholarships-opt)) scholarship-id) u100)) }
            )
            true
          )
        )
        (map-insert recipient-scholarships
          { recipient: recipient }
          { scholarship-ids: (list scholarship-id) }
        )
      )
    )
    
    (ok next-milestone-id)
  )
)

;; Approve a milestone
(define-public (approve-milestone (milestone-id uint))
  (let
    (
      (milestone-opt (map-get? milestones { id: milestone-id }))
    )
    ;; Check if the milestone exists
    (asserts! (is-some milestone-opt) ERR_INVALID_MILESTONE)
    
    (let
      (
        (milestone (unwrap-panic milestone-opt))
        (scholarship-id (get scholarship-id milestone))
        (scholarship-opt (map-get? scholarships { id: scholarship-id }))
      )
      
      ;; Check if the scholarship exists
      (asserts! (is-some scholarship-opt) ERR_INVALID_SCHOLARSHIP)
      
      ;; Check if the user is authorized
      (asserts! (or
                  (is-eq tx-sender (var-get contract-owner))
                  (is-eq tx-sender (get creator (unwrap-panic scholarship-opt)))
                ) 
                ERR_UNAUTHORIZED)
      
      ;; Check if the milestone is still pending
      (asserts! (is-eq (get status milestone) MILESTONE_PENDING) ERR_ALREADY_DISBURSED)
      
      ;; Update the milestone
      (map-set milestones
        { id: milestone-id }
        (merge milestone { 
          status: MILESTONE_APPROVED,
          approval-time: (some u0) ;; Using hardcoded block height for simplicity
        })
      )
      
      (ok true)
    )
  )
)

;; Disburse funds for an approved milestone
(define-public (disburse-milestone (milestone-id uint))
  (let
    (
      (milestone-opt (map-get? milestones { id: milestone-id }))
    )
    ;; Check if the milestone exists
    (asserts! (is-some milestone-opt) ERR_INVALID_MILESTONE)
    
    (let
      (
        (milestone (unwrap-panic milestone-opt))
        (scholarship-id (get scholarship-id milestone))
        (scholarship-opt (map-get? scholarships { id: scholarship-id }))
      )
      
      ;; Check if the scholarship exists
      (asserts! (is-some scholarship-opt) ERR_INVALID_SCHOLARSHIP)
      
      ;; Check if the user is authorized
      (asserts! (or
                  (is-eq tx-sender (var-get contract-owner))
                  (is-eq tx-sender (get creator (unwrap-panic scholarship-opt)))
                ) 
                ERR_UNAUTHORIZED)
      
      ;; Check if the milestone is approved
      (asserts! (is-eq (get status milestone) MILESTONE_APPROVED) ERR_NOT_APPROVED)
      
      ;; Update the milestone
      (map-set milestones
        { id: milestone-id }
        (merge milestone { 
          status: MILESTONE_DISBURSED,
          disbursement-time: (some u0) ;; Using hardcoded block height for simplicity
        })
      )
      
      ;; Update the scholarship's remaining amount
      (map-set scholarships
        { id: scholarship-id }
        (merge (unwrap-panic scholarship-opt)
          { remaining-amount: (- (get remaining-amount (unwrap-panic scholarship-opt)) (get amount milestone)) }
        )
      )
      
      ;; Update the total funds in the contract
      (var-set total-funds (- (var-get total-funds) (get amount milestone)))
      
      (ok true)
    )
  )
)

;; Update scholarship status (active, inactive, completed)
(define-public (update-scholarship-status (scholarship-id uint) (new-status uint))
  (let
    (
      (scholarship-opt (map-get? scholarships { id: scholarship-id }))
    )
    ;; Check if the scholarship exists
    (asserts! (is-some scholarship-opt) ERR_INVALID_SCHOLARSHIP)
    
    ;; Check if the user is authorized
    (asserts! (or
                (is-eq tx-sender (var-get contract-owner))
                (is-eq tx-sender (get creator (unwrap-panic scholarship-opt)))
              ) 
              ERR_UNAUTHORIZED)
    
    ;; Check if the new status is valid
    (asserts! (or
                (is-eq new-status STATUS_ACTIVE)
                (is-eq new-status STATUS_INACTIVE)
                (is-eq new-status STATUS_COMPLETED)
              ) 
              ERR_INVALID_SCHOLARSHIP)
    
    ;; Update the scholarship
    (map-set scholarships
      { id: scholarship-id }
      (merge (unwrap-panic scholarship-opt)
        { status: new-status }
      )
    )
    
    (ok true)
  )
)

;; Set contract owner
(define-public (set-contract-owner (new-owner principal))
  (begin
    ;; Only the current contract owner can set a new owner
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_UNAUTHORIZED)
    (var-set contract-owner new-owner)
    (ok true)
  )
)

;; read only functions
;; Get scholarship details
(define-read-only (get-scholarship (scholarship-id uint))
  (map-get? scholarships { id: scholarship-id })
)

;; Get milestone details
(define-read-only (get-milestone (milestone-id uint))
  (map-get? milestones { id: milestone-id })
)

;; Get scholarship milestones
(define-read-only (get-scholarship-milestones (scholarship-id uint))
  (map-get? scholarship-milestones { scholarship-id: scholarship-id })
)

;; Get donation amount for a specific scholarship by donor
(define-read-only (get-donation (scholarship-id uint) (donor principal))
  (map-get? donations { scholarship-id: scholarship-id, donor: donor })
)

;; Get total donations by donor
(define-read-only (get-donor-total (donor principal))
  (map-get? donor-totals { donor: donor })
)

;; Get all scholarships for a recipient
(define-read-only (get-recipient-scholarships (recipient principal))
  (map-get? recipient-scholarships { recipient: recipient })
)

;; Get contract owner
(define-read-only (get-contract-owner)
  (var-get contract-owner)
)

;; Get total funds in the contract
(define-read-only (get-total-funds)
  (var-get total-funds)
)

;; Get current scholarship count
(define-read-only (get-scholarship-count)
  (var-get scholarship-id-counter)
)

;; Get current milestone count
(define-read-only (get-milestone-count)
  (var-get milestone-id-counter)
)

;; private functions
;;

