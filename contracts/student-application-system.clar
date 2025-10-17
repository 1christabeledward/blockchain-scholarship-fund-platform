
;; title: student-application-system
;; version: 1.0
;; summary: Handles scholarship applications and verification
;; description: Processes student applications with credential verification, committee reviews, and automated notifications

;; traits
;;

;; token definitions
;;

;; constants
;; Application statuses
(define-constant STATUS_PENDING u1)
(define-constant STATUS_UNDER_REVIEW u2)
(define-constant STATUS_APPROVED u3)
(define-constant STATUS_REJECTED u4)

;; Error codes
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_INVALID_APPLICATION (err u201))
(define-constant ERR_INVALID_SCHOLARSHIP (err u202))
(define-constant ERR_DUPLICATE_APPLICATION (err u203))
(define-constant ERR_INVALID_STATUS (err u204))
(define-constant ERR_APPLICATION_CLOSED (err u205))
(define-constant ERR_ALREADY_VOTED (err u206))

;; Committee member vote types
(define-constant VOTE_APPROVE u1)
(define-constant VOTE_REJECT u2)
(define-constant VOTE_ABSTAIN u3)

;; data vars
;; Admin principal
(define-data-var contract-owner principal tx-sender)
;; Application ID counter
(define-data-var application-id-counter uint u0)
;; Credential type ID counter
(define-data-var credential-type-counter uint u0)
;; Scholarship ID counter
(define-data-var scholarship-counter uint u0)

;; data maps
;; Scholarship application periods
(define-map scholarship-applications
  { scholarship-id: uint }
  {
    open: bool,
    start-block: uint,
    end-block: (optional uint),
    required-credentials: (list 10 uint),
    committee-members: (list 20 principal)
  }
)

;; Track all application IDs for a scholarship
(define-map scholarship-application-ids
  { scholarship-id: uint }
  { application-ids: (list 1000 uint) }
)

;; Student applications
(define-map applications
  { id: uint }
  {
    scholarship-id: uint,
    applicant: principal,
    status: uint,
    submission-time: uint,
    review-time: (optional uint),
    decision-time: (optional uint),
    credentials: (list 20 uint),
    statement: (string-utf8 1000)
  }
)

;; Student credentials
(define-map credentials
  { id: uint }
  {
    credential-type: uint,
    owner: principal,
    issuer: principal,
    issue-time: uint,
    expiration-time: (optional uint),
    metadata: (string-utf8 500)
  }
)

;; Credential types
(define-map credential-types
  { id: uint }
  {
    name: (string-ascii 64),
    description: (string-utf8 256),
    creator: principal
  }
)

;; Track credentials owned by students
(define-map student-credentials
  { student: principal }
  { credential-ids: (list 100 uint) }
)

;; Committee votes on applications
(define-map committee-votes
  { application-id: uint, member: principal }
  {
    vote: uint, ;; VOTE_APPROVE, VOTE_REJECT, VOTE_ABSTAIN
    comment: (string-utf8 500),
    vote-time: uint
  }
)

;; Track all applications by a student
(define-map student-applications
  { student: principal }
  { application-ids: (list 100 uint) }
)

;; public functions
;; Create a new credential type
(define-public (create-credential-type (name (string-ascii 64)) (description (string-utf8 256)))
  (let
    (
      (next-id (+ (var-get credential-type-counter) u1))
    )
    ;; Update the counter
    (var-set credential-type-counter next-id)
    
    ;; Insert the new credential type
    (map-insert credential-types
      { id: next-id }
      {
        name: name,
        description: description,
        creator: tx-sender
      }
    )
    
    (ok next-id)
  )
)

;; Issue a credential to a student
(define-public (issue-credential (credential-type uint) (student principal) (metadata (string-utf8 500)) (expiration-time (optional uint)))
  (let
    (
      (credential-type-opt (map-get? credential-types { id: credential-type }))
      (next-id (+ (var-get application-id-counter) u1))
      (student-credentials-opt (map-get? student-credentials { student: student }))
    )
    ;; Check if the credential type exists
    (asserts! (is-some credential-type-opt) (err u207))
    
    ;; Update the counter
    (var-set application-id-counter next-id)
    
    ;; Insert the new credential
    (map-insert credentials
      { id: next-id }
      {
        credential-type: credential-type,
        owner: student,
        issuer: tx-sender,
        issue-time: u0, ;; Using hardcoded block height for simplicity
        expiration-time: expiration-time,
        metadata: metadata
      }
    )
    
    ;; Update student's credential list
    (if (is-some student-credentials-opt)
      (map-set student-credentials
        { student: student }
        { credential-ids: (unwrap-panic (as-max-len? (append (get credential-ids (unwrap-panic student-credentials-opt)) next-id) u100)) }
      )
      (map-insert student-credentials
        { student: student }
        { credential-ids: (list next-id) }
      )
    )
    
    (ok next-id)
  )
)

;; Open applications for a scholarship
(define-public (open-scholarship-applications (scholarship-id uint) (required-credentials (list 10 uint)) (committee-members (list 20 principal)))
  (let
    (
      (existing-opt (map-get? scholarship-applications { scholarship-id: scholarship-id }))
    )
    ;; Check if the user is authorized
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_UNAUTHORIZED)
    
    ;; Insert or update the scholarship application period
    (if (is-some existing-opt)
      (map-set scholarship-applications
        { scholarship-id: scholarship-id }
        {
          open: true,
          start-block: u0, ;; Using hardcoded block height for simplicity
          end-block: none,
          required-credentials: required-credentials,
          committee-members: committee-members
        }
      )
      (begin
        ;; Update the counter if this is a new scholarship
        (var-set scholarship-counter (+ (var-get scholarship-counter) u1))
        (map-insert scholarship-applications
          { scholarship-id: scholarship-id }
          {
            open: true,
            start-block: u0, ;; Using hardcoded block height for simplicity
            end-block: none,
            required-credentials: required-credentials,
            committee-members: committee-members
          }
        )
      )
    )
    
    (ok true)
  )
)

;; Close applications for a scholarship
(define-public (close-scholarship-applications (scholarship-id uint))
  (let
    (
      (existing-opt (map-get? scholarship-applications { scholarship-id: scholarship-id }))
    )
    ;; Check if the scholarship exists
    (asserts! (is-some existing-opt) ERR_INVALID_SCHOLARSHIP)
    
    ;; Check if the user is authorized
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_UNAUTHORIZED)
    
    ;; Update the scholarship application period
    (map-set scholarship-applications
      { scholarship-id: scholarship-id }
      (merge (unwrap-panic existing-opt)
        {
          open: false,
          end-block: (some u0) ;; Using hardcoded block height for simplicity
        }
      )
    )
    
    (ok true)
  )
)

;; Submit a scholarship application
(define-public (submit-application (scholarship-id uint) (applicant-credentials (list 20 uint)) (statement (string-utf8 1000)))
  (let
    (
      (scholarship-opt (map-get? scholarship-applications { scholarship-id: scholarship-id }))
      (next-id (+ (var-get application-id-counter) u1))
      (student-applications-opt (map-get? student-applications { student: tx-sender }))
      (scholarship-applications-opt (map-get? scholarship-application-ids { scholarship-id: scholarship-id }))
    )
    ;; Check if applications are open for this scholarship
    (asserts! (is-some scholarship-opt) ERR_INVALID_SCHOLARSHIP)
    (asserts! (get open (unwrap-panic scholarship-opt)) ERR_APPLICATION_CLOSED)
    
    ;; TODO: Check if the applicant has the required credentials
    ;; This would require a more complex implementation to verify all required credentials
    
    ;; Update the counter
    (var-set application-id-counter next-id)
    
    ;; Insert the new application
    (map-insert applications
      { id: next-id }
      {
        scholarship-id: scholarship-id,
        applicant: tx-sender,
        status: STATUS_PENDING,
        submission-time: u0, ;; Using hardcoded block height for simplicity
        review-time: none,
        decision-time: none,
        credentials: applicant-credentials,
        statement: statement
      }
    )
    
    ;; Update student's application list
    (if (is-some student-applications-opt)
      (map-set student-applications
        { student: tx-sender }
        { application-ids: (unwrap-panic (as-max-len? (append (get application-ids (unwrap-panic student-applications-opt)) next-id) u100)) }
      )
      (map-insert student-applications
        { student: tx-sender }
        { application-ids: (list next-id) }
      )
    )
    
    ;; Update scholarship's application list
    (if (is-some scholarship-applications-opt)
      (map-set scholarship-application-ids
        { scholarship-id: scholarship-id }
        { application-ids: (unwrap-panic (as-max-len? (append (get application-ids (unwrap-panic scholarship-applications-opt)) next-id) u1000)) }
      )
      (map-insert scholarship-application-ids
        { scholarship-id: scholarship-id }
        { application-ids: (list next-id) }
      )
    )
    
    (ok next-id)
  )
)

;; Start reviewing an application
(define-public (start-application-review (application-id uint))
  (let
    (
      (application-opt (map-get? applications { id: application-id }))
    )
    ;; Check if the application exists
    (asserts! (is-some application-opt) ERR_INVALID_APPLICATION)
    
    (let
      (
        (application (unwrap-panic application-opt))
        (scholarship-id (get scholarship-id application))
        (scholarship-opt (map-get? scholarship-applications { scholarship-id: scholarship-id }))
      )
      ;; Check if the scholarship exists
      (asserts! (is-some scholarship-opt) ERR_INVALID_SCHOLARSHIP)
      
      ;; Check if the user is authorized (contract owner or committee member)
      (asserts! (or
                  (is-eq tx-sender (var-get contract-owner))
                  (is-some (index-of? (get committee-members (unwrap-panic scholarship-opt)) tx-sender))
                )
                ERR_UNAUTHORIZED)
      
      ;; Check if the application is in pending status
      (asserts! (is-eq (get status application) STATUS_PENDING) ERR_INVALID_STATUS)
      
      ;; Update the application status
      (map-set applications
        { id: application-id }
        (merge application
          {
            status: STATUS_UNDER_REVIEW,
            review-time: (some u0) ;; Using hardcoded block height for simplicity
          }
        )
      )
      
      (ok true)
    )
  )
)

;; Committee member votes on an application
(define-public (vote-on-application (application-id uint) (vote uint) (comment (string-utf8 500)))
  (let
    (
      (application-opt (map-get? applications { id: application-id }))
      (existing-vote-opt (map-get? committee-votes { application-id: application-id, member: tx-sender }))
    )
    ;; Check if the application exists
    (asserts! (is-some application-opt) ERR_INVALID_APPLICATION)
    
    ;; Check if the member has already voted
    (asserts! (is-none existing-vote-opt) ERR_ALREADY_VOTED)
    
    (let
      (
        (application (unwrap-panic application-opt))
        (scholarship-id (get scholarship-id application))
        (scholarship-opt (map-get? scholarship-applications { scholarship-id: scholarship-id }))
      )
      ;; Check if the scholarship exists
      (asserts! (is-some scholarship-opt) ERR_INVALID_SCHOLARSHIP)
      
      ;; Check if the user is a committee member
      (asserts! (is-some (index-of? (get committee-members (unwrap-panic scholarship-opt)) tx-sender))
                ERR_UNAUTHORIZED)
      
      ;; Check if the vote is valid
      (asserts! (or
                  (is-eq vote VOTE_APPROVE)
                  (is-eq vote VOTE_REJECT)
                  (is-eq vote VOTE_ABSTAIN)
                )
                ERR_INVALID_STATUS)
      
      ;; Insert the vote
      (map-insert committee-votes
        { application-id: application-id, member: tx-sender }
        {
          vote: vote,
          comment: comment,
          vote-time: u0 ;; Using hardcoded block height for simplicity
        }
      )
      
      (ok true)
    )
  )
)

;; Finalize application decision (approve/reject)
(define-public (finalize-application-decision (application-id uint) (approved bool))
  (let
    (
      (application-opt (map-get? applications { id: application-id }))
    )
    ;; Check if the application exists
    (asserts! (is-some application-opt) ERR_INVALID_APPLICATION)
    
    (let
      (
        (application (unwrap-panic application-opt))
        (scholarship-id (get scholarship-id application))
        (scholarship-opt (map-get? scholarship-applications { scholarship-id: scholarship-id }))
      )
      ;; Check if the scholarship exists
      (asserts! (is-some scholarship-opt) ERR_INVALID_SCHOLARSHIP)
      
      ;; Check if the user is authorized (contract owner only for final decisions)
      (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_UNAUTHORIZED)
      
      ;; Update the application status
      (map-set applications
        { id: application-id }
        (merge application
          {
            status: (if approved STATUS_APPROVED STATUS_REJECTED),
            decision-time: (some u0) ;; Using hardcoded block height for simplicity
          }
        )
      )
      
      (ok true)
    )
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
;; Get application details
(define-read-only (get-application (application-id uint))
  (map-get? applications { id: application-id })
)

;; Get credential details
(define-read-only (get-credential (credential-id uint))
  (map-get? credentials { id: credential-id })
)

;; Get credential type details
(define-read-only (get-credential-type (type-id uint))
  (map-get? credential-types { id: type-id })
)

;; Get scholarship application period
(define-read-only (get-scholarship-application-period (scholarship-id uint))
  (map-get? scholarship-applications { scholarship-id: scholarship-id })
)

;; Get committee vote
(define-read-only (get-committee-vote (application-id uint) (member principal))
  (map-get? committee-votes { application-id: application-id, member: member })
)

;; Get all applications for a scholarship
(define-read-only (get-scholarship-applications (scholarship-id uint))
  (map-get? scholarship-application-ids { scholarship-id: scholarship-id })
)

;; Get all applications by a student
(define-read-only (get-student-applications (student principal))
  (map-get? student-applications { student: student })
)

;; Get all credentials owned by a student
(define-read-only (get-student-credentials (student principal))
  (map-get? student-credentials { student: student })
)

;; Get contract owner
(define-read-only (get-contract-owner)
  (var-get contract-owner)
)

;; Get current application count
(define-read-only (get-application-count)
  (var-get application-id-counter)
)

;; Get current credential type count
(define-read-only (get-credential-type-count)
  (var-get credential-type-counter)
)

;; Get current scholarship count
(define-read-only (get-scholarship-count)
  (var-get scholarship-counter)
)

;; private functions
;;

