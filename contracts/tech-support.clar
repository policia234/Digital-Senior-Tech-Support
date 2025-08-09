;; ===============================================
;; DIGITAL SENIOR TECH SUPPORT SYSTEM
;; ===============================================
;; A decentralized platform connecting tech-savvy volunteers
;; with elderly people who need technical assistance.
;; Features: Request matching, session scheduling, follow-up tracking
;; ===============================================

;; Contract: senior-tech-support
;; Main contract handling user registration, support requests, and session management

;; ===============================================
;; CONSTANTS & ERROR CODES
;; ===============================================

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_STATUS (err u103))
(define-constant ERR_INVALID_RATING (err u104))
(define-constant ERR_SESSION_NOT_ACTIVE (err u105))
(define-constant ERR_INSUFFICIENT_REPUTATION (err u106))
(define-constant ERR_INVALID_TIMESTAMP (err u107))

;; Status constants
(define-constant STATUS_PENDING u0)
(define-constant STATUS_MATCHED u1)
(define-constant STATUS_SCHEDULED u2)
(define-constant STATUS_IN_PROGRESS u3)
(define-constant STATUS_COMPLETED u4)
(define-constant STATUS_CANCELLED u5)

;; User type constants
(define-constant USER_TYPE_SENIOR u0)
(define-constant USER_TYPE_VOLUNTEER u1)

;; Priority levels
(define-constant PRIORITY_LOW u0)
(define-constant PRIORITY_MEDIUM u1)
(define-constant PRIORITY_HIGH u2)
(define-constant PRIORITY_URGENT u3)

;; ===============================================
;; DATA STRUCTURES
;; ===============================================

;; User profiles for both seniors and volunteers
(define-map users
    { user-id: principal }
    {
        user-type: uint,
        name: (string-ascii 64),
        bio: (string-ascii 256),
        skills: (list 10 (string-ascii 32)), ;; For volunteers: tech skills
        availability: (string-ascii 128),     ;; Time availability
        location: (string-ascii 64),
        reputation-score: uint,
        total-sessions: uint,
        created-at: uint,
        is-active: bool
    }
)

;; Support requests from seniors
(define-map support-requests
    { request-id: uint }
    {
        requester: principal,
        title: (string-ascii 128),
        description: (string-ascii 512),
        category: (string-ascii 32), ;; "computer", "smartphone", "internet", etc.
        priority: uint,
        status: uint,
        matched-volunteer: (optional principal),
        created-at: uint,
        updated-at: uint,
        preferred-time: (optional uint), ;; Unix timestamp
        estimated-duration: uint ;; minutes
    }
)

;; Scheduled support sessions
(define-map support-sessions
    { session-id: uint }
    {
        request-id: uint,
        volunteer: principal,
        senior: principal,
        scheduled-time: uint,
        duration: uint,
        status: uint,
        session-notes: (string-ascii 1024),
        created-at: uint,
        started-at: (optional uint),
        completed-at: (optional uint)
    }
)

;; Follow-up tracking and feedback
(define-map session-feedback
    { session-id: uint }
    {
        senior-rating: (optional uint), ;; 1-5 stars
        volunteer-rating: (optional uint), ;; 1-5 stars
        senior-feedback: (string-ascii 512),
        volunteer-feedback: (string-ascii 512),
        follow-up-needed: bool,
        follow-up-date: (optional uint),
        follow-up-notes: (string-ascii 256)
    }
)

;; Volunteer availability schedule
(define-map volunteer-availability
    { volunteer: principal, day-of-week: uint } ;; 0=Sunday, 6=Saturday
    {
        available-from: uint, ;; Hour in 24h format (0-23)
        available-to: uint,   ;; Hour in 24h format (0-23)
        is-available: bool
    }
)

;; ===============================================
;; COUNTERS
;; ===============================================

(define-data-var next-request-id uint u1)
(define-data-var next-session-id uint u1)
(define-data-var total-users uint u0)
(define-data-var total-completed-sessions uint u0)

;; ===============================================
;; USER MANAGEMENT
;; ===============================================

;; Register a new user (senior or volunteer)
(define-public (register-user
    (user-type uint)
    (name (string-ascii 64))
    (bio (string-ascii 256))
    (skills (list 10 (string-ascii 32)))
    (availability (string-ascii 128))
    (location (string-ascii 64)))
    (let ((user-exists (is-some (map-get? users { user-id: tx-sender }))))
        (asserts! (not user-exists) ERR_ALREADY_EXISTS)
        (asserts! (or (is-eq user-type USER_TYPE_SENIOR)
                     (is-eq user-type USER_TYPE_VOLUNTEER)) ERR_INVALID_STATUS)

        (map-set users
            { user-id: tx-sender }
            {
                user-type: user-type,
                name: name,
                bio: bio,
                skills: skills,
                availability: availability,
                location: location,
                reputation-score: u50, ;; Start with neutral reputation
                total-sessions: u0,
                created-at: stacks-block-height,
                is-active: true
            })

        (var-set total-users (+ (var-get total-users) u1))
        (ok tx-sender)))

;; Update user profile
(define-public (update-profile
    (name (string-ascii 64))
    (bio (string-ascii 256))
    (skills (list 10 (string-ascii 32)))
    (availability (string-ascii 128))
    (location (string-ascii 64)))
    (let ((user-data (unwrap! (map-get? users { user-id: tx-sender }) ERR_NOT_FOUND)))
        (map-set users
            { user-id: tx-sender }
            (merge user-data {
                name: name,
                bio: bio,
                skills: skills,
                availability: availability,
                location: location
            }))
        (ok true)))

;; Set volunteer availability for specific days
(define-public (set-availability
    (day-of-week uint)
    (available-from uint)
    (available-to uint)
    (is-available bool))
    (let ((user-data (unwrap! (map-get? users { user-id: tx-sender }) ERR_NOT_FOUND)))
        (asserts! (is-eq (get user-type user-data) USER_TYPE_VOLUNTEER) ERR_UNAUTHORIZED)
        (asserts! (<= day-of-week u6) ERR_INVALID_STATUS)
        (asserts! (and (<= available-from u23) (<= available-to u23)) ERR_INVALID_STATUS)

        (map-set volunteer-availability
            { volunteer: tx-sender, day-of-week: day-of-week }
            {
                available-from: available-from,
                available-to: available-to,
                is-available: is-available
            })
        (ok true)))

;; ===============================================
;; SUPPORT REQUEST MANAGEMENT
;; ===============================================

;; Create a new support request
(define-public (create-support-request
    (title (string-ascii 128))
    (description (string-ascii 512))
    (category (string-ascii 32))
    (priority uint)
    (preferred-time (optional uint))
    (estimated-duration uint))
    (let ((request-id (var-get next-request-id))
          (user-data (unwrap! (map-get? users { user-id: tx-sender }) ERR_NOT_FOUND)))

        (asserts! (is-eq (get user-type user-data) USER_TYPE_SENIOR) ERR_UNAUTHORIZED)
        (asserts! (<= priority PRIORITY_URGENT) ERR_INVALID_STATUS)
        (asserts! (> estimated-duration u0) ERR_INVALID_STATUS)

        (map-set support-requests
            { request-id: request-id }
            {
                requester: tx-sender,
                title: title,
                description: description,
                category: category,
                priority: priority,
                status: STATUS_PENDING,
                matched-volunteer: none,
                created-at: stacks-block-height,
                updated-at: stacks-block-height,
                preferred-time: preferred-time,
                estimated-duration: estimated-duration
            })

        (var-set next-request-id (+ request-id u1))
        (ok request-id)))

;; Volunteer accepts a support request
(define-public (accept-request (request-id uint))
    (let ((request-data (unwrap! (map-get? support-requests { request-id: request-id }) ERR_NOT_FOUND))
          (volunteer-data (unwrap! (map-get? users { user-id: tx-sender }) ERR_NOT_FOUND)))

        (asserts! (is-eq (get user-type volunteer-data) USER_TYPE_VOLUNTEER) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get status request-data) STATUS_PENDING) ERR_INVALID_STATUS)
        (asserts! (>= (get reputation-score volunteer-data) u30) ERR_INSUFFICIENT_REPUTATION)

        (map-set support-requests
            { request-id: request-id }
            (merge request-data {
                status: STATUS_MATCHED,
                matched-volunteer: (some tx-sender),
                updated-at: stacks-block-height
            }))
        (ok true)))

;; ===============================================
;; SESSION SCHEDULING & MANAGEMENT
;; ===============================================

;; Schedule a support session
(define-public (schedule-session
    (request-id uint)
    (scheduled-time uint)
    (duration uint))
    (let ((request-data (unwrap! (map-get? support-requests { request-id: request-id }) ERR_NOT_FOUND))
          (session-id (var-get next-session-id)))

        (asserts! (is-eq (some tx-sender) (get matched-volunteer request-data)) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get status request-data) STATUS_MATCHED) ERR_INVALID_STATUS)
        (asserts! (> scheduled-time stacks-block-height) ERR_INVALID_TIMESTAMP)
        (asserts! (> duration u0) ERR_INVALID_STATUS)

        ;; Update request status
        (map-set support-requests
            { request-id: request-id }
            (merge request-data {
                status: STATUS_SCHEDULED,
                updated-at: stacks-block-height
            }))

        ;; Create session
        (map-set support-sessions
            { session-id: session-id }
            {
                request-id: request-id,
                volunteer: tx-sender,
                senior: (get requester request-data),
                scheduled-time: scheduled-time,
                duration: duration,
                status: STATUS_SCHEDULED,
                session-notes: "",
                created-at: stacks-block-height,
                started-at: none,
                completed-at: none
            })

        (var-set next-session-id (+ session-id u1))
        (ok session-id)))

;; Start a scheduled session
(define-public (start-session (session-id uint))
    (let ((session-data (unwrap! (map-get? support-sessions { session-id: session-id }) ERR_NOT_FOUND)))
        (asserts! (or (is-eq tx-sender (get volunteer session-data))
                     (is-eq tx-sender (get senior session-data))) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get status session-data) STATUS_SCHEDULED) ERR_INVALID_STATUS)

        (map-set support-sessions
            { session-id: session-id }
            (merge session-data {
                status: STATUS_IN_PROGRESS,
                started-at: (some stacks-block-height)
            }))

        ;; Update request status
        (let ((request-data (unwrap! (map-get? support-requests { request-id: (get request-id session-data) }) ERR_NOT_FOUND)))
            (map-set support-requests
                { request-id: (get request-id session-data) }
                (merge request-data {
                    status: STATUS_IN_PROGRESS,
                    updated-at: stacks-block-height
                })))
        (ok true)))

;; Complete a session with notes
(define-public (complete-session
    (session-id uint)
    (session-notes (string-ascii 1024)))
    (let ((session-data (unwrap! (map-get? support-sessions { session-id: session-id }) ERR_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get volunteer session-data)) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get status session-data) STATUS_IN_PROGRESS) ERR_SESSION_NOT_ACTIVE)

        (map-set support-sessions
            { session-id: session-id }
            (merge session-data {
                status: STATUS_COMPLETED,
                session-notes: session-notes,
                completed-at: (some stacks-block-height)
            }))

        ;; Update request status
        (let ((request-data (unwrap! (map-get? support-requests { request-id: (get request-id session-data) }) ERR_NOT_FOUND)))
            (map-set support-requests
                { request-id: (get request-id session-data) }
                (merge request-data {
                    status: STATUS_COMPLETED,
                    updated-at: stacks-block-height
                })))

        ;; Update volunteer session count
        (let ((volunteer-data (unwrap! (map-get? users { user-id: (get volunteer session-data) }) ERR_NOT_FOUND)))
            (map-set users
                { user-id: (get volunteer session-data) }
                (merge volunteer-data {
                    total-sessions: (+ (get total-sessions volunteer-data) u1)
                })))

        (var-set total-completed-sessions (+ (var-get total-completed-sessions) u1))
        (ok true)))

;; ===============================================
;; FEEDBACK & FOLLOW-UP TRACKING
;; ===============================================

;; Submit session feedback and rating
(define-public (submit-feedback
    (session-id uint)
    (rating uint)
    (feedback-text (string-ascii 512))
    (follow-up-needed bool)
    (follow-up-date (optional uint)))
    (let ((session-data (unwrap! (map-get? support-sessions { session-id: session-id }) ERR_NOT_FOUND))
          (existing-feedback (map-get? session-feedback { session-id: session-id })))

        (asserts! (or (is-eq tx-sender (get volunteer session-data))
                     (is-eq tx-sender (get senior session-data))) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get status session-data) STATUS_COMPLETED) ERR_INVALID_STATUS)
        (asserts! (and (>= rating u1) (<= rating u5)) ERR_INVALID_RATING)

        (let ((is-senior (is-eq tx-sender (get senior session-data))))
            (match existing-feedback
                feedback-data
                    ;; Update existing feedback
                    (map-set session-feedback
                        { session-id: session-id }
                        (if is-senior
                            (merge feedback-data {
                                senior-rating: (some rating),
                                senior-feedback: feedback-text,
                                follow-up-needed: follow-up-needed,
                                follow-up-date: follow-up-date
                            })
                            (merge feedback-data {
                                volunteer-rating: (some rating),
                                volunteer-feedback: feedback-text
                            })))
                ;; Create new feedback entry
                (map-set session-feedback
                    { session-id: session-id }
                    (if is-senior
                        {
                            senior-rating: (some rating),
                            volunteer-rating: none,
                            senior-feedback: feedback-text,
                            volunteer-feedback: "",
                            follow-up-needed: follow-up-needed,
                            follow-up-date: follow-up-date,
                            follow-up-notes: ""
                        }
                        {
                            senior-rating: none,
                            volunteer-rating: (some rating),
                            senior-feedback: "",
                            volunteer-feedback: feedback-text,
                            follow-up-needed: false,
                            follow-up-date: none,
                            follow-up-notes: ""
                        }))))

        ;; Update reputation scores based on ratings
        (if (is-eq tx-sender (get senior session-data))
            ;; Senior rating volunteer - update volunteer reputation
            (let ((volunteer-data (unwrap! (map-get? users { user-id: (get volunteer session-data) }) ERR_NOT_FOUND)))
                (map-set users
                    { user-id: (get volunteer session-data) }
                    (merge volunteer-data {
                        reputation-score: (+ (get reputation-score volunteer-data)
                                           (if (>= rating u4) u2 (if (>= rating u3) u1 u0)))
                    })))
            ;; Volunteer rating senior - update senior reputation
            (let ((senior-data (unwrap! (map-get? users { user-id: (get senior session-data) }) ERR_NOT_FOUND)))
                (map-set users
                    { user-id: (get senior session-data) }
                    (merge senior-data {
                        reputation-score: (+ (get reputation-score senior-data) u1)
                    }))))
        (ok true)))

;; Add follow-up notes
(define-public (add-follow-up-notes
    (session-id uint)
    (notes (string-ascii 256)))
    (let ((session-data (unwrap! (map-get? support-sessions { session-id: session-id }) ERR_NOT_FOUND))
          (feedback-data (unwrap! (map-get? session-feedback { session-id: session-id }) ERR_NOT_FOUND)))

        (asserts! (is-eq tx-sender (get volunteer session-data)) ERR_UNAUTHORIZED)
        (asserts! (get follow-up-needed feedback-data) ERR_INVALID_STATUS)

        (map-set session-feedback
            { session-id: session-id }
            (merge feedback-data {
                follow-up-notes: notes
            }))
        (ok true)))

;; ===============================================
;; READ-ONLY FUNCTIONS
;; ===============================================

;; Get user profile
(define-read-only (get-user (user-id principal))
    (map-get? users { user-id: user-id }))

;; Get support request details
(define-read-only (get-support-request (request-id uint))
    (map-get? support-requests { request-id: request-id }))

;; Get session details
(define-read-only (get-session (session-id uint))
    (map-get? support-sessions { session-id: session-id }))

;; Get session feedback
(define-read-only (get-session-feedback (session-id uint))
    (map-get? session-feedback { session-id: session-id }))

;; Get volunteer availability
(define-read-only (get-volunteer-availability (volunteer principal) (day-of-week uint))
    (map-get? volunteer-availability { volunteer: volunteer, day-of-week: day-of-week }))

;; Get platform statistics
(define-read-only (get-platform-stats)
    {
        total-users: (var-get total-users),
        total-completed-sessions: (var-get total-completed-sessions),
        next-request-id: (var-get next-request-id),
        next-session-id: (var-get next-session-id)
    })

;; Check if user can accept requests (reputation check)
(define-read-only (can-accept-requests (volunteer principal))
    (match (map-get? users { user-id: volunteer })
        user-data (and (is-eq (get user-type user-data) USER_TYPE_VOLUNTEER)
                      (>= (get reputation-score user-data) u30)
                      (get is-active user-data))
        false))

;; Get pending requests by category
(define-read-only (get-request-status (request-id uint))
    (match (map-get? support-requests { request-id: request-id })
        request-data (some (get status request-data))
        none))

;; ===============================================
;; ADMIN FUNCTIONS
;; ===============================================

;; Emergency cancel session (admin only)
(define-public (admin-cancel-session (session-id uint) (reason (string-ascii 128)))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (let ((session-data (unwrap! (map-get? support-sessions { session-id: session-id }) ERR_NOT_FOUND)))
            (map-set support-sessions
                { session-id: session-id }
                (merge session-data {
                    status: STATUS_CANCELLED,
                    session-notes: reason
                }))

            ;; Update corresponding request
            (let ((request-data (unwrap! (map-get? support-requests { request-id: (get request-id session-data) }) ERR_NOT_FOUND)))
                (map-set support-requests
                    { request-id: (get request-id session-data) }
                    (merge request-data {
                        status: STATUS_PENDING,
                        matched-volunteer: none,
                        updated-at: stacks-block-height
                    }))))
        (ok true)))

;; Deactivate user account (admin only)
(define-public (admin-deactivate-user (user-id principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (let ((user-data (unwrap! (map-get? users { user-id: user-id }) ERR_NOT_FOUND)))
            (map-set users
                { user-id: user-id }
                (merge user-data { is-active: false })))
        (ok true)))

;; Contract initialization check
(define-read-only (get-contract-info)
    {
        contract-owner: CONTRACT_OWNER,
        version: "1.0.0",
        initialized-at: stacks-block-height
    })
