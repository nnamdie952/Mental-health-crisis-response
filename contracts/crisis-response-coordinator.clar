;; Crisis Response Coordinator Contract
;; Manages mental health crisis response dispatch, responder coordination, and outcome tracking

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-responder (err u101))
(define-constant err-already-registered (err u102))
(define-constant err-not-available (err u103))
(define-constant err-crisis-not-found (err u104))
(define-constant err-invalid-severity (err u105))
(define-constant err-unauthorized (err u106))
(define-constant err-crisis-closed (err u107))
(define-constant err-invalid-status (err u108))

;; Severity Levels
(define-constant severity-low u1)
(define-constant severity-medium u2)
(define-constant severity-high u3)
(define-constant severity-critical u4)

;; Data Variables
(define-data-var total-responders uint u0)
(define-data-var total-crises uint u0)
(define-data-var active-crises uint u0)
(define-data-var crisis-counter uint u0)
(define-data-var total-successful-interventions uint u0)

;; Responder Data Structure
(define-map responders
    principal
    {
        active: bool,
        available: bool,
        specialization: (string-ascii 50),
        total-responses: uint,
        successful-interventions: uint,
        registered-at: uint
    }
)

;; Crisis Records
(define-map crisis-calls
    uint
    {
        caller: principal,
        severity: uint,
        status: (string-ascii 20),
        assigned-responder: (optional principal),
        created-at: uint,
        responded-at: (optional uint),
        resolved-at: (optional uint),
        outcome: (string-ascii 100),
        follow-up-required: bool
    }
)

;; Responder Assignments
(define-map active-assignments
    principal
    uint
)

;; Response Time Tracking
(define-map response-times
    uint
    uint
)

;; Follow-up Services
(define-map follow-up-services
    uint
    {
        service-type: (string-ascii 50),
        provider: (optional principal),
        scheduled: bool,
        completed: bool
    }
)

;; Responder Management Functions

;; Register crisis responder
(define-public (register-responder (responder principal) (specialization (string-ascii 50)))
    (let
        (
            (existing (map-get? responders responder))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-none existing) err-already-registered)
        (map-set responders responder {
            active: true,
            available: true,
            specialization: specialization,
            total-responses: u0,
            successful-interventions: u0,
            registered-at: stacks-block-height
        })
        (var-set total-responders (+ (var-get total-responders) u1))
        (ok true)
    )
)

;; Update responder availability
(define-public (update-availability (available bool))
    (let
        (
            (responder-data (unwrap! (map-get? responders tx-sender) err-not-responder))
        )
        (asserts! (get active responder-data) err-unauthorized)
        (map-set responders tx-sender (merge responder-data { available: available }))
        (ok true)
    )
)

;; Deactivate responder
(define-public (deactivate-responder (responder principal))
    (let
        (
            (responder-data (unwrap! (map-get? responders responder) err-not-responder))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set responders responder (merge responder-data { active: false, available: false }))
        (ok true)
    )
)

;; Crisis Management Functions

;; Create crisis call
(define-public (create-crisis-call (severity uint))
    (let
        (
            (new-crisis-id (+ (var-get crisis-counter) u1))
        )
        (asserts! (and (>= severity severity-low) (<= severity severity-critical)) err-invalid-severity)
        
        (map-set crisis-calls new-crisis-id {
            caller: tx-sender,
            severity: severity,
            status: "pending",
            assigned-responder: none,
            created-at: stacks-block-height,
            responded-at: none,
            resolved-at: none,
            outcome: "",
            follow-up-required: false
        })
        
        (var-set crisis-counter new-crisis-id)
        (var-set total-crises (+ (var-get total-crises) u1))
        (var-set active-crises (+ (var-get active-crises) u1))
        
        (ok new-crisis-id)
    )
)

;; Assign responder to crisis
(define-public (assign-responder (crisis-id uint) (responder principal))
    (let
        (
            (crisis-data (unwrap! (map-get? crisis-calls crisis-id) err-crisis-not-found))
            (responder-data (unwrap! (map-get? responders responder) err-not-responder))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (get available responder-data) err-not-available)
        (asserts! (is-eq (get status crisis-data) "pending") err-invalid-status)
        
        ;; Update crisis with assigned responder
        (map-set crisis-calls crisis-id (merge crisis-data {
            assigned-responder: (some responder),
            status: "assigned",
            responded-at: (some stacks-block-height)
        }))
        
        ;; Track active assignment
        (map-set active-assignments responder crisis-id)
        
        ;; Calculate and store response time
        (map-set response-times crisis-id (- stacks-block-height (get created-at crisis-data)))
        
        ;; Update responder availability
        (map-set responders responder (merge responder-data { available: false }))
        
        (ok true)
    )
)

;; Record crisis intervention
(define-public (record-intervention (crisis-id uint) (outcome (string-ascii 100)) (successful bool) (follow-up-needed bool))
    (let
        (
            (crisis-data (unwrap! (map-get? crisis-calls crisis-id) err-crisis-not-found))
            (responder-data (unwrap! (map-get? responders tx-sender) err-not-responder))
            (assigned-responder (unwrap! (get assigned-responder crisis-data) err-unauthorized))
        )
        (asserts! (is-eq tx-sender assigned-responder) err-unauthorized)
        (asserts! (is-eq (get status crisis-data) "assigned") err-crisis-closed)
        
        ;; Update crisis record
        (map-set crisis-calls crisis-id (merge crisis-data {
            status: "resolved",
            resolved-at: (some stacks-block-height),
            outcome: outcome,
            follow-up-required: follow-up-needed
        }))
        
        ;; Update responder stats
        (map-set responders tx-sender (merge responder-data {
            available: true,
            total-responses: (+ (get total-responses responder-data) u1),
            successful-interventions: (if successful 
                (+ (get successful-interventions responder-data) u1)
                (get successful-interventions responder-data))
        }))
        
        ;; Clear active assignment
        (map-delete active-assignments tx-sender)
        
        ;; Update global stats
        (var-set active-crises (- (var-get active-crises) u1))
        (if successful
            (var-set total-successful-interventions (+ (var-get total-successful-interventions) u1))
            true
        )
        
        ;; Create follow-up service if needed
        (if follow-up-needed
            (map-set follow-up-services crisis-id {
                service-type: "pending-assignment",
                provider: none,
                scheduled: false,
                completed: false
            })
            true
        )
        
        (ok true)
    )
)

;; Follow-up Service Management

;; Schedule follow-up service
(define-public (schedule-follow-up (crisis-id uint) (service-type (string-ascii 50)) (provider principal))
    (let
        (
            (follow-up-data (unwrap! (map-get? follow-up-services crisis-id) err-crisis-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set follow-up-services crisis-id (merge follow-up-data {
            service-type: service-type,
            provider: (some provider),
            scheduled: true
        }))
        
        (ok true)
    )
)

;; Mark follow-up completed
(define-public (complete-follow-up (crisis-id uint))
    (let
        (
            (follow-up-data (unwrap! (map-get? follow-up-services crisis-id) err-crisis-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set follow-up-services crisis-id (merge follow-up-data { completed: true }))
        (ok true)
    )
)

;; Read-only Functions

;; Get responder info
(define-read-only (get-responder-info (responder principal))
    (map-get? responders responder)
)

;; Get crisis details
(define-read-only (get-crisis-details (crisis-id uint))
    (map-get? crisis-calls crisis-id)
)

;; Get active assignment for responder
(define-read-only (get-active-assignment (responder principal))
    (map-get? active-assignments responder)
)

;; Get response time
(define-read-only (get-response-time (crisis-id uint))
    (map-get? response-times crisis-id)
)

;; Get follow-up service info
(define-read-only (get-follow-up-info (crisis-id uint))
    (map-get? follow-up-services crisis-id)
)

;; Get system statistics
(define-read-only (get-system-stats)
    {
        total-responders: (var-get total-responders),
        total-crises: (var-get total-crises),
        active-crises: (var-get active-crises),
        successful-interventions: (var-get total-successful-interventions)
    }
)

;; Calculate success rate for responder
(define-read-only (get-responder-success-rate (responder principal))
    (match (map-get? responders responder)
        responder-data
            (if (is-eq (get total-responses responder-data) u0)
                u0
                (/ (* (get successful-interventions responder-data) u100) (get total-responses responder-data))
            )
        u0
    )
)

