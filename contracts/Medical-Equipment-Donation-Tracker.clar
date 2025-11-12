(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-DONATION (err u101))
(define-constant ERR-DONATION-NOT-FOUND (err u102))
(define-constant ERR-INVALID-STATUS (err u103))
(define-constant ERR-ALREADY-VERIFIED (err u104))
(define-constant ERR-INVALID-CONDITION (err u105))
(define-constant ERR-REQUEST-NOT-FOUND (err u106))
(define-constant ERR-INVALID-PRIORITY (err u107))
(define-constant ERR-NO-MATCHING-DONATIONS (err u108))
(define-constant ERR-EXPIRED-EQUIPMENT (err u109))

(define-data-var admin principal tx-sender)
(define-data-var donation-counter uint u0)
(define-data-var request-counter uint u0)

(define-map donations
    { donation-id: uint }
    {
        donor: principal,
        equipment-type: (string-ascii 64),
        quantity: uint,
        recipient: principal,
        status: (string-ascii 20),
        timestamp: uint,
        expiration-date: (optional uint),
    }
)

(define-map recipient-donations
    { recipient: principal }
    { donation-ids: (list 100 uint) }
)

(define-map donor-donations
    { donor: principal }
    { donation-ids: (list 100 uint) }
)

(define-map donation-verifications
    { donation-id: uint }
    {
        verified: bool,
        condition-rating: uint,
        verification-timestamp: uint,
        notes: (string-ascii 128),
    }
)

(define-map donor-reputation
    { donor: principal }
    {
        total-donations: uint,
        verified-donations: uint,
        average-rating: uint,
    }
)

(define-map equipment-requests
    { request-id: uint }
    {
        requester: principal,
        equipment-type: (string-ascii 64),
        quantity-needed: uint,
        priority-level: uint,
        location: (string-ascii 128),
        timestamp: uint,
        status: (string-ascii 20),
        matched-donation-id: (optional uint),
    }
)

(define-map urgent-requests
    { equipment-type: (string-ascii 64) }
    { request-ids: (list 50 uint) }
)

(define-read-only (get-donation-by-recipient (recipient principal))
    (match (map-get? recipient-donations { recipient: recipient })
        recipient-data (ok (get donation-ids recipient-data))
        (ok (list))
    )
)

(define-read-only (get-donation-by-donor (donor principal))
    (match (map-get? donor-donations { donor: donor })
        donor-data (ok (get donation-ids donor-data))
        (ok (list))
    )
)

(define-public (register-donation
        (equipment-type (string-ascii 64))
        (quantity uint)
        (recipient principal)
        (expiration-date (optional uint))
    )
    (let (
            (donation-id (var-get donation-counter))
            (donor-list (default-to { donation-ids: (list) }
                (map-get? donor-donations { donor: tx-sender })
            ))
            (recipient-list (default-to { donation-ids: (list) }
                (map-get? recipient-donations { recipient: recipient })
            ))
        )
        (asserts! (< (len (get donation-ids donor-list)) u100)
            ERR-INVALID-DONATION
        )
        (asserts! (< (len (get donation-ids recipient-list)) u100)
            ERR-INVALID-DONATION
        )
        (map-set donor-donations { donor: tx-sender } { donation-ids: (unwrap!
            (as-max-len? (append (get donation-ids donor-list) donation-id) u100)
            ERR-INVALID-DONATION
        ) }
        )
        (map-set recipient-donations { recipient: recipient } { donation-ids: (unwrap!
            (as-max-len? (append (get donation-ids recipient-list) donation-id)
                u100
            )
            ERR-INVALID-DONATION
        ) }
        )
        (map-set donations { donation-id: donation-id } {
            donor: tx-sender,
            equipment-type: equipment-type,
            quantity: quantity,
            recipient: recipient,
            status: "pending",
            timestamp: stacks-block-height,
            expiration-date: expiration-date,
        })
        (let ((current-rep (default-to {
                total-donations: u0,
                verified-donations: u0,
                average-rating: u0,
            }
                (map-get? donor-reputation { donor: tx-sender })
            )))
            (map-set donor-reputation { donor: tx-sender }
                (merge current-rep { total-donations: (+ (get total-donations current-rep) u1) })
            )
        )
        (var-set donation-counter (+ donation-id u1))
        (ok donation-id)
    )
)

(define-read-only (get-donation (donation-id uint))
    (match (map-get? donations { donation-id: donation-id })
        donation (ok donation)
        ERR-DONATION-NOT-FOUND
    )
)

(define-public (update-donation-status
        (donation-id uint)
        (new-status (string-ascii 20))
    )
    (let ((donation (unwrap! (map-get? donations { donation-id: donation-id })
            ERR-DONATION-NOT-FOUND
        )))
        (asserts!
            (or (is-eq tx-sender (var-get admin)) (is-eq tx-sender (get recipient donation)))
            ERR-NOT-AUTHORIZED
        )
        (asserts!
            (or
                (is-eq new-status "received")
                (is-eq new-status "in-transit")
                (is-eq new-status "delivered")
            )
            ERR-INVALID-STATUS
        )
        (map-set donations { donation-id: donation-id }
            (merge donation { status: new-status })
        )
        (ok true)
    )
)

(define-public (verify-donation
        (donation-id uint)
        (condition-rating uint)
        (notes (string-ascii 128))
    )
    (let ((donation (unwrap! (map-get? donations { donation-id: donation-id })
            ERR-DONATION-NOT-FOUND
        )))
        (asserts! (is-eq tx-sender (get recipient donation)) ERR-NOT-AUTHORIZED)
        (asserts! (and (>= condition-rating u1) (<= condition-rating u5))
            ERR-INVALID-CONDITION
        )
        (asserts!
            (is-none (map-get? donation-verifications { donation-id: donation-id }))
            ERR-ALREADY-VERIFIED
        )
        (map-set donation-verifications { donation-id: donation-id } {
            verified: true,
            condition-rating: condition-rating,
            verification-timestamp: stacks-block-height,
            notes: notes,
        })
        (let (
                (donor (get donor donation))
                (current-rep (default-to {
                    total-donations: u0,
                    verified-donations: u0,
                    average-rating: u0,
                }
                    (map-get? donor-reputation { donor: donor })
                ))
            )
            (let (
                    (new-verified (+ (get verified-donations current-rep) u1))
                    (new-total-rating (+
                        (* (get average-rating current-rep)
                            (get verified-donations current-rep)
                        )
                        condition-rating
                    ))
                    (new-average (/ new-total-rating new-verified))
                )
                (map-set donor-reputation { donor: donor } {
                    total-donations: (get total-donations current-rep),
                    verified-donations: new-verified,
                    average-rating: new-average,
                })
            )
        )
        (ok true)
    )
)

(define-read-only (get-donation-verification (donation-id uint))
    (match (map-get? donation-verifications { donation-id: donation-id })
        verification (ok verification)
        ERR-DONATION-NOT-FOUND
    )
)

(define-read-only (get-donor-reputation (donor principal))
    (match (map-get? donor-reputation { donor: donor })
        reputation (ok reputation)
        (ok {
            total-donations: u0,
            verified-donations: u0,
            average-rating: u0,
        })
    )
)

(define-public (create-equipment-request
        (equipment-type (string-ascii 64))
        (quantity-needed uint)
        (priority-level uint)
        (location (string-ascii 128))
    )
    (let (
            (request-id (var-get request-counter))
            (urgent-list (default-to { request-ids: (list) }
                (map-get? urgent-requests { equipment-type: equipment-type })
            ))
        )
        (asserts! (and (>= priority-level u1) (<= priority-level u3))
            ERR-INVALID-PRIORITY
        )
        (asserts! (< (len (get request-ids urgent-list)) u50)
            ERR-INVALID-DONATION
        )
        (map-set equipment-requests { request-id: request-id } {
            requester: tx-sender,
            equipment-type: equipment-type,
            quantity-needed: quantity-needed,
            priority-level: priority-level,
            location: location,
            timestamp: stacks-block-height,
            status: "open",
            matched-donation-id: none,
        })
        (if (is-eq priority-level u1)
            (map-set urgent-requests { equipment-type: equipment-type } { request-ids: (unwrap!
                (as-max-len? (append (get request-ids urgent-list) request-id)
                    u50
                )
                ERR-INVALID-DONATION
            ) }
            )
            true
        )
        (var-set request-counter (+ request-id u1))
        (ok request-id)
    )
)

(define-read-only (get-equipment-request (request-id uint))
    (match (map-get? equipment-requests { request-id: request-id })
        request (ok request)
        ERR-REQUEST-NOT-FOUND
    )
)

(define-read-only (get-urgent-requests-by-type (equipment-type (string-ascii 64)))
    (match (map-get? urgent-requests { equipment-type: equipment-type })
        urgent-data (ok (get request-ids urgent-data))
        (ok (list))
    )
)

(define-public (match-donation-to-request (donation-id uint))
    (let (
            (donation (unwrap! (map-get? donations { donation-id: donation-id })
                ERR-DONATION-NOT-FOUND
            ))
            (equipment-type (get equipment-type donation))
            (donation-quantity (get quantity donation))
            (urgent-list (default-to { request-ids: (list) }
                (map-get? urgent-requests { equipment-type: equipment-type })
            ))
        )
        (asserts! (is-eq tx-sender (get donor donation)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status donation) "pending") ERR-INVALID-STATUS)
        (asserts! (> (len (get request-ids urgent-list)) u0)
            ERR-NO-MATCHING-DONATIONS
        )
        (let ((best-request-id (unwrap! (element-at (get request-ids urgent-list) u0)
                ERR-NO-MATCHING-DONATIONS
            )))
            (let ((request (unwrap!
                    (map-get? equipment-requests { request-id: best-request-id })
                    ERR-REQUEST-NOT-FOUND
                )))
                (asserts! (<= (get quantity-needed request) donation-quantity)
                    ERR-INVALID-DONATION
                )
                (map-set equipment-requests { request-id: best-request-id }
                    (merge request {
                        status: "matched",
                        matched-donation-id: (some donation-id),
                    })
                )
                (map-set donations { donation-id: donation-id }
                    (merge donation {
                        recipient: (get requester request),
                        status: "matched",
                    })
                )
                (let ((updated-list (unwrap!
                        (slice? (get request-ids urgent-list) u1
                            (len (get request-ids urgent-list))
                        )
                        ERR-INVALID-DONATION
                    )))
                    (map-set urgent-requests { equipment-type: equipment-type } { request-ids: updated-list })
                )
                (ok best-request-id)
            )
        )
    )
)

(define-read-only (is-donation-expired (donation-id uint))
    (let ((donation (unwrap! (map-get? donations { donation-id: donation-id })
            ERR-DONATION-NOT-FOUND
        )))
        (match (get expiration-date donation)
            expiry-block (ok (>= stacks-block-height expiry-block))
            (ok false)
        )
    )
)

(define-read-only (get-valid-donations-by-type (equipment-type (string-ascii 64)))
    (ok (list))
)

;; ===== MEDICAL EQUIPMENT INVENTORY MANAGEMENT SYSTEM =====
;; Independent feature for tracking equipment lifecycle and maintenance

;; New error constants
(define-constant ERR-EQUIPMENT-NOT-FOUND (err u200))
(define-constant ERR-INVALID-CONDITION-RATING (err u201))
(define-constant ERR-MAINTENANCE-OVERDUE (err u202))
(define-constant ERR-EQUIPMENT-OUT-OF-SERVICE (err u203))
(define-constant ERR-INVALID-UTILIZATION (err u204))

;; New data variables
(define-data-var equipment-counter uint u0)
(define-data-var maintenance-threshold uint u1000) ;; blocks between maintenance

;; Equipment inventory tracking
(define-map equipment-inventory
    { equipment-id: uint }
    {
        equipment-type: (string-ascii 64),
        serial-number: (string-ascii 32),
        manufacturer: (string-ascii 64),
        model: (string-ascii 64),
        acquisition-date: uint,
        condition-rating: uint, ;; 1-5 scale
        service-status: (string-ascii 20), ;; active, maintenance, retired
        location: (string-ascii 128),
        last-maintenance: uint,
        next-maintenance-due: uint,
        total-usage-hours: uint,
        registered-by: principal,
    }
)

;; Maintenance records
(define-map maintenance-records
    {
        equipment-id: uint,
        maintenance-id: uint,
    }
    {
        maintenance-type: (string-ascii 32), ;; routine, repair, calibration
        performed-by: principal,
        maintenance-date: uint,
        cost: uint,
        notes: (string-ascii 256),
        next-due-date: uint,
    }
)

;; Equipment utilization tracking
(define-map equipment-utilization
    { equipment-id: uint }
    {
        total-assignments: uint,
        current-assignment: (optional principal),
        assignment-start: (optional uint),
        utilization-rate: uint, ;; percentage
        efficiency-score: uint, ;; 1-100
    }
)

;; Equipment categories for analytics
(define-map category-inventory
    { equipment-type: (string-ascii 64) }
    { equipment-ids: (list 200 uint) }
)

;; Location-based inventory
(define-map location-inventory
    { location: (string-ascii 128) }
    { equipment-ids: (list 100 uint) }
)

;; === PUBLIC FUNCTIONS ===

;; Register new equipment in inventory
(define-public (register-equipment
        (equipment-type (string-ascii 64))
        (serial-number (string-ascii 32))
        (manufacturer (string-ascii 64))
        (model (string-ascii 64))
        (location (string-ascii 128))
        (initial-condition uint)
    )
    (let (
            (equipment-id (var-get equipment-counter))
            (category-list (default-to { equipment-ids: (list) }
                (map-get? category-inventory { equipment-type: equipment-type })
            ))
            (location-list (default-to { equipment-ids: (list) }
                (map-get? location-inventory { location: location })
            ))
        )
        (asserts! (and (>= initial-condition u1) (<= initial-condition u5))
            ERR-INVALID-CONDITION-RATING
        )
        (asserts! (< (len (get equipment-ids category-list)) u200)
            ERR-INVALID-DONATION
        )
        (asserts! (< (len (get equipment-ids location-list)) u100)
            ERR-INVALID-DONATION
        )

        ;; Register equipment
        (map-set equipment-inventory { equipment-id: equipment-id } {
            equipment-type: equipment-type,
            serial-number: serial-number,
            manufacturer: manufacturer,
            model: model,
            acquisition-date: stacks-block-height,
            condition-rating: initial-condition,
            service-status: "active",
            location: location,
            last-maintenance: stacks-block-height,
            next-maintenance-due: (+ stacks-block-height (var-get maintenance-threshold)),
            total-usage-hours: u0,
            registered-by: tx-sender,
        })

        ;; Initialize utilization tracking
        (map-set equipment-utilization { equipment-id: equipment-id } {
            total-assignments: u0,
            current-assignment: none,
            assignment-start: none,
            utilization-rate: u0,
            efficiency-score: u100,
        })

        ;; Update category inventory
        (map-set category-inventory { equipment-type: equipment-type } { equipment-ids: (unwrap!
            (as-max-len? (append (get equipment-ids category-list) equipment-id)
                u200
            )
            ERR-INVALID-DONATION
        ) }
        )

        ;; Update location inventory
        (map-set location-inventory { location: location } { equipment-ids: (unwrap!
            (as-max-len? (append (get equipment-ids location-list) equipment-id)
                u100
            )
            ERR-INVALID-DONATION
        ) }
        )

        (var-set equipment-counter (+ equipment-id u1))
        (ok equipment-id)
    )
)

;; Record maintenance activity
(define-public (record-maintenance
        (equipment-id uint)
        (maintenance-type (string-ascii 32))
        (cost uint)
        (notes (string-ascii 256))
        (new-condition-rating uint)
    )
    (let (
            (equipment (unwrap!
                (map-get? equipment-inventory { equipment-id: equipment-id })
                ERR-EQUIPMENT-NOT-FOUND
            ))
            (maintenance-id stacks-block-height)
            (next-due (+ stacks-block-height (var-get maintenance-threshold)))
        )
        (asserts! (and (>= new-condition-rating u1) (<= new-condition-rating u5))
            ERR-INVALID-CONDITION-RATING
        )

        ;; Record maintenance
        (map-set maintenance-records {
            equipment-id: equipment-id,
            maintenance-id: maintenance-id,
        } {
            maintenance-type: maintenance-type,
            performed-by: tx-sender,
            maintenance-date: stacks-block-height,
            cost: cost,
            notes: notes,
            next-due-date: next-due,
        })

        ;; Update equipment status
        (map-set equipment-inventory { equipment-id: equipment-id }
            (merge equipment {
                condition-rating: new-condition-rating,
                last-maintenance: stacks-block-height,
                next-maintenance-due: next-due,
                service-status: (if (< new-condition-rating u3)
                    "maintenance"
                    "active"
                ),
            })
        )

        (ok maintenance-id)
    )
)

;; Assign equipment to user
(define-public (assign-equipment
        (equipment-id uint)
        (assignee principal)
    )
    (let (
            (equipment (unwrap!
                (map-get? equipment-inventory { equipment-id: equipment-id })
                ERR-EQUIPMENT-NOT-FOUND
            ))
            (utilization (unwrap!
                (map-get? equipment-utilization { equipment-id: equipment-id })
                ERR-EQUIPMENT-NOT-FOUND
            ))
        )
        (asserts! (is-eq (get service-status equipment) "active")
            ERR-EQUIPMENT-OUT-OF-SERVICE
        )
        (asserts! (is-none (get current-assignment utilization))
            ERR-INVALID-UTILIZATION
        )
        (asserts! (< stacks-block-height (get next-maintenance-due equipment))
            ERR-MAINTENANCE-OVERDUE
        )

        ;; Update utilization
        (map-set equipment-utilization { equipment-id: equipment-id }
            (merge utilization {
                current-assignment: (some assignee),
                assignment-start: (some stacks-block-height),
                total-assignments: (+ (get total-assignments utilization) u1),
            })
        )

        (ok true)
    )
)

;; Return equipment from assignment
(define-public (return-equipment
        (equipment-id uint)
        (usage-hours uint)
    )
    (let (
            (equipment (unwrap!
                (map-get? equipment-inventory { equipment-id: equipment-id })
                ERR-EQUIPMENT-NOT-FOUND
            ))
            (utilization (unwrap!
                (map-get? equipment-utilization { equipment-id: equipment-id })
                ERR-EQUIPMENT-NOT-FOUND
            ))
        )
        (asserts! (is-some (get current-assignment utilization))
            ERR-INVALID-UTILIZATION
        )
        (asserts!
            (or
                (is-eq tx-sender
                    (unwrap-panic (get current-assignment utilization))
                )
                (is-eq tx-sender (get registered-by equipment))
            )
            ERR-NOT-AUTHORIZED
        )

        ;; Calculate new utilization metrics
        (let (
                (assignment-duration (- stacks-block-height
                    (unwrap-panic (get assignment-start utilization))
                ))
                (new-total-hours (+ (get total-usage-hours equipment) usage-hours))
                (new-utilization-rate (/ (* usage-hours u100) assignment-duration))
            )
            ;; Update equipment
            (map-set equipment-inventory { equipment-id: equipment-id }
                (merge equipment { total-usage-hours: new-total-hours })
            )

            ;; Update utilization
            (map-set equipment-utilization { equipment-id: equipment-id }
                (merge utilization {
                    current-assignment: none,
                    assignment-start: none,
                    utilization-rate: new-utilization-rate,
                    efficiency-score: (let ((new-score (+ (get efficiency-score utilization)
                            (/ new-utilization-rate u10)
                        )))
                        (if (> new-score u100)
                            u100
                            new-score
                        )
                    ),
                })
            )
        )

        (ok true)
    )
)

;; === READ-ONLY FUNCTIONS ===

;; Get equipment details
(define-read-only (get-equipment (equipment-id uint))
    (match (map-get? equipment-inventory { equipment-id: equipment-id })
        equipment (ok equipment)
        ERR-EQUIPMENT-NOT-FOUND
    )
)

;; Get equipment utilization stats
(define-read-only (get-equipment-utilization (equipment-id uint))
    (match (map-get? equipment-utilization { equipment-id: equipment-id })
        utilization (ok utilization)
        ERR-EQUIPMENT-NOT-FOUND
    )
)

;; Get equipment by category
(define-read-only (get-equipment-by-category (equipment-type (string-ascii 64)))
    (match (map-get? category-inventory { equipment-type: equipment-type })
        category-data (ok (get equipment-ids category-data))
        (ok (list))
    )
)

;; Get equipment by location
(define-read-only (get-equipment-by-location (location (string-ascii 128)))
    (match (map-get? location-inventory { location: location })
        location-data (ok (get equipment-ids location-data))
        (ok (list))
    )
)

;; Check if maintenance is overdue
(define-read-only (is-maintenance-overdue (equipment-id uint))
    (let ((equipment (unwrap! (map-get? equipment-inventory { equipment-id: equipment-id })
            ERR-EQUIPMENT-NOT-FOUND
        )))
        (ok (>= stacks-block-height (get next-maintenance-due equipment)))
    )
)

;; Get maintenance history for equipment
(define-read-only (get-maintenance-record
        (equipment-id uint)
        (maintenance-id uint)
    )
    (match (map-get? maintenance-records {
        equipment-id: equipment-id,
        maintenance-id: maintenance-id,
    })
        record (ok record)
        ERR-EQUIPMENT-NOT-FOUND
    )
)

;; Calculate equipment efficiency score
(define-read-only (calculate-equipment-efficiency (equipment-id uint))
    (let (
            (equipment (unwrap!
                (map-get? equipment-inventory { equipment-id: equipment-id })
                ERR-EQUIPMENT-NOT-FOUND
            ))
            (utilization (unwrap!
                (map-get? equipment-utilization { equipment-id: equipment-id })
                ERR-EQUIPMENT-NOT-FOUND
            ))
            (condition-factor (* (get condition-rating equipment) u20))
            (utilization-factor (get utilization-rate utilization))
            (age-penalty (/ (- stacks-block-height (get acquisition-date equipment)) u1000))
            (age-factor (- u100
                (if (> age-penalty u50)
                    u50
                    age-penalty
                )))
        )
        (ok (/ (+ condition-factor utilization-factor age-factor) u3))
    )
)

(define-private (check-donation-validity (donation-id uint))
    (let ((donation (unwrap-panic (map-get? donations { donation-id: donation-id }))))
        (match (get expiration-date donation)
            expiry-block (< stacks-block-height expiry-block)
            true
        )
    )
)

(define-map delegated-verifiers
    {
        recipient: principal,
        verifier: principal,
    }
    { allowed: bool }
)

(define-public (authorize-verifier (verifier principal))
    (begin
        (map-set delegated-verifiers {
            recipient: tx-sender,
            verifier: verifier,
        } { allowed: true }
        )
        (ok true)
    )
)

(define-public (revoke-verifier (verifier principal))
    (begin
        (map-set delegated-verifiers {
            recipient: tx-sender,
            verifier: verifier,
        } { allowed: false }
        )
        (ok true)
    )
)

(define-public (verify-donation-delegated
        (donation-id uint)
        (condition-rating uint)
        (notes (string-ascii 128))
    )
    (let (
            (donation (unwrap! (map-get? donations { donation-id: donation-id })
                ERR-DONATION-NOT-FOUND
            ))
            (recipient (get recipient donation))
            (delegated (default-to { allowed: false }
                (map-get? delegated-verifiers {
                    recipient: recipient,
                    verifier: tx-sender,
                })
            ))
        )
        (asserts! (get allowed delegated) ERR-NOT-AUTHORIZED)
        (asserts! (and (>= condition-rating u1) (<= condition-rating u5))
            ERR-INVALID-CONDITION
        )
        (asserts!
            (is-none (map-get? donation-verifications { donation-id: donation-id }))
            ERR-ALREADY-VERIFIED
        )
        (map-set donation-verifications { donation-id: donation-id } {
            verified: true,
            condition-rating: condition-rating,
            verification-timestamp: stacks-block-height,
            notes: notes,
        })
        (let (
                (donor (get donor donation))
                (current-rep (default-to {
                    total-donations: u0,
                    verified-donations: u0,
                    average-rating: u0,
                }
                    (map-get? donor-reputation { donor: donor })
                ))
            )
            (let (
                    (new-verified (+ (get verified-donations current-rep) u1))
                    (new-total-rating (+
                        (* (get average-rating current-rep)
                            (get verified-donations current-rep)
                        )
                        condition-rating
                    ))
                    (new-average (/ new-total-rating new-verified))
                )
                (map-set donor-reputation { donor: donor } {
                    total-donations: (get total-donations current-rep),
                    verified-donations: new-verified,
                    average-rating: new-average,
                })
            )
        )
        (ok true)
    )
)
