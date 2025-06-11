(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-DONATION (err u101))
(define-constant ERR-DONATION-NOT-FOUND (err u102))
(define-constant ERR-INVALID-STATUS (err u103))

(define-data-var admin principal tx-sender)
(define-data-var donation-counter uint u0)

(define-map donations
    { donation-id: uint }
    {
        donor: principal,
        equipment-type: (string-ascii 64),
        quantity: uint,
        recipient: principal,
        status: (string-ascii 20),
        timestamp: uint,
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
