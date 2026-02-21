;; title: blood_bank_donor_management
;; version: 1.0.0
;; summary: Smart contract for Blood Bank Donor Management

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INELIGIBLE u403)

(define-data-var donor-counter uint u0)
(define-data-var total-donations uint u0)

(define-map donors
  { donor-id: uint }
  { address: principal, blood-type: (string-ascii 3), registration-date: uint, last-donation-date: uint, donation-count: uint, eligible: bool }
)

(define-map donor-addresses
  { donor-address: principal }
  { donor-id: uint }
)

(define-map donation-records
  { donation-id: uint }
  { donor-id: uint, donation-date: uint, volume-ml: uint, blood-type: (string-ascii 3) }
)

(define-read-only (get-donor (donor-id uint))
  (map-get? donors { donor-id: donor-id })
)

(define-read-only (get-donor-by-address (donor-address principal))
  (let ((donor-record (map-get? donor-addresses { donor-address: donor-address })))
    (if (is-some donor-record)
      (ok (map-get? donors { donor-id: (get donor-id (unwrap! donor-record (err ERR-NOT-FOUND))) }))
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-total-donations-count)
  (ok (var-get total-donations))
)

(define-public (register-donor (blood-type (string-ascii 3)))
  (let ((new-donor-id (+ (var-get donor-counter) u1)))
    (if (is-some (map-get? donor-addresses { donor-address: tx-sender }))
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set donors
          { donor-id: new-donor-id }
          { address: tx-sender, blood-type: blood-type, registration-date: burn-block-height, last-donation-date: u0, donation-count: u0, eligible: true }
        )
        (map-set donor-addresses
          { donor-address: tx-sender }
          { donor-id: new-donor-id }
        )
        (var-set donor-counter new-donor-id)
        (ok new-donor-id)
      )
    )
  )
)

(define-public (record-donation (volume-ml uint))
  (let ((donor-record (map-get? donor-addresses { donor-address: tx-sender })))
    (if (is-none donor-record)
      (err ERR-NOT-FOUND)
      (let ((donor-id (get donor-id (unwrap! donor-record (err ERR-NOT-FOUND))))
            (donor-data (unwrap! (map-get? donors { donor-id: donor-id }) (err ERR-NOT-FOUND)))
            (donation-id (+ (var-get total-donations) u1)))
        (if (not (get eligible donor-data))
          (err ERR-INELIGIBLE)
          (begin
            (map-set donors
              { donor-id: donor-id }
              { address: (get address donor-data), blood-type: (get blood-type donor-data), registration-date: (get registration-date donor-data), last-donation-date: burn-block-height, donation-count: (+ (get donation-count donor-data) u1), eligible: true }
            )
            (map-set donation-records
              { donation-id: donation-id }
              { donor-id: donor-id, donation-date: burn-block-height, volume-ml: volume-ml, blood-type: (get blood-type donor-data) }
            )
            (var-set total-donations donation-id)
            (ok donation-id)
          )
        )
      )
    )
  )
)

(define-public (update-donor-eligibility (donor-id uint) (eligible bool))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    (err ERR-UNAUTHORIZED)
    (let ((donor-data (unwrap! (map-get? donors { donor-id: donor-id }) (err ERR-NOT-FOUND))))
      (begin
        (map-set donors
          { donor-id: donor-id }
          { address: (get address donor-data), blood-type: (get blood-type donor-data), registration-date: (get registration-date donor-data), last-donation-date: (get last-donation-date donor-data), donation-count: (get donation-count donor-data), eligible: eligible }
        )
        (ok true)
      )
    )
  )
)

(define-public (get-donor-donation-history (donor-id uint))
  (let ((donor-data (map-get? donors { donor-id: donor-id })))
    (if (is-some donor-data)
      (ok (get donation-count (unwrap! donor-data (err ERR-NOT-FOUND))))
      (err ERR-NOT-FOUND)
    )
  )
)
