;; title: chemical_storage_facility_registry
;; version: 1.0.0
;; summary: Smart contract for Chemical Storage Facility Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-CAPACITY-EXCEEDED u413)

(define-data-var facility-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map facilities
  { facility-id: uint }
  {
    name: (string-ascii 100),
    location: (string-ascii 150),
    owner: principal,
    max-capacity: uint,
    current-volume: uint,
    chemical-types: uint,
    created-at: uint,
    is-active: bool
  }
)

(define-map chemical-inventory
  { facility-id: uint, chemical-id: uint }
  {
    chemical-name: (string-ascii 80),
    quantity: uint,
    hazard-level: uint,
    last-updated: uint
  }
)

(define-map facility-approvals
  { facility-id: uint, inspector: principal }
  { approval-date: uint, expiry-date: uint, is-approved: bool }
)

(define-read-only (get-facility (facility-id uint))
  (map-get? facilities { facility-id: facility-id })
)

(define-read-only (get-chemical (facility-id uint) (chemical-id uint))
  (map-get? chemical-inventory { facility-id: facility-id, chemical-id: chemical-id })
)

(define-read-only (get-facility-approval (facility-id uint) (inspector principal))
  (map-get? facility-approvals { facility-id: facility-id, inspector: inspector })
)

(define-public (register-facility (name (string-ascii 100)) (location (string-ascii 150)) (max-capacity uint))
  (let ((new-id (+ (var-get facility-counter) u1)))
    (if (> max-capacity u0)
      (begin
        (map-set facilities
          { facility-id: new-id }
          {
            name: name,
            location: location,
            owner: tx-sender,
            max-capacity: max-capacity,
            current-volume: u0,
            chemical-types: u0,
            created-at: burn-block-height,
            is-active: true
          }
        )
        (var-set facility-counter new-id)
        (ok new-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (add-chemical (facility-id uint) (chemical-id uint) (chemical-name (string-ascii 80)) (quantity uint) (hazard-level uint))
  (let ((facility (map-get? facilities { facility-id: facility-id })))
    (match facility
      facility-data
      (if (is-eq (get owner facility-data) tx-sender)
        (if (<= (+ (get current-volume facility-data) quantity) (get max-capacity facility-data))
          (begin
            (map-set chemical-inventory
              { facility-id: facility-id, chemical-id: chemical-id }
              {
                chemical-name: chemical-name,
                quantity: quantity,
                hazard-level: hazard-level,
                last-updated: burn-block-height
              }
            )
            (map-set facilities
              { facility-id: facility-id }
              (merge facility-data { current-volume: (+ (get current-volume facility-data) quantity) })
            )
            (ok true)
          )
          (err ERR-CAPACITY-EXCEEDED)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-chemical-quantity (facility-id uint) (chemical-id uint) (new-quantity uint))
  (let ((facility (map-get? facilities { facility-id: facility-id }))
        (chemical (map-get? chemical-inventory { facility-id: facility-id, chemical-id: chemical-id })))
    (match facility
      facility-data
      (if (is-eq (get owner facility-data) tx-sender)
        (match chemical
          chem-data
          (begin
            (map-set chemical-inventory
              { facility-id: facility-id, chemical-id: chemical-id }
              (merge chem-data { quantity: new-quantity, last-updated: burn-block-height })
            )
            (ok true)
          )
          (err ERR-NOT-FOUND)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (approve-facility (facility-id uint) (expiry-blocks uint))
  (let ((facility (map-get? facilities { facility-id: facility-id })))
    (if (is-eq tx-sender (var-get contract-owner))
      (match facility
        facility-data
        (begin
          (map-set facility-approvals
            { facility-id: facility-id, inspector: tx-sender }
            {
              approval-date: burn-block-height,
              expiry-date: (+ burn-block-height expiry-blocks),
              is-approved: true
            }
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (deactivate-facility (facility-id uint))
  (let ((facility (map-get? facilities { facility-id: facility-id })))
    (match facility
      facility-data
      (if (is-eq (get owner facility-data) tx-sender)
        (begin
          (map-set facilities
            { facility-id: facility-id }
            (merge facility-data { is-active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
