;; title: building_envelope_inspector_registry
;; version: 1.0.0
;; summary: Smart contract for Building Envelope Inspector Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var total-inspectors uint u0)
(define-data-var registry-active bool true)

(define-map inspectors
  { inspector-id: uint }
  {
    address: principal,
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    certification-level: (string-ascii 20),
    registered-at: uint,
    is-active: bool,
    inspection-count: uint
  }
)

(define-map inspector-by-address
  { address: principal }
  { inspector-id: uint }
)

(define-map inspections
  { inspection-id: uint }
  {
    inspector-id: uint,
    property-address: (string-ascii 150),
    inspection-date: uint,
    status: (string-ascii 20),
    notes: (string-ascii 500)
  }
)

(define-data-var total-inspections uint u0)

(define-public (register-inspector (name (string-ascii 100)) (license-number (string-ascii 50)) (certification-level (string-ascii 20)))
  (let
    (
      (existing (map-get? inspector-by-address { address: tx-sender }))
      (new-id (+ (var-get total-inspectors) u1))
    )
    (if (is-some existing)
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set inspectors
          { inspector-id: new-id }
          {
            address: tx-sender,
            name: name,
            license-number: license-number,
            certification-level: certification-level,
            registered-at: burn-block-height,
            is-active: true,
            inspection-count: u0
          }
        )
        (map-set inspector-by-address
          { address: tx-sender }
          { inspector-id: new-id }
        )
        (var-set total-inspectors new-id)
        (ok new-id)
      )
    )
  )
)

(define-public (log-inspection (property-address (string-ascii 150)) (status (string-ascii 20)) (notes (string-ascii 500)))
  (let
    (
      (inspector-lookup (map-get? inspector-by-address { address: tx-sender }))
      (new-inspection-id (+ (var-get total-inspections) u1))
    )
    (match inspector-lookup
      inspector-record
      (let
        (
          (inspector-id (get inspector-id inspector-record))
          (inspector-data (map-get? inspectors { inspector-id: inspector-id }))
        )
        (match inspector-data
          inspector
          (begin
            (if (not (get is-active inspector))
              (err ERR-UNAUTHORIZED)
              (begin
                (map-set inspections
                  { inspection-id: new-inspection-id }
                  {
                    inspector-id: inspector-id,
                    property-address: property-address,
                    inspection-date: burn-block-height,
                    status: status,
                    notes: notes
                  }
                )
                (map-set inspectors
                  { inspector-id: inspector-id }
                  (merge inspector { inspection-count: (+ (get inspection-count inspector) u1) })
                )
                (var-set total-inspections new-inspection-id)
                (ok new-inspection-id)
              )
            )
          )
          (err ERR-NOT-FOUND)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-inspector (inspector-id uint))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    (err ERR-UNAUTHORIZED)
    (let
      ((inspector-data (map-get? inspectors { inspector-id: inspector-id })))
      (match inspector-data
        inspector
        (begin
          (map-set inspectors
            { inspector-id: inspector-id }
            (merge inspector { is-active: false })
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
    )
  )
)

(define-read-only (get-inspector (inspector-id uint))
  (map-get? inspectors { inspector-id: inspector-id })
)

(define-read-only (get-inspector-by-address (address principal))
  (let
    ((lookup (map-get? inspector-by-address { address: address })))
    (match lookup
      record
      (map-get? inspectors { inspector-id: (get inspector-id record) })
      none
    )
  )
)

(define-read-only (get-inspection (inspection-id uint))
  (map-get? inspections { inspection-id: inspection-id })
)
