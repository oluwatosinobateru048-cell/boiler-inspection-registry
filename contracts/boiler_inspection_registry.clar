;; title: boiler_inspection_registry
;; version: 1.0.0
;; summary: Smart contract for Boiler Inspection Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INSPECTION-FAILED u500)

(define-constant CONTRACT-OWNER tx-sender)

(define-data-var next-boiler-id uint u1)
(define-data-var next-inspection-id uint u1)

(define-map boilers
  { boiler-id: uint }
  {
    location: (string-ascii 100),
    owner: principal,
    model: (string-ascii 50),
    capacity: uint,
    registered-at: uint,
    last-inspection-id: (optional uint)
  }
)

(define-map inspections
  { inspection-id: uint }
  {
    boiler-id: uint,
    inspector: principal,
    inspection-date: uint,
    status: (string-ascii 20),
    notes: (string-ascii 200),
    next-due: uint
  }
)

(define-map inspector-certifications
  { inspector: principal }
  {
    certified: bool,
    certification-level: (string-ascii 30),
    expires-at: uint
  }
)

(define-read-only (get-boiler (boiler-id uint))
  (map-get? boilers { boiler-id: boiler-id })
)

(define-read-only (get-inspection (inspection-id uint))
  (map-get? inspections { inspection-id: inspection-id })
)

(define-read-only (is-inspector-certified (inspector principal))
  (match (map-get? inspector-certifications { inspector: inspector })
    cert-data (get certified cert-data)
    false
  )
)

(define-public (register-boiler (location (string-ascii 100)) (model (string-ascii 50)) (capacity uint))
  (let (
    (boiler-id (var-get next-boiler-id))
  )
    (if (> capacity u0)
      (begin
        (map-set boilers
          { boiler-id: boiler-id }
          {
            location: location,
            owner: tx-sender,
            model: model,
            capacity: capacity,
            registered-at: burn-block-height,
            last-inspection-id: none
          }
        )
        (var-set next-boiler-id (+ boiler-id u1))
        (ok boiler-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (certify-inspector (inspector principal) (level (string-ascii 30)) (expires-at uint))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (begin
      (map-set inspector-certifications
        { inspector: inspector }
        {
          certified: true,
          certification-level: level,
          expires-at: expires-at
        }
      )
      (ok true)
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-public (submit-inspection (boiler-id uint) (status (string-ascii 20)) (notes (string-ascii 200)) (next-due uint))
  (let (
    (boiler (map-get? boilers { boiler-id: boiler-id }))
    (inspection-id (var-get next-inspection-id))
    (is-certified (is-inspector-certified tx-sender))
  )
    (if (is-some boiler)
      (if is-certified
        (begin
          (map-set inspections
            { inspection-id: inspection-id }
            {
              boiler-id: boiler-id,
              inspector: tx-sender,
              inspection-date: burn-block-height,
              status: status,
              notes: notes,
              next-due: next-due
            }
          )
          (map-set boilers
            { boiler-id: boiler-id }
            (merge (unwrap-panic boiler) { last-inspection-id: (some inspection-id) })
          )
          (var-set next-inspection-id (+ inspection-id u1))
          (ok inspection-id)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (revoke-inspector-certification (inspector principal))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (begin
      (map-set inspector-certifications
        { inspector: inspector }
        {
          certified: false,
          certification-level: "",
          expires-at: u0
        }
      )
      (ok true)
    )
    (err ERR-UNAUTHORIZED)
  )
)
