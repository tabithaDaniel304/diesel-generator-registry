;; title: diesel_generator_registry
;; version: 1.0.0
;; summary: Smart contract for Diesel Generator Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var total-generators uint u0)
(define-data-var next-generator-id uint u1)

(define-map generators
  { id: uint }
  {
    owner: principal,
    model: (string-ascii 50),
    capacity-kw: uint,
    status: (string-ascii 20),
    registration-block: uint,
    last-maintenance-block: uint,
    fuel-level: uint
  }
)

(define-map generator-owners
  { owner: principal }
  { count: uint }
)

(define-map maintenance-logs
  { id: uint }
  {
    generator-id: uint,
    maintenance-type: (string-ascii 30),
    performed-block: uint
  }
)

(define-read-only (get-generator-details (id uint))
  (map-get? generators { id: id })
)

(define-read-only (get-generator-count-by-owner (owner principal))
  (map-get? generator-owners { owner: owner })
)

(define-read-only (get-total-registered-generators)
  (ok (var-get total-generators))
)

(define-public (register-generator (model (string-ascii 50)) (capacity-kw uint))
  (let
    (
      (gen-id (var-get next-generator-id))
      (owner-count (default-to { count: u0 } (map-get? generator-owners { owner: tx-sender })))
    )
    (if (is-eq capacity-kw u0)
      (err ERR-INVALID-INPUT)
      (begin
        (map-set generators
          { id: gen-id }
          {
            owner: tx-sender,
            model: model,
            capacity-kw: capacity-kw,
            status: "active",
            registration-block: burn-block-height,
            last-maintenance-block: burn-block-height,
            fuel-level: u100
          }
        )
        (map-set generator-owners
          { owner: tx-sender }
          { count: (+ (get count owner-count) u1) }
        )
        (var-set next-generator-id (+ gen-id u1))
        (var-set total-generators (+ (var-get total-generators) u1))
        (ok gen-id)
      )
    )
  )
)

(define-public (update-fuel-level (id uint) (new-level uint))
  (let
    (
      (generator (map-get? generators { id: id }))
    )
    (match generator
      gen
      (if (is-eq (get owner gen) tx-sender)
        (begin
          (map-set generators
            { id: id }
            (merge gen { fuel-level: new-level })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (set-generator-status (id uint) (new-status (string-ascii 20)))
  (let
    (
      (generator (map-get? generators { id: id }))
    )
    (match generator
      gen
      (if (is-eq (get owner gen) tx-sender)
        (begin
          (map-set generators
            { id: id }
            (merge gen { status: new-status })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (record-maintenance (id uint) (maintenance-type (string-ascii 30)))
  (let
    (
      (generator (map-get? generators { id: id }))
      (log-id (var-get next-generator-id))
    )
    (match generator
      gen
      (if (is-eq (get owner gen) tx-sender)
        (begin
          (map-set maintenance-logs
            { id: log-id }
            {
              generator-id: id,
              maintenance-type: maintenance-type,
              performed-block: burn-block-height
            }
          )
          (map-set generators
            { id: id }
            (merge gen { last-maintenance-block: burn-block-height })
          )
          (ok log-id)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (decommission-generator (id uint))
  (let
    (
      (generator (map-get? generators { id: id }))
    )
    (match generator
      gen
      (if (is-eq (get owner gen) tx-sender)
        (begin
          (map-set generators
            { id: id }
            (merge gen { status: "decommissioned" })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
