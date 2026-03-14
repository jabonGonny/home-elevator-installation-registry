;; title: home_elevator_installation_registry
;; version: 1.0.0
;; summary: Smart contract for Home Elevator Installation Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INSPECTION-FAILED u422)

(define-data-var next-installation-id uint u1)
(define-data-var total-installations uint u0)

(define-map installations
  { installation-id: uint }
  {
    owner: principal,
    property-address: (string-ascii 100),
    installer: principal,
    installation-date: uint,
    last-inspection-date: uint,
    status: (string-ascii 20),
    warranty-expiry: uint
  }
)

(define-map installation-inspections
  { installation-id: uint, inspection-number: uint }
  {
    inspector: principal,
    inspection-date: uint,
    passed: bool,
    notes: (string-ascii 200)
  }
)

(define-map owner-installations
  { owner: principal, index: uint }
  { installation-id: uint }
)

(define-read-only (get-installation (installation-id uint))
  (map-get? installations { installation-id: installation-id })
)

(define-read-only (get-inspection (installation-id uint) (inspection-number uint))
  (map-get? installation-inspections { installation-id: installation-id, inspection-number: inspection-number })
)

(define-read-only (get-total-installations)
  (ok (var-get total-installations))
)

(define-public (register-installation (owner principal) (address (string-ascii 100)) (installer principal) (warranty-months uint))
  (let
    (
      (installation-id (var-get next-installation-id))
      (warranty-expiry (+ burn-block-height (* warranty-months u2400)))
    )
    (if (is-eq (len address) u0)
      (err ERR-INVALID-INPUT)
      (begin
        (map-set installations
          { installation-id: installation-id }
          {
            owner: owner,
            property-address: address,
            installer: installer,
            installation-date: burn-block-height,
            last-inspection-date: u0,
            status: "active",
            warranty-expiry: warranty-expiry
          }
        )
        (map-set owner-installations
          { owner: owner, index: (var-get total-installations) }
          { installation-id: installation-id }
        )
        (var-set next-installation-id (+ installation-id u1))
        (var-set total-installations (+ (var-get total-installations) u1))
        (ok installation-id)
      )
    )
  )
)

(define-public (record-inspection (installation-id uint) (inspector principal) (passed bool) (notes (string-ascii 200)))
  (let
    (
      (installation (map-get? installations { installation-id: installation-id }))
      (inspection-number u1)
    )
    (match installation
      installation-data
      (begin
        (map-set installation-inspections
          { installation-id: installation-id, inspection-number: inspection-number }
          {
            inspector: inspector,
            inspection-date: burn-block-height,
            passed: passed,
            notes: notes
          }
        )
        (map-set installations
          { installation-id: installation-id }
          (merge installation-data { last-inspection-date: burn-block-height })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-installation-status (installation-id uint) (new-status (string-ascii 20)))
  (let
    (
      (installation (map-get? installations { installation-id: installation-id }))
    )
    (if (not (is-eq tx-sender CONTRACT-OWNER))
      (err ERR-UNAUTHORIZED)
      (match installation
        installation-data
        (begin
          (map-set installations
            { installation-id: installation-id }
            (merge installation-data { status: new-status })
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
    )
  )
)

(define-public (verify-warranty-active (installation-id uint))
  (let
    (
      (installation (map-get? installations { installation-id: installation-id }))
    )
    (match installation
      installation-data
      (ok (< burn-block-height (get warranty-expiry installation-data)))
      (err ERR-NOT-FOUND)
    )
  )
)
