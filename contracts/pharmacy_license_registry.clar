;; title: pharmacy_license_registry
;; version: 1.0.0
;; summary: Smart contract for Pharmacy License Registry

;; Error codes
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-EXPIRED u410)

;; Data structures
(define-map licenses
  { pharmacy-id: uint }
  {
    name: (string-ascii 100),
    address: (string-ascii 200),
    license-number: (string-ascii 50),
    expiration-block: uint,
    is-active: bool,
    registered-at: uint,
    owner: principal
  }
)

(define-map license-counter
  { dummy: bool }
  { count: uint }
)

(define-data-var contract-owner principal tx-sender)

;; Initialize counter
(map-set license-counter { dummy: true } { count: u0 })

;; Register a new pharmacy license
(define-public (register-pharmacy (name (string-ascii 100)) (address (string-ascii 200)) (license-number (string-ascii 50)) (expiration-blocks uint))
  (let
    ((counter-entry (map-get? license-counter { dummy: true }))
     (current-count (match counter-entry count-val (get count count-val) u0))
     (pharmacy-id (+ u1 current-count)))
    (if (is-none (map-get? licenses { pharmacy-id: pharmacy-id }))
      (begin
        (map-set licenses
          { pharmacy-id: pharmacy-id }
          {
            name: name,
            address: address,
            license-number: license-number,
            expiration-block: (+ burn-block-height expiration-blocks),
            is-active: true,
            registered-at: burn-block-height,
            owner: tx-sender
          }
        )
        (map-set license-counter { dummy: true } { count: pharmacy-id })
        (ok pharmacy-id)
      )
      (err ERR-ALREADY-EXISTS)
    )
  )
)

;; Renew an existing pharmacy license
(define-public (renew-license (pharmacy-id uint) (additional-blocks uint))
  (let
    ((license (map-get? licenses { pharmacy-id: pharmacy-id })))
    (if (is-none license)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap! license (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set licenses
            { pharmacy-id: pharmacy-id }
            (merge (unwrap! license (err ERR-NOT-FOUND)) { expiration-block: (+ (get expiration-block (unwrap! license (err ERR-NOT-FOUND))) additional-blocks) })
          )
          (ok true)
        )
      )
    )
  )
)

;; Revoke a pharmacy license
(define-public (revoke-license (pharmacy-id uint))
  (let
    ((license (map-get? licenses { pharmacy-id: pharmacy-id })))
    (if (is-none license)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (var-get contract-owner) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set licenses
            { pharmacy-id: pharmacy-id }
            (merge (unwrap! license (err ERR-NOT-FOUND)) { is-active: false })
          )
          (ok true)
        )
      )
    )
  )
)

;; Query license status
(define-read-only (get-license (pharmacy-id uint))
  (map-get? licenses { pharmacy-id: pharmacy-id })
)

;; Check if license is valid and active
(define-read-only (is-license-valid (pharmacy-id uint))
  (let
    ((license (map-get? licenses { pharmacy-id: pharmacy-id })))
    (match license
      lic
      (and
        (get is-active lic)
        (>= (get expiration-block lic) burn-block-height)
      )
      false
    )
  )
)

;; Get total registered pharmacies
(define-read-only (get-total-pharmacies)
  (match (map-get? license-counter { dummy: true }) count-val (get count count-val) u0)
)
