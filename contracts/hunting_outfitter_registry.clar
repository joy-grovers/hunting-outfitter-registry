;; title: hunting_outfitter_registry
;; version: 1.0.0
;; summary: Smart contract for Hunting Outfitter Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var next-outfitter-id uint u1)
(define-data-var total-registered uint u0)

(define-map outfitters
  { id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 100),
    license-number: (string-ascii 50),
    created-at: uint,
    active: bool,
    rating: uint
  }
)

(define-map outfitter-by-owner
  { owner: principal }
  { id: uint }
)

(define-map licenses
  { license-number: (string-ascii 50) }
  { outfitter-id: uint, expires-at: uint }
)

(define-read-only (get-outfitter (id uint))
  (map-get? outfitters { id: id })
)

(define-read-only (get-outfitter-by-owner (owner principal))
  (map-get? outfitter-by-owner { owner: owner })
)

(define-read-only (get-license-info (license-number (string-ascii 50)))
  (map-get? licenses { license-number: license-number })
)

(define-public (register-outfitter
  (name (string-ascii 100))
  (location (string-ascii 100))
  (license-number (string-ascii 50))
  (license-expiry uint)
)
  (let
    (
      (outfitter-id (var-get next-outfitter-id))
    )
    (if (is-some (map-get? outfitter-by-owner { owner: tx-sender }))
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set outfitters
          { id: outfitter-id }
          {
            owner: tx-sender,
            name: name,
            location: location,
            license-number: license-number,
            created-at: burn-block-height,
            active: true,
            rating: u0
          }
        )
        (map-set outfitter-by-owner
          { owner: tx-sender }
          { id: outfitter-id }
        )
        (map-set licenses
          { license-number: license-number }
          { outfitter-id: outfitter-id, expires-at: license-expiry }
        )
        (var-set next-outfitter-id (+ outfitter-id u1))
        (var-set total-registered (+ (var-get total-registered) u1))
        (ok outfitter-id)
      )
    )
  )
)

(define-public (update-rating (id uint) (new-rating uint))
  (let
    (
      (outfitter (map-get? outfitters { id: id }))
    )
    (match outfitter
      outfitter-data
      (if (>= new-rating u0)
        (if (<= new-rating u100)
          (begin
            (map-set outfitters
              { id: id }
              (merge outfitter-data { rating: new-rating })
            )
            (ok true)
          )
          (err ERR-INVALID-INPUT)
        )
        (err ERR-INVALID-INPUT)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-outfitter (id uint))
  (let
    (
      (outfitter (map-get? outfitters { id: id }))
    )
    (match outfitter
      outfitter-data
      (if (is-eq (get owner outfitter-data) tx-sender)
        (begin
          (map-set outfitters
            { id: id }
            (merge outfitter-data { active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (renew-license (id uint) (new-expiry uint))
  (let
    (
      (outfitter (map-get? outfitters { id: id }))
    )
    (match outfitter
      outfitter-data
      (if (is-eq (get owner outfitter-data) tx-sender)
        (let
          (
            (license-num (get license-number outfitter-data))
          )
          (map-set licenses
            { license-number: license-num }
            { outfitter-id: id, expires-at: new-expiry }
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
