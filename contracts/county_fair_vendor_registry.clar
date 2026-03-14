;; title: county_fair_vendor_registry
;; version: 1.0.0
;; summary: Smart contract for County Fair Vendor Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-REGISTERED u409)
(define-constant ERR-INVALID-INPUT u400)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var total-vendors uint u0)
(define-data-var fair-active bool true)

(define-map vendors
  { vendor-id: uint }
  {
    name: (string-ascii 100),
    owner: principal,
    booth-category: (string-ascii 50),
    booth-number: uint,
    registration-fee: uint,
    active: bool,
    created-at: uint
  }
)

(define-map vendor-by-owner
  { owner: principal }
  { vendor-id: uint }
)

(define-map booth-assignments
  { booth-number: uint }
  { vendor-id: uint }
)

(define-read-only (get-vendor (vendor-id uint))
  (map-get? vendors { vendor-id: vendor-id })
)

(define-read-only (get-booth-assignment (booth-number uint))
  (map-get? booth-assignments { booth-number: booth-number })
)

(define-read-only (get-vendor-count)
  (ok (var-get total-vendors))
)

(define-public (register-vendor (name (string-ascii 100)) (category (string-ascii 50)) (booth-number uint) (fee uint))
  (let
    (
      (vendor-id (+ (var-get total-vendors) u1))
      (existing-vendor (map-get? vendor-by-owner { owner: tx-sender }))
    )
    (if (is-some existing-vendor)
      (err ERR-ALREADY-REGISTERED)
      (if (and (> (len name) u0) (> (len category) u0))
        (begin
          (map-set vendors
            { vendor-id: vendor-id }
            {
              name: name,
              owner: tx-sender,
              booth-category: category,
              booth-number: booth-number,
              registration-fee: fee,
              active: true,
              created-at: burn-block-height
            }
          )
          (map-set vendor-by-owner
            { owner: tx-sender }
            { vendor-id: vendor-id }
          )
          (map-set booth-assignments
            { booth-number: booth-number }
            { vendor-id: vendor-id }
          )
          (var-set total-vendors vendor-id)
          (ok vendor-id)
        )
        (err ERR-INVALID-INPUT)
      )
    )
  )
)

(define-public (update-vendor-status (vendor-id uint) (active bool))
  (let
    (
      (vendor (map-get? vendors { vendor-id: vendor-id }))
    )
    (match vendor
      vendor-data
      (if (is-eq (get owner vendor-data) tx-sender)
        (begin
          (map-set vendors
            { vendor-id: vendor-id }
            (merge vendor-data { active: active })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deregister-vendor (vendor-id uint))
  (let
    (
      (vendor (map-get? vendors { vendor-id: vendor-id }))
    )
    (match vendor
      vendor-data
      (if (is-eq (get owner vendor-data) tx-sender)
        (begin
          (map-delete vendors { vendor-id: vendor-id })
          (map-delete vendor-by-owner { owner: tx-sender })
          (map-delete booth-assignments { booth-number: (get booth-number vendor-data) })
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (toggle-fair-status (active bool))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (begin
      (var-set fair-active active)
      (ok active)
    )
    (err ERR-UNAUTHORIZED)
  )
)
