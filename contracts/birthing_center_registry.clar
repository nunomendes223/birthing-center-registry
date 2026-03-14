;; title: birthing_center_registry
;; version: 1.0.0
;; summary: Smart contract for Birthing Center Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-DATA u400)

(define-data-var total-centers uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map centers
  { center-id: uint }
  {
    name: (string-ascii 100),
    address: (string-ascii 200),
    phone: (string-ascii 20),
    capacity: uint,
    certified: bool,
    created-at: uint,
    owner: principal
  }
)

(define-map center-staff
  { center-id: uint, staff-id: uint }
  {
    name: (string-ascii 100),
    role: (string-ascii 50),
    license-number: (string-ascii 50),
    verified: bool
  }
)

(define-map center-availability
  { center-id: uint }
  { available-beds: uint, total-beds: uint }
)

(define-read-only (get-center-info (center-id uint))
  (map-get? centers { center-id: center-id })
)

(define-read-only (get-available-beds (center-id uint))
  (map-get? center-availability { center-id: center-id })
)

(define-read-only (get-total-centers)
  (ok (var-get total-centers))
)

(define-public (register-center
  (name (string-ascii 100))
  (address (string-ascii 200))
  (phone (string-ascii 20))
  (capacity uint)
)
  (let ((new-id (+ (var-get total-centers) u1)))
    (if (> capacity u0)
      (begin
        (map-set centers
          { center-id: new-id }
          {
            name: name,
            address: address,
            phone: phone,
            capacity: capacity,
            certified: false,
            created-at: burn-block-height,
            owner: tx-sender
          }
        )
        (map-set center-availability
          { center-id: new-id }
          { available-beds: capacity, total-beds: capacity }
        )
        (var-set total-centers new-id)
        (ok new-id)
      )
      (err ERR-INVALID-DATA)
    )
  )
)

(define-public (certify-center (center-id uint))
  (let ((center (map-get? centers { center-id: center-id })))
    (if (is-none center)
      (err ERR-NOT-FOUND)
      (if (is-eq tx-sender (var-get contract-owner))
        (let ((center-data (unwrap! center (err ERR-NOT-FOUND))))
          (map-set centers
            { center-id: center-id }
            (merge center-data { certified: true })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    )
  )
)

(define-public (add-staff
  (center-id uint)
  (staff-id uint)
  (name (string-ascii 100))
  (role (string-ascii 50))
  (license-number (string-ascii 50))
)
  (let ((center (map-get? centers { center-id: center-id })))
    (if (is-none center)
      (err ERR-NOT-FOUND)
      (if (is-eq tx-sender (get owner (unwrap! center (err ERR-NOT-FOUND))))
        (begin
          (map-set center-staff
            { center-id: center-id, staff-id: staff-id }
            {
              name: name,
              role: role,
              license-number: license-number,
              verified: false
            }
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    )
  )
)

(define-public (update-bed-availability (center-id uint) (available-beds uint))
  (let ((center (map-get? centers { center-id: center-id })))
    (if (is-none center)
      (err ERR-NOT-FOUND)
      (if (is-eq tx-sender (get owner (unwrap! center (err ERR-NOT-FOUND))))
        (let ((availability (map-get? center-availability { center-id: center-id })))
          (if (is-some availability)
            (let ((avail-data (unwrap! availability (err ERR-NOT-FOUND))))
              (if (<= available-beds (get total-beds avail-data))
                (begin
                  (map-set center-availability
                    { center-id: center-id }
                    (merge avail-data { available-beds: available-beds })
                  )
                  (ok true)
                )
                (err ERR-INVALID-DATA)
              )
            )
            (err ERR-NOT-FOUND)
          )
        )
        (err ERR-UNAUTHORIZED)
      )
    )
  )
)
