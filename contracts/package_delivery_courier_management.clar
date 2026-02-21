;; title: package_delivery_courier_management
;; version: 1.0.0
;; summary: Smart contract for Package Delivery Courier Management

(define-constant ERR-COURIER-NOT-FOUND u404)
(define-constant ERR-PACKAGE-NOT-FOUND u405)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-ALREADY-DELIVERED u409)

(define-data-var next-courier-id uint u0)
(define-data-var next-package-id uint u0)

(define-map couriers
  { courier-id: uint }
  { name: (string-ascii 50), phone: (string-ascii 20), available: bool, total-deliveries: uint, registration-block: uint }
)

(define-map packages
  { package-id: uint }
  { sender: principal, recipient: principal, courier-id: uint, status: (string-ascii 15), created-block: uint, delivered-block: uint }
)

(define-map package-tracking
  { package-id: uint }
  { location: (string-ascii 100), last-update: uint }
)

(define-public (register-courier (name (string-ascii 50)) (phone (string-ascii 20)))
  (let ((courier-id (var-get next-courier-id)))
    (map-set couriers
      { courier-id: courier-id }
      { name: name, phone: phone, available: true, total-deliveries: u0, registration-block: burn-block-height }
    )
    (var-set next-courier-id (+ courier-id u1))
    (ok courier-id)
  )
)

(define-public (create-package (recipient principal) (courier-id uint))
  (let ((courier (map-get? couriers { courier-id: courier-id }))
        (package-id (var-get next-package-id)))
    (if (is-none courier)
      (err ERR-COURIER-NOT-FOUND)
      (begin
        (map-set packages
          { package-id: package-id }
          { sender: tx-sender, recipient: recipient, courier-id: courier-id, status: "pending", created-block: burn-block-height, delivered-block: u0 }
        )
        (map-set package-tracking
          { package-id: package-id }
          { location: "warehouse", last-update: burn-block-height }
        )
        (var-set next-package-id (+ package-id u1))
        (ok package-id)
      )
    )
  )
)

(define-public (update-package-status (package-id uint) (new-status (string-ascii 15)) (location (string-ascii 100)))
  (let ((package (map-get? packages { package-id: package-id })))
    (if (is-none package)
      (err ERR-PACKAGE-NOT-FOUND)
      (let ((pkg (unwrap-panic package))
            (current-status (get status pkg)))
        (if (is-eq current-status "delivered")
          (err ERR-ALREADY-DELIVERED)
          (begin
            (map-set packages
              { package-id: package-id }
              { sender: (get sender pkg), recipient: (get recipient pkg), courier-id: (get courier-id pkg), status: new-status, created-block: (get created-block pkg), delivered-block: (if (is-eq new-status "delivered") burn-block-height u0) }
            )
            (map-set package-tracking
              { package-id: package-id }
              { location: location, last-update: burn-block-height }
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (set-courier-availability (courier-id uint) (available bool))
  (let ((courier (map-get? couriers { courier-id: courier-id })))
    (if (is-none courier)
      (err ERR-COURIER-NOT-FOUND)
      (let ((current-courier (unwrap-panic courier)))
        (map-set couriers
          { courier-id: courier-id }
          { name: (get name current-courier), phone: (get phone current-courier), available: available, total-deliveries: (get total-deliveries current-courier), registration-block: (get registration-block current-courier) }
        )
        (ok true)
      )
    )
  )
)

(define-read-only (get-courier-info (courier-id uint))
  (map-get? couriers { courier-id: courier-id })
)

(define-read-only (get-package-status (package-id uint))
  (map-get? packages { package-id: package-id })
)

(define-read-only (get-package-location (package-id uint))
  (map-get? package-tracking { package-id: package-id })
)
