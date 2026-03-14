;; title: ground_handler_airport_registry
;; version: 1.0.0
;; summary: Smart contract for Ground Handler Airport Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-DUPLICATE u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-handlers uint u0)

(define-map handlers
  { handler-id: uint }
  {
    name: (string-ascii 100),
    airport-code: (string-ascii 10),
    owner: principal,
    license-number: (string-ascii 50),
    is-active: bool,
    registration-block: uint,
    updated-block: uint
  }
)

(define-map handler-by-license
  { license-number: (string-ascii 50) }
  { handler-id: uint }
)

(define-map airport-handlers
  { airport-code: (string-ascii 10), handler-id: uint }
  { registered: bool }
)

(define-read-only (get-handler (handler-id uint))
  (map-get? handlers { handler-id: handler-id })
)

(define-read-only (get-handlers-at-airport (airport-code (string-ascii 10)))
  (ok airport-code)
)

(define-read-only (is-license-unique (license-number (string-ascii 50)))
  (is-none (map-get? handler-by-license { license-number: license-number }))
)

(define-public (register-ground-handler
  (name (string-ascii 100))
  (airport-code (string-ascii 10))
  (license-number (string-ascii 50))
)
  (let ((handler-id (+ (var-get total-handlers) u1)))
    (if (is-some (map-get? handler-by-license { license-number: license-number }))
      (err ERR-DUPLICATE)
      (begin
        (map-set handlers
          { handler-id: handler-id }
          {
            name: name,
            airport-code: airport-code,
            owner: tx-sender,
            license-number: license-number,
            is-active: true,
            registration-block: burn-block-height,
            updated-block: burn-block-height
          }
        )
        (map-set handler-by-license
          { license-number: license-number }
          { handler-id: handler-id }
        )
        (map-set airport-handlers
          { airport-code: airport-code, handler-id: handler-id }
          { registered: true }
        )
        (var-set total-handlers handler-id)
        (ok handler-id)
      )
    )
  )
)

(define-public (deactivate-handler (handler-id uint))
  (let ((handler (map-get? handlers { handler-id: handler-id })))
    (match handler
      handler-data
      (if (is-eq (get owner handler-data) tx-sender)
        (begin
          (map-set handlers
            { handler-id: handler-id }
            (merge handler-data { is-active: false, updated-block: burn-block-height })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-handler-airport
  (handler-id uint)
  (new-airport-code (string-ascii 10))
)
  (let ((handler (map-get? handlers { handler-id: handler-id })))
    (match handler
      handler-data
      (if (is-eq (get owner handler-data) tx-sender)
        (begin
          (map-set handlers
            { handler-id: handler-id }
            (merge handler-data
              {
                airport-code: new-airport-code,
                updated-block: burn-block-height
              }
            )
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (verify-handler-license
  (handler-id uint)
  (license-number (string-ascii 50))
)
  (let ((handler (map-get? handlers { handler-id: handler-id })))
    (match handler
      handler-data
      (if (is-eq (get license-number handler-data) license-number)
        (if (get is-active handler-data)
          (ok true)
          (err ERR-INVALID-INPUT)
        )
        (err ERR-INVALID-INPUT)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
