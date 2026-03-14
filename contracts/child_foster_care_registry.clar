;; title: child_foster_care_registry
;; version: 1.0.0
;; summary: Smart contract for Child Foster Care Registry

(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-INVALID-STATUS (err u400))

(define-data-var registry-admin principal tx-sender)
(define-data-var total-children uint u0)
(define-data-var total-foster-parents uint u0)

(define-map children
  { child-id: uint }
  { name: (string-ascii 100), age: uint, status: (string-ascii 20), foster-parent: (optional principal), created-at: uint }
)

(define-map foster-parents
  { parent-id: principal }
  { name: (string-ascii 100), verified: bool, children-count: uint, registered-at: uint }
)

(define-map placements
  { placement-id: uint }
  { child-id: uint, parent-id: principal, start-date: uint, end-date: (optional uint), status: (string-ascii 20) }
)

(define-read-only (get-child (child-id uint))
  (map-get? children { child-id: child-id })
)

(define-read-only (get-foster-parent (parent-id principal))
  (map-get? foster-parents { parent-id: parent-id })
)

(define-read-only (get-registry-stats)
  (ok { total-children: (var-get total-children), total-foster-parents: (var-get total-foster-parents) })
)

(define-public (register-child (name (string-ascii 100)) (age uint))
  (let ((child-id (+ (var-get total-children) u1)))
    (map-set children
      { child-id: child-id }
      { name: name, age: age, status: "available", foster-parent: none, created-at: burn-block-height }
    )
    (var-set total-children child-id)
    (ok child-id)
  )
)

(define-public (register-foster-parent (parent principal) (name (string-ascii 100)))
  (if (is-eq (var-get registry-admin) tx-sender)
    (begin
      (map-set foster-parents
        { parent-id: parent }
        { name: name, verified: false, children-count: u0, registered-at: burn-block-height }
      )
      (var-set total-foster-parents (+ (var-get total-foster-parents) u1))
      (ok true)
    )
    ERR-UNAUTHORIZED
  )
)

(define-public (verify-foster-parent (parent principal))
  (if (is-eq (var-get registry-admin) tx-sender)
    (match (map-get? foster-parents { parent-id: parent })
      parent-data
      (begin
        (map-set foster-parents
          { parent-id: parent }
          { name: (get name parent-data), verified: true, children-count: (get children-count parent-data), registered-at: (get registered-at parent-data) }
        )
        (ok true)
      )
      ERR-NOT-FOUND
    )
    ERR-UNAUTHORIZED
  )
)

(define-public (place-child-with-parent (child-id uint) (parent principal))
  (if (is-eq (var-get registry-admin) tx-sender)
    (match (map-get? children { child-id: child-id })
      child-data
      (match (map-get? foster-parents { parent-id: parent })
        parent-data
        (if (get verified parent-data)
          (begin
            (map-set children
              { child-id: child-id }
              { name: (get name child-data), age: (get age child-data), status: "placed", foster-parent: (some parent), created-at: (get created-at child-data) }
            )
            (map-set foster-parents
              { parent-id: parent }
              { name: (get name parent-data), verified: true, children-count: (+ (get children-count parent-data) u1), registered-at: (get registered-at parent-data) }
            )
            (ok true)
          )
          ERR-INVALID-STATUS
        )
        ERR-NOT-FOUND
      )
      ERR-NOT-FOUND
    )
    ERR-UNAUTHORIZED
  )
)

(define-public (update-child-status (child-id uint) (new-status (string-ascii 20)))
  (if (is-eq (var-get registry-admin) tx-sender)
    (match (map-get? children { child-id: child-id })
      child-data
      (begin
        (map-set children
          { child-id: child-id }
          { name: (get name child-data), age: (get age child-data), status: new-status, foster-parent: (get foster-parent child-data), created-at: (get created-at child-data) }
        )
        (ok true)
      )
      ERR-NOT-FOUND
    )
    ERR-UNAUTHORIZED
  )
)
