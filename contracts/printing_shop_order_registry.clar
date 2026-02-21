;; title: printing_shop_order_registry
;; version: 1.0.0
;; summary: Smart contract for Printing Shop Order Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-ORDER-EXISTS u409)

(define-data-var next-order-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-map orders
  { order-id: uint }
  {
    customer: principal,
    description: (string-ascii 200),
    quantity: uint,
    status: (string-ascii 20),
    total-cost: uint,
    created-at: uint,
    updated-at: uint
  }
)

(define-map customer-orders
  { customer: principal, order-index: uint }
  { order-id: uint }
)

(define-map customer-order-count
  { customer: principal }
  { count: uint }
)

(define-read-only (get-order (order-id uint))
  (map-get? orders { order-id: order-id })
)

(define-read-only (get-customer-order-count (customer principal))
  (default-to { count: u0 } (map-get? customer-order-count { customer: customer }))
)

(define-read-only (get-customer-order-at-index (customer principal) (index uint))
  (let ((order-id-result (map-get? customer-orders { customer: customer, order-index: index })))
    (match order-id-result
      order-data (map-get? orders { order-id: (get order-id order-data) })
      none
    )
  )
)

(define-public (create-order (description (string-ascii 200)) (quantity uint) (total-cost uint))
  (let (
    (order-id (var-get next-order-id))
    (current-count (get count (get-customer-order-count tx-sender)))
  )
    (map-set orders
      { order-id: order-id }
      {
        customer: tx-sender,
        description: description,
        quantity: quantity,
        status: "pending",
        total-cost: total-cost,
        created-at: burn-block-height,
        updated-at: burn-block-height
      }
    )
    (map-set customer-orders
      { customer: tx-sender, order-index: current-count }
      { order-id: order-id }
    )
    (map-set customer-order-count
      { customer: tx-sender }
      { count: (+ current-count u1) }
    )
    (var-set next-order-id (+ order-id u1))
    (ok order-id)
  )
)

(define-public (update-order-status (order-id uint) (new-status (string-ascii 20)))
  (let ((order (map-get? orders { order-id: order-id })))
    (match order
      order-data
        (if (is-eq (get customer order-data) tx-sender)
          (begin
            (map-set orders
              { order-id: order-id }
              (merge order-data { status: new-status, updated-at: burn-block-height })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (cancel-order (order-id uint))
  (let ((order (map-get? orders { order-id: order-id })))
    (match order
      order-data
        (if (is-eq (get customer order-data) tx-sender)
          (if (or (is-eq (get status order-data) "pending") (is-eq (get status order-data) "processing"))
            (begin
              (map-set orders
                { order-id: order-id }
                (merge order-data { status: "cancelled", updated-at: burn-block-height })
              )
              (ok true)
            )
            (err ERR-INVALID-STATUS)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (complete-order (order-id uint))
  (if (is-eq tx-sender (var-get contract-owner))
    (let ((order (map-get? orders { order-id: order-id })))
      (match order
        order-data
          (begin
            (map-set orders
              { order-id: order-id }
              (merge order-data { status: "completed", updated-at: burn-block-height })
            )
            (ok true)
          )
        (err ERR-NOT-FOUND)
      )
    )
    (err ERR-UNAUTHORIZED)
  )
)
