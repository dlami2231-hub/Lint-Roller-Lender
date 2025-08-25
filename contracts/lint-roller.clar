;; lint-roller-lender.clar
;; Digital wardrobe emergency sharing system

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_ITEM_NOT_FOUND (err u101))
(define-constant ERR_ITEM_UNAVAILABLE (err u102))
(define-constant ERR_ALREADY_BORROWED (err u103))
(define-constant ERR_NOT_BORROWER (err u104))

;; Data structures
(define-map items
  { item-id: uint }
  {
    owner: principal,
    item-type: (string-ascii 20),
    location: (string-ascii 50),
    is-available: bool,
    borrower: (optional principal),
    borrowed-at: (optional uint),
    usage-count: uint
  }
)

(define-map user-items
  { owner: principal }
  { item-ids: (list 20 uint) }
)

(define-data-var next-item-id uint u1)

;; Add item to lending pool
(define-public (add-item (item-type (string-ascii 20)) (location (string-ascii 50)))
  (let
    (
      (item-id (var-get next-item-id))
      (current-items (default-to { item-ids: (list) } (map-get? user-items { owner: tx-sender })))
    )
    (asserts! (<= (len (get item-ids current-items)) u19) (err u105))
    (map-set items
      { item-id: item-id }
      {
        owner: tx-sender,
        item-type: item-type,
        location: location,
        is-available: true,
        borrower: none,
        borrowed-at: none,
        usage-count: u0
      }
    )
    (map-set user-items
      { owner: tx-sender }
      { item-ids: (unwrap-panic (as-max-len? (append (get item-ids current-items) item-id) u20)) }
    )
    (var-set next-item-id (+ item-id u1))
    (ok item-id)
  )
)

;; Borrow item
(define-public (borrow-item (item-id uint))
  (let
    (
      (item (unwrap! (map-get? items { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (get is-available item) ERR_ITEM_UNAVAILABLE)
    (asserts! (is-none (get borrower item)) ERR_ALREADY_BORROWED)
    (map-set items
      { item-id: item-id }
      (merge item {
        is-available: false,
        borrower: (some tx-sender),
        borrowed-at: (some stacks-block-height),
        usage-count: (+ (get usage-count item) u1)
      })
    )
    (ok true)
  )
)

;; Return item
(define-public (return-item (item-id uint))
  (let
    (
      (item (unwrap! (map-get? items { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (is-eq (some tx-sender) (get borrower item)) ERR_NOT_BORROWER)
    (map-set items
      { item-id: item-id }
      (merge item {
        is-available: true,
        borrower: none,
        borrowed-at: none
      })
    )
    (ok true)
  )
)

;; Get item details
(define-read-only (get-item (item-id uint))
  (map-get? items { item-id: item-id })
)

;; Get available items by location
(define-read-only (get-available-items-by-location (search-location (string-ascii 50)))
  (fold check-item-location (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15 u16 u17 u18 u19 u20) { location: search-location, items: (list) })
)

;; Helper function to check item location and build list
(define-private (check-item-location (item-id uint) (acc { location: (string-ascii 50), items: (list 20 uint) }))
  (match (map-get? items { item-id: item-id })
    some-item
      (if (and (get is-available some-item) (is-eq (get location some-item) (get location acc)))
        { location: (get location acc), items: (unwrap-panic (as-max-len? (append (get items acc) item-id) u20)) }
        acc
      )
    acc
  )
)

;; Get user's items
(define-read-only (get-user-items (owner principal))
  (map-get? user-items { owner: owner })
)

;; Check if item needs return reminder (borrowed > 144 blocks ~24 hours)
(define-read-only (needs-return-reminder (item-id uint))
  (match (map-get? items { item-id: item-id })
    some-item
      (match (get borrowed-at some-item)
        some-borrowed-at (> (- stacks-block-height some-borrowed-at) u144)
        false
      )
    false
  )
)
