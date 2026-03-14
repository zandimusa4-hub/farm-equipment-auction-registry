;; title: farm_equipment_auction_registry
;; version: 1.0.0
;; summary: Smart contract for Farm Equipment Auction Registry

;; Error codes
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-AUCTION-CLOSED u402)
(define-constant ERR-BID-TOO-LOW u403)

;; Data structures
(define-map equipment { id: uint } { 
  equipment-name: (string-ascii 100),
  description: (string-ascii 256),
  owner: principal,
  current-bid: uint,
  highest-bidder: (optional principal),
  status: (string-ascii 20),
  created-at: uint,
  auction-end: uint
})

(define-map bids { equipment-id: uint } { 
  bidder: principal,
  bid-amount: uint,
  bid-time: uint
})

(define-data-var equipment-counter uint u0)
(define-data-var auction-duration uint u1000)

;; Register new equipment for auction
(define-public (register-equipment (name (string-ascii 100)) (description (string-ascii 256)))
  (let ((equipment-id (var-get equipment-counter)))
    (map-set equipment { id: equipment-id } {
      equipment-name: name,
      description: description,
      owner: tx-sender,
      current-bid: u0,
      highest-bidder: none,
      status: "active",
      created-at: burn-block-height,
      auction-end: (+ burn-block-height (var-get auction-duration))
    })
    (var-set equipment-counter (+ equipment-id u1))
    (ok equipment-id)
  )
)

;; Place bid on equipment
(define-public (place-bid (equipment-id uint) (bid-amount uint))
  (let ((equipment-item (map-get? equipment { id: equipment-id })))
    (match equipment-item
      eq (if (and 
              (is-eq (get status eq) "active")
              (< burn-block-height (get auction-end eq))
              (> bid-amount (get current-bid eq))
            )
        (begin
          (map-set bids { equipment-id: equipment-id } {
            bidder: tx-sender,
            bid-amount: bid-amount,
            bid-time: burn-block-height
          })
          (map-set equipment { id: equipment-id } (merge eq {
            current-bid: bid-amount,
            highest-bidder: (some tx-sender)
          }))
          (ok true)
        )
        (err ERR-BID-TOO-LOW)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

;; Close auction and finalize winner
(define-public (close-auction (equipment-id uint))
  (let ((equipment-item (map-get? equipment { id: equipment-id })))
    (match equipment-item
      eq (if (is-eq (get owner eq) tx-sender)
        (if (>= burn-block-height (get auction-end eq))
          (begin
            (map-set equipment { id: equipment-id } (merge eq {
              status: "closed"
            }))
            (ok (get highest-bidder eq))
          )
          (err ERR-AUCTION-CLOSED)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

;; Set auction duration
(define-public (set-auction-duration (duration uint))
  (begin
    (var-set auction-duration duration)
    (ok true)
  )
)

;; Query equipment details
(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment { id: equipment-id })
)

;; Query latest bid
(define-read-only (get-latest-bid (equipment-id uint))
  (map-get? bids { equipment-id: equipment-id })
)

;; Query total equipment count
(define-read-only (get-equipment-count)
  (var-get equipment-counter)
)
