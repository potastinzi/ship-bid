;; -----------------------------------------------------------------------------
;; ShipBid - Blockchain Freight Auction System
;; One-contract, no traits, no cross-contract calls. Core auction state only.
;; -----------------------------------------------------------------------------

;; ---------------------------------
;; Constants: statuses and error codes
;; ---------------------------------
(define-constant CONTRACT-NAME "ship-bid")

(define-constant STATUS-OPEN u0)
(define-constant STATUS-CLOSED u1)       ;; expired without award
(define-constant STATUS-CANCELED u2)
(define-constant STATUS-AWARDED u3)

(define-constant ERR-NOT-FOUND u100)
(define-constant ERR-UNAUTHORIZED u101)
(define-constant ERR-INVALID-INPUT u102)
(define-constant ERR-AUCTION-CLOSED u103)
(define-constant ERR-BID-NOT-FOUND u104)
(define-constant ERR-TOO-EARLY u105)
(define-constant ERR-TOO-LATE u106)
(define-constant ERR-ALREADY-EXISTS u107)
(define-constant ERR-ALREADY-AWARDED u108)
(define-constant ERR-RESERVE-NOT-MET u109)
(define-constant ERR-BEST-CANNOT-CANCEL u110)
(define-constant ERR-NO-BIDS u111)
(define-constant ERR-NOT-LOWER u112)

;; -----------------
;; Data vars & maps
;; -----------------
(define-data-var next-auction-id uint u0)

;; Each auction holds job metadata and a snapshot of best bid
(define-map auctions
  { id: uint }
  {
    shipper: principal,
    title: (string-ascii 64),
    origin: (string-ascii 64),
    destination: (string-ascii 64),
    weight-kg: uint,
    reserve-ustx: uint,
    expiry: uint,
    status: uint,
    created-at: uint,
    awarded-to: (optional principal),
    awarded-price: (optional uint),
    bid-count: uint,
    best-price: (optional uint),
    best-bidder: (optional principal)
  }
)

;; A bidder has at most one active bid per auction
(define-map bids
  { auction-id: uint, bidder: principal }
  { price-ustx: uint, created-at: uint }
)

;; -----------------
;; Helpers (private)
;; -----------------
(define-private (auction-exists? (auction-id uint))
  (is-some (map-get? auctions { id: auction-id }))
)

(define-private (get-auction-or-panic (auction-id uint))
  (unwrap-panic (map-get? auctions { id: auction-id }))
)

(define-private (is-open? (auction-id uint))
  (let ((a (get-auction-or-panic auction-id)))
    (is-eq (get status a) STATUS-OPEN)
  )
)

(define-private (is-awarded? (auction-id uint))
  (let ((a (get-auction-or-panic auction-id)))
(is-eq (get status a) STATUS-AWARDED)
  )
)

(define-private (ensure-shipper (auction-id uint) (caller principal))
  (let ((a (get-auction-or-panic auction-id)))
    (if (is-eq caller (get shipper a))
        (ok true)
        (err ERR-UNAUTHORIZED)
    )
  )
)

(define-private (ensure-open (auction-id uint))
  (if (is-open? auction-id)
      (ok true)
      (err ERR-AUCTION-CLOSED)
  )
)


(define-private (set-awarded (auction-id uint) (winner principal) (price uint))
  (let ((a (get-auction-or-panic auction-id)))
    (begin
      (map-delete auctions { id: auction-id })
      (map-insert auctions { id: auction-id }
        {
          shipper: (get shipper a),
          title: (get title a),
          origin: (get origin a),
          destination: (get destination a),
          weight-kg: (get weight-kg a),
          reserve-ustx: (get reserve-ustx a),
          expiry: (get expiry a),
          status: STATUS-AWARDED,
          created-at: (get created-at a),
          awarded-to: (some winner),
          awarded-price: (some price),
          bid-count: (get bid-count a),
          best-price: (get best-price a),
          best-bidder: (get best-bidder a)
        }
      )
    )
  )
)

(define-private (set-status (auction-id uint) (new-status uint))
  (let ((a (get-auction-or-panic auction-id)))
    (begin
      (map-delete auctions { id: auction-id })
      (map-insert auctions { id: auction-id }
        {
          shipper: (get shipper a),
          title: (get title a),
          origin: (get origin a),
          destination: (get destination a),
          weight-kg: (get weight-kg a),
          reserve-ustx: (get reserve-ustx a),
          expiry: (get expiry a),
          status: new-status,
          created-at: (get created-at a),
          awarded-to: (get awarded-to a),
          awarded-price: (get awarded-price a),
          bid-count: (get bid-count a),
          best-price: (get best-price a),
          best-bidder: (get best-bidder a)
        }
      )
    )
  )
)

(define-private (inc-bid-count (auction-id uint))
  (let ((a (get-auction-or-panic auction-id)))
    (begin
      (map-delete auctions { id: auction-id })
      (map-insert auctions { id: auction-id }
        {
          shipper: (get shipper a),
          title: (get title a),
          origin: (get origin a),
          destination: (get destination a),
          weight-kg: (get weight-kg a),
          reserve-ustx: (get reserve-ustx a),
          expiry: (get expiry a),
          status: (get status a),
          created-at: (get created-at a),
          awarded-to: (get awarded-to a),
          awarded-price: (get awarded-price a),
          bid-count: (+ u1 (get bid-count a)),
          best-price: (get best-price a),
          best-bidder: (get best-bidder a)
        }
      )
    )
  )
)

(define-private (dec-bid-count (auction-id uint))
  (let ((a (get-auction-or-panic auction-id)))
    (begin
      (map-delete auctions { id: auction-id })
      (map-insert auctions { id: auction-id }
        {
          shipper: (get shipper a),
          title: (get title a),
          origin: (get origin a),
          destination: (get destination a),
          weight-kg: (get weight-kg a),
          reserve-ustx: (get reserve-ustx a),
          expiry: (get expiry a),
          status: (get status a),
          created-at: (get created-at a),
          awarded-to: (get awarded-to a),
          awarded-price: (get awarded-price a),
          bid-count: (if (> (get bid-count a) u0) (- (get bid-count a) u1) u0),
          best-price: (get best-price a),
          best-bidder: (get best-bidder a)
        }
      )
    )
  )
)

(define-private (maybe-update-best (auction-id uint) (price uint) (bidder principal))
  (let ((a (get-auction-or-panic auction-id)))
    (match (get best-price a)
      p
      (if (< price p)
          (begin
            (map-delete auctions { id: auction-id })
            (map-insert auctions { id: auction-id }
              {
                shipper: (get shipper a),
                title: (get title a),
                origin: (get origin a),
                destination: (get destination a),
                weight-kg: (get weight-kg a),
                reserve-ustx: (get reserve-ustx a),
                expiry: (get expiry a),
                status: (get status a),
                created-at: (get created-at a),
                awarded-to: (get awarded-to a),
                awarded-price: (get awarded-price a),
                bid-count: (get bid-count a),
                best-price: (some price),
                best-bidder: (some bidder)
              }
            )
          )
          true
      )
      (begin
        (map-delete auctions { id: auction-id })
        (map-insert auctions { id: auction-id }
          {
            shipper: (get shipper a),
            title: (get title a),
            origin: (get origin a),
            destination: (get destination a),
            weight-kg: (get weight-kg a),
            reserve-ustx: (get reserve-ustx a),
            expiry: (get expiry a),
            status: (get status a),
            created-at: (get created-at a),
            awarded-to: (get awarded-to a),
            awarded-price: (get awarded-price a),
            bid-count: (get bid-count a),
            best-price: (some price),
            best-bidder: (some bidder)
          }
        )
      )
    )
  )
)

;; ---------------------------------
;; Public functions: auction lifecycle
;; ---------------------------------
(define-public (create-auction
    (title (string-ascii 64))
    (origin (string-ascii 64))
    (destination (string-ascii 64))
    (weight-kg uint)
    (reserve-ustx uint)
    (expiry uint)
  )
  (begin
    (try! (if (or (is-eq title "") (is-eq origin "") (is-eq destination ""))
               (err ERR-INVALID-INPUT)
               (ok true)))
    (try! (if (or (is-eq weight-kg u0) (is-eq reserve-ustx u0))
               (err ERR-INVALID-INPUT)
               (ok true)))
    (try! (if (<= expiry u0)
               (err ERR-INVALID-INPUT)
               (ok true)))
    (let ((id (var-get next-auction-id)))
      (map-insert auctions { id: id }
        {
          shipper: tx-sender,
          title: title,
          origin: origin,
          destination: destination,
          weight-kg: weight-kg,
          reserve-ustx: reserve-ustx,
          expiry: expiry,
          status: STATUS-OPEN,
          created-at: u0,
          awarded-to: none,
          awarded-price: none,
          bid-count: u0,
          best-price: none,
          best-bidder: none
        }
      )
      (var-set next-auction-id (+ id u1))
      (ok id)
    )
  )
)

(define-public (cancel-auction (auction-id uint))
  (begin
    (try! (ensure-shipper auction-id tx-sender))
    (let ((a (get-auction-or-panic auction-id)))
      (try! (if (not (is-eq (get status a) STATUS-OPEN))
                (err ERR-AUCTION-CLOSED)
                (ok true)))
      (try! (if (> (get bid-count a) u0)
                (err ERR-INVALID-INPUT)   ;; cannot cancel with active bids
                (ok true)))
      (set-status auction-id STATUS-CANCELED)
      (ok true)
    )
  )
)

(define-public (select-winner (auction-id uint) (bidder principal))
  (begin
    (try! (ensure-shipper auction-id tx-sender))
    (try! (ensure-open auction-id))
    (let ((b (map-get? bids { auction-id: auction-id, bidder: bidder })))
      (if (is-some b)
          (let ((bid (unwrap-panic b))
                (a (get-auction-or-panic auction-id)))
            (if (> (get price-ustx bid) (get reserve-ustx a))
                (err ERR-RESERVE-NOT-MET)
                (begin
                  (set-awarded auction-id bidder (get price-ustx bid))
                  (ok true)
                )
            )
          )
          (err ERR-BID-NOT-FOUND)
      )
    )
  )
)

(define-public (close-auction (auction-id uint))
  (begin
    (let ((a (get-auction-or-panic auction-id)))
      (try! (if (not (is-eq (get status a) STATUS-OPEN))
                (err ERR-AUCTION-CLOSED)
                (ok true)))
      ;; No time checks in this minimal version; anyone may close
      (let ((bp (get best-price a))
            (bb (get best-bidder a)))
        (if (and (is-some bp) (is-some bb) (<= (unwrap-panic bp) (get reserve-ustx a)))
            (begin
              (set-awarded auction-id (unwrap-panic bb) (unwrap-panic bp))
              (ok true)
            )
            (begin
              (set-status auction-id STATUS-CLOSED)
              (ok true)
            )
        )
      )
    )
  )
)

;; ---------------------------------
;; Public functions: bidding
;; ---------------------------------
(define-public (place-bid (auction-id uint) (price-ustx uint))
  (begin
    (try! (ensure-open auction-id))
    (try! (if (is-eq price-ustx u0)
              (err ERR-INVALID-INPUT)
              (ok true)))
    (let ((key { auction-id: auction-id, bidder: tx-sender }))
      (if (is-some (map-get? bids key))
          (err ERR-ALREADY-EXISTS)
          (begin
            (map-insert bids key { price-ustx: price-ustx, created-at: u0 })
            (inc-bid-count auction-id)
            (maybe-update-best auction-id price-ustx tx-sender)
            (ok true)
          )
      )
    )
  )
)

(define-public (update-bid (auction-id uint) (new-price-ustx uint))
  (begin
    (try! (ensure-open auction-id))
    (try! (if (is-eq new-price-ustx u0)
              (err ERR-INVALID-INPUT)
              (ok true)))
(let ((key { auction-id: auction-id, bidder: tx-sender }))
      (let ((existing (map-get? bids key)))
        (if (is-some existing)
            (let ((old (unwrap-panic existing)))
              (if (< new-price-ustx (get price-ustx old))
                  (begin
                    (map-delete bids key)
                    (map-insert bids key { price-ustx: new-price-ustx, created-at: u0 })
                    (maybe-update-best auction-id new-price-ustx tx-sender)
                    (ok true)
                  )
                  (err ERR-NOT-LOWER)
              )
            )
            (err ERR-BID-NOT-FOUND)
        )
      )
    )
  )
)

(define-public (cancel-bid (auction-id uint))
  (begin
    (try! (ensure-open auction-id))
(let ((key { auction-id: auction-id, bidder: tx-sender }))
      (let ((present (map-get? bids key)))
        (if (is-some present)
            (let ((a (get-auction-or-panic auction-id)))
              (let ((bb (get best-bidder a)))
                (if (and (is-some bb) (is-eq tx-sender (unwrap-panic bb)))
                    (err ERR-BEST-CANNOT-CANCEL)
                    (begin
                      (map-delete bids key)
                      (dec-bid-count auction-id)
                      (ok true)
                    )
                )
              )
            )
            (err ERR-BID-NOT-FOUND)
        )
      )
    )
  )
)

;; ---------------------------------
;; Read-only functions
;; ---------------------------------
(define-read-only (get-auction (auction-id uint))
  (map-get? auctions { id: auction-id })
)

(define-read-only (get-bid (auction-id uint) (bidder principal))
  (map-get? bids { auction-id: auction-id, bidder: bidder })
)

(define-read-only (get-best-bid (auction-id uint))
  (let ((a (map-get? auctions { id: auction-id })))
    (if (is-some a)
        (let ((au (unwrap-panic a))
              (bb (get best-bidder (unwrap-panic a)))
              (bp (get best-price (unwrap-panic a))))
          (if (and (is-some bb) (is-some bp))
              (some { bidder: (unwrap-panic bb), price-ustx: (unwrap-panic bp) })
              none
          )
        )
        none
    )
  )
)

(define-read-only (get-next-auction-id)
  (var-get next-auction-id)
)

(define-read-only (is-open-ro (auction-id uint))
  (is-open? auction-id)
)
