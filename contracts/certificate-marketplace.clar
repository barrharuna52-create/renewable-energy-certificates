;; Certificate Marketplace Contract
;; Enables transparent trading of renewable energy certificates

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_LISTING_NOT_FOUND (err u201))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u202))
(define-constant ERR_INVALID_LISTING (err u203))
(define-constant ERR_LISTING_EXPIRED (err u204))
(define-constant ERR_ALREADY_SOLD (err u205))
(define-constant ERR_CANNOT_BUY_OWN_LISTING (err u206))

;; Data Maps
(define-map marketplace-listings
  { listing-id: uint }
  {
    seller: principal,
    certificate-id: uint,
    price: uint, ;; in microSTX
    energy-type: (string-ascii 50),
    energy-amount: uint,
    listed-date: uint,
    expiry-date: uint,
    status: (string-ascii 20) ;; "active", "sold", "expired", "cancelled"
  }
)

(define-map trades
  { trade-id: uint }
  {
    listing-id: uint,
    seller: principal,
    buyer: principal,
    certificate-id: uint,
    price: uint,
    trade-date: uint
  }
)

(define-map user-balances
  { user: principal }
  { balance: uint }
)

;; Data Variables
(define-data-var next-listing-id uint u1)
(define-data-var next-trade-id uint u1)
(define-data-var total-volume uint u0)
(define-data-var marketplace-fee-rate uint u25) ;; 0.25% fee

;; Private Functions
(define-private (increment-listing-id)
  (let ((current-id (var-get next-listing-id)))
    (var-set next-listing-id (+ current-id u1))
    current-id
  )
)

(define-private (increment-trade-id)
  (let ((current-id (var-get next-trade-id)))
    (var-set next-trade-id (+ current-id u1))
    current-id
  )
)

(define-private (calculate-fee (price uint))
  (/ (* price (var-get marketplace-fee-rate)) u10000)
)

(define-private (is-listing-active (listing-id uint))
  (match (map-get? marketplace-listings { listing-id: listing-id })
    listing (and 
              (is-eq (get status listing) "active")
              (< stacks-block-height (get expiry-date listing))
            )
    false
  )
)

;; Public Functions

;; Create a marketplace listing for a certificate
(define-public (create-listing
  (certificate-id uint)
  (price uint)
  (energy-type (string-ascii 50))
  (energy-amount uint)
  (expiry-blocks uint)
)
  (let
    (
      (listing-id (increment-listing-id))
      (expiry-date (+ stacks-block-height expiry-blocks))
    )
    (asserts! (> price u0) ERR_INVALID_LISTING)
    (asserts! (> energy-amount u0) ERR_INVALID_LISTING)
    (asserts! (> expiry-blocks u0) ERR_INVALID_LISTING)
    
    (map-set marketplace-listings
      { listing-id: listing-id }
      {
        seller: tx-sender,
        certificate-id: certificate-id,
        price: price,
        energy-type: energy-type,
        energy-amount: energy-amount,
        listed-date: stacks-block-height,
        expiry-date: expiry-date,
        status: "active"
      }
    )
    
    (ok listing-id)
  )
)

;; Purchase a certificate from the marketplace
(define-public (purchase-certificate (listing-id uint))
  (let
    (
      (listing (unwrap! (map-get? marketplace-listings { listing-id: listing-id }) ERR_LISTING_NOT_FOUND))
      (trade-id (increment-trade-id))
      (fee (calculate-fee (get price listing)))
      (seller-amount (- (get price listing) fee))
    )
    (asserts! (is-listing-active listing-id) ERR_LISTING_EXPIRED)
    (asserts! (not (is-eq tx-sender (get seller listing))) ERR_CANNOT_BUY_OWN_LISTING)
    
    ;; Transfer payment to seller (minus fee)
    (try! (stx-transfer? seller-amount tx-sender (get seller listing)))
    ;; Transfer fee to contract owner
    (try! (stx-transfer? fee tx-sender CONTRACT_OWNER))
    
    ;; Record the trade
    (map-set trades
      { trade-id: trade-id }
      {
        listing-id: listing-id,
        seller: (get seller listing),
        buyer: tx-sender,
        certificate-id: (get certificate-id listing),
        price: (get price listing),
        trade-date: stacks-block-height
      }
    )
    
    ;; Update listing status
    (map-set marketplace-listings
      { listing-id: listing-id }
      (merge listing { status: "sold" })
    )
    
    ;; Update total volume
    (var-set total-volume (+ (var-get total-volume) (get price listing)))
    
    (ok trade-id)
  )
)

;; Cancel a listing (only by seller)
(define-public (cancel-listing (listing-id uint))
  (let
    ((listing (unwrap! (map-get? marketplace-listings { listing-id: listing-id }) ERR_LISTING_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get seller listing)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status listing) "active") ERR_ALREADY_SOLD)
    
    (map-set marketplace-listings
      { listing-id: listing-id }
      (merge listing { status: "cancelled" })
    )
    
    (ok true)
  )
)

;; Update marketplace fee (only contract owner)
(define-public (update-fee-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (<= new-rate u1000) ERR_INVALID_LISTING) ;; Max 10% fee
    (var-set marketplace-fee-rate new-rate)
    (ok true)
  )
)

;; Read-only Functions

;; Get listing details
(define-read-only (get-listing (listing-id uint))
  (map-get? marketplace-listings { listing-id: listing-id })
)

;; Get trade details
(define-read-only (get-trade (trade-id uint))
  (map-get? trades { trade-id: trade-id })
)

;; Get marketplace statistics
(define-read-only (get-marketplace-stats)
  {
    total-listings: (- (var-get next-listing-id) u1),
    total-trades: (- (var-get next-trade-id) u1),
    total-volume: (var-get total-volume),
    current-fee-rate: (var-get marketplace-fee-rate)
  }
)

;; Check if listing is active and valid
(define-read-only (is-listing-valid (listing-id uint))
  (is-listing-active listing-id)
)

;; Get current fee for a given price
(define-read-only (get-fee-for-price (price uint))
  (calculate-fee price)
)
