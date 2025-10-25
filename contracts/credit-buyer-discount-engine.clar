;; Credit Buyer Discount Engine Contract
;; Lists available trade credit, matches buyers and sellers, calculates discount rates,
;; processes transfers, and manages default risk

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-not-found (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-credit-sold (err u105))
(define-constant err-insufficient-funds (err u106))
(define-constant err-invalid-discount (err u107))
(define-constant err-credit-expired (err u108))

;; Data Variables
(define-data-var credit-counter uint u0)
(define-data-var transaction-counter uint u0)
(define-data-var min-discount-rate uint u100) ;; 1% = u100
(define-data-var max-discount-rate uint u3000) ;; 30%
(define-data-var platform-fee-rate uint u50) ;; 0.5%

;; Data Maps
(define-map credits
  { credit-id: uint }
  {
    seller: principal,
    invoice-number: (string-ascii 100),
    debtor: (string-ascii 100),
    face-value: uint,
    discount-rate: uint,
    net-amount: uint,
    maturity-date: uint,
    status: (string-ascii 20),
    credit-rating: uint,
    listed-at: uint,
    sold-at: uint,
    buyer: (optional principal)
  }
)

(define-map transactions
  { transaction-id: uint }
  {
    credit-id: uint,
    buyer: principal,
    seller: principal,
    purchase-price: uint,
    discount-amount: uint,
    platform-fee: uint,
    executed-at: uint,
    settled: bool,
    defaulted: bool
  }
)

(define-map seller-stats
  { seller: principal }
  {
    total-credits-listed: uint,
    total-credits-sold: uint,
    total-value-received: uint,
    average-discount: uint,
    defaults: uint
  }
)

(define-map buyer-stats
  { buyer: principal }
  {
    total-credits-purchased: uint,
    total-invested: uint,
    total-returns: uint,
    defaults-experienced: uint
  }
)

(define-map credit-bids
  { credit-id: uint, bidder: principal }
  {
    bid-amount: uint,
    discount-rate: uint,
    placed-at: uint,
    accepted: bool
  }
)

;; Private Functions
(define-private (is-contract-owner)
  (is-eq tx-sender contract-owner)
)

(define-private (calculate-net-amount (face-value uint) (discount-rate uint))
  (- face-value (/ (* face-value discount-rate) u10000))
)

(define-private (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-rate)) u10000)
)

;; Public Functions - Administrative
(define-public (list-credit
  (invoice-number (string-ascii 100))
  (debtor (string-ascii 100))
  (face-value uint)
  (discount-rate uint)
  (maturity-date uint)
  (credit-rating uint)
)
  (let
    (
      (credit-id (+ (var-get credit-counter) u1))
      (net-amount (calculate-net-amount face-value discount-rate))
    )
    (asserts! (> face-value u0) err-invalid-amount)
    (asserts! (and (>= discount-rate (var-get min-discount-rate))
                   (<= discount-rate (var-get max-discount-rate))) err-invalid-discount)
    (asserts! (> maturity-date block-height) err-credit-expired)
    
    (map-set credits
      { credit-id: credit-id }
      {
        seller: tx-sender,
        invoice-number: invoice-number,
        debtor: debtor,
        face-value: face-value,
        discount-rate: discount-rate,
        net-amount: net-amount,
        maturity-date: maturity-date,
        status: "listed",
        credit-rating: credit-rating,
        listed-at: block-height,
        sold-at: u0,
        buyer: none
      }
    )
    
    (match (map-get? seller-stats { seller: tx-sender })
      stats (map-set seller-stats
              { seller: tx-sender }
              (merge stats {
                total-credits-listed: (+ (get total-credits-listed stats) u1)
              }))
      (map-set seller-stats
        { seller: tx-sender }
        {
          total-credits-listed: u1,
          total-credits-sold: u0,
          total-value-received: u0,
          average-discount: u0,
          defaults: u0
        })
    )
    
    (var-set credit-counter credit-id)
    (ok credit-id)
  )
)

(define-public (place-bid
  (credit-id uint)
  (bid-amount uint)
  (discount-rate uint)
)
  (let
    (
      (credit (unwrap! (map-get? credits { credit-id: credit-id }) err-not-found))
    )
    (asserts! (is-eq (get status credit) "listed") err-credit-sold)
    (asserts! (>= bid-amount (get net-amount credit)) err-invalid-amount)
    (asserts! (<= discount-rate (get discount-rate credit)) err-invalid-discount)
    
    (ok (map-set credit-bids
      { credit-id: credit-id, bidder: tx-sender }
      {
        bid-amount: bid-amount,
        discount-rate: discount-rate,
        placed-at: block-height,
        accepted: false
      }
    ))
  )
)

(define-public (accept-bid (credit-id uint) (buyer principal))
  (let
    (
      (credit (unwrap! (map-get? credits { credit-id: credit-id }) err-not-found))
      (bid (unwrap! (map-get? credit-bids { credit-id: credit-id, bidder: buyer }) err-not-found))
      (transaction-id (+ (var-get transaction-counter) u1))
      (platform-fee (calculate-platform-fee (get bid-amount bid)))
    )
    (asserts! (is-eq tx-sender (get seller credit)) err-not-authorized)
    (asserts! (is-eq (get status credit) "listed") err-credit-sold)
    
    (map-set credit-bids
      { credit-id: credit-id, bidder: buyer }
      (merge bid { accepted: true })
    )
    
    (map-set credits
      { credit-id: credit-id }
      (merge credit {
        status: "sold",
        sold-at: block-height,
        buyer: (some buyer)
      })
    )
    
    (map-set transactions
      { transaction-id: transaction-id }
      {
        credit-id: credit-id,
        buyer: buyer,
        seller: (get seller credit),
        purchase-price: (get bid-amount bid),
        discount-amount: (- (get face-value credit) (get bid-amount bid)),
        platform-fee: platform-fee,
        executed-at: block-height,
        settled: false,
        defaulted: false
      }
    )
    
    (match (map-get? seller-stats { seller: (get seller credit) })
      stats (map-set seller-stats
              { seller: (get seller credit) }
              (merge stats {
                total-credits-sold: (+ (get total-credits-sold stats) u1),
                total-value-received: (+ (get total-value-received stats) (get bid-amount bid))
              }))
      true
    )
    
    (match (map-get? buyer-stats { buyer: buyer })
      stats (map-set buyer-stats
              { buyer: buyer }
              (merge stats {
                total-credits-purchased: (+ (get total-credits-purchased stats) u1),
                total-invested: (+ (get total-invested stats) (get bid-amount bid))
              }))
      (map-set buyer-stats
        { buyer: buyer }
        {
          total-credits-purchased: u1,
          total-invested: (get bid-amount bid),
          total-returns: u0,
          defaults-experienced: u0
        })
    )
    
    (var-set transaction-counter transaction-id)
    (ok transaction-id)
  )
)

(define-public (settle-transaction (transaction-id uint))
  (let
    (
      (transaction (unwrap! (map-get? transactions { transaction-id: transaction-id }) err-not-found))
      (credit (unwrap! (map-get? credits { credit-id: (get credit-id transaction) }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get buyer transaction))
                  (is-contract-owner)) err-not-authorized)
    (asserts! (not (get settled transaction)) err-already-exists)
    
    (map-set transactions
      { transaction-id: transaction-id }
      (merge transaction { settled: true })
    )
    
    (match (map-get? buyer-stats { buyer: (get buyer transaction) })
      stats (map-set buyer-stats
              { buyer: (get buyer transaction) }
              (merge stats {
                total-returns: (+ (get total-returns stats) (get face-value credit))
              }))
      true
    )
    
    (ok true)
  )
)

(define-public (report-default (transaction-id uint))
  (let
    (
      (transaction (unwrap! (map-get? transactions { transaction-id: transaction-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get buyer transaction))
                  (is-contract-owner)) err-not-authorized)
    (asserts! (not (get defaulted transaction)) err-already-exists)
    
    (map-set transactions
      { transaction-id: transaction-id }
      (merge transaction { defaulted: true })
    )
    
    (match (map-get? seller-stats { seller: (get seller transaction) })
      stats (map-set seller-stats
              { seller: (get seller transaction) }
              (merge stats {
                defaults: (+ (get defaults stats) u1)
              }))
      true
    )
    
    (match (map-get? buyer-stats { buyer: (get buyer transaction) })
      stats (map-set buyer-stats
              { buyer: (get buyer transaction) }
              (merge stats {
                defaults-experienced: (+ (get defaults-experienced stats) u1)
              }))
      true
    )
    
    (ok true)
  )
)

(define-public (update-platform-fee (new-fee uint))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (var-set platform-fee-rate new-fee)
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-credit-details (credit-id uint))
  (map-get? credits { credit-id: credit-id })
)

(define-read-only (get-transaction-details (transaction-id uint))
  (map-get? transactions { transaction-id: transaction-id })
)

(define-read-only (get-bid (credit-id uint) (bidder principal))
  (map-get? credit-bids { credit-id: credit-id, bidder: bidder })
)

(define-read-only (get-seller-stats (seller principal))
  (map-get? seller-stats { seller: seller })
)

(define-read-only (get-buyer-stats (buyer principal))
  (map-get? buyer-stats { buyer: buyer })
)

(define-read-only (get-platform-fee-rate)
  (ok (var-get platform-fee-rate))
)

(define-read-only (get-counters)
  (ok {
    credits: (var-get credit-counter),
    transactions: (var-get transaction-counter)
  })
)


;; title: credit-buyer-discount-engine
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

