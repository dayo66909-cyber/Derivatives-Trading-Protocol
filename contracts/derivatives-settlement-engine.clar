;; Derivatives Settlement Engine
;; Options and futures trading with automated settlement

(define-constant err-not-authorized (err u101))
(define-constant err-not-found (err u102))
(define-constant err-insufficient-collateral (err u103))

(define-data-var contract-counter uint u0)

(define-map derivative-contracts
  uint
  { creator: principal, contract-type: (string-ascii 10), underlying: (string-ascii 20), strike-price: uint, expiry: uint, settled: bool }
)

(define-map collateral-accounts
  { contract-id: uint, participant: principal }
  { amount: uint }
)

(define-map positions
  { contract-id: uint, holder: principal }
  { quantity: uint, entry-price: uint }
)

(define-read-only (get-contract (contract-id uint))
  (map-get? derivative-contracts contract-id)
)

(define-read-only (get-collateral (contract-id uint) (participant principal))
  (default-to { amount: u0 } (map-get? collateral-accounts { contract-id: contract-id, participant: participant }))
)

(define-public (create-contract (contract-type (string-ascii 10)) (underlying (string-ascii 20)) (strike-price uint) (expiry uint))
  (let ((contract-id (+ (var-get contract-counter) u1)))
    (map-set derivative-contracts contract-id {
      creator: tx-sender,
      contract-type: contract-type,
      underlying: underlying,
      strike-price: strike-price,
      expiry: expiry,
      settled: false
    })
    (var-set contract-counter contract-id)
    (ok contract-id)
  )
)

(define-public (post-collateral (contract-id uint) (amount uint))
  (let ((current (get-collateral contract-id tx-sender)))
    (map-set collateral-accounts
      { contract-id: contract-id, participant: tx-sender }
      { amount: (+ (get amount current) amount) }
    )
    (ok true)
  )
)

(define-public (open-position (contract-id uint) (quantity uint) (entry-price uint))
  (let ((contract (unwrap! (map-get? derivative-contracts contract-id) err-not-found)))
    (map-set positions
      { contract-id: contract-id, holder: tx-sender }
      { quantity: quantity, entry-price: entry-price }
    )
    (ok true)
  )
)

(define-public (settle-position (contract-id uint) (settlement-price uint))
  (let ((contract (unwrap! (map-get? derivative-contracts contract-id) err-not-found)))
    (asserts! (is-eq (get creator contract) tx-sender) err-not-authorized)
    (asserts! (not (get settled contract)) err-not-authorized)
    (map-set derivative-contracts contract-id (merge contract { settled: true }))
    (ok settlement-price)
  )
)

(define-public (calculate-mtm (contract-id uint) (current-price uint))
  (match (map-get? positions { contract-id: contract-id, holder: tx-sender })
    position
      (ok (if (> current-price (get entry-price position))
        (* (- current-price (get entry-price position)) (get quantity position))
        u0
      ))
    (ok u0)
  )
)
