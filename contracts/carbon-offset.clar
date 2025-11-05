(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-amount (err u103))

(define-map agricultural-practices
  { practice-id: uint }
  {
    farmer: principal,
    practice-type: (string-ascii 100),
    area-hectares: uint,
    verification-status: (string-ascii 50),
    verifier: (optional principal),
    carbon-tons-estimated: uint,
    active: bool
  }
)

(define-map carbon-credits
  { credit-id: uint }
  {
    practice-id: uint,
    carbon-tons: uint,
    generation-date: uint,
    status: (string-ascii 50),
    marketplace-listed: bool,
    price-per-ton: uint,
    buyer: (optional principal)
  }
)

(define-map verification-records
  { practice-id: uint }
  {
    verification-date: uint,
    methodology: (string-ascii 100),
    carbon-quantified: uint,
    notes: (string-ascii 256)
  }
)

(define-data-var practice-nonce uint u0)
(define-data-var credit-nonce uint u0)

(define-public (register-practice (farmer principal) (practice-type (string-ascii 100)) (area-hectares uint) (carbon-estimate uint))
  (let ((practice-id (+ (var-get practice-nonce) u1)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> carbon-estimate u0) err-invalid-amount)
    (map-set agricultural-practices
      { practice-id: practice-id }
      {
        farmer: farmer,
        practice-type: practice-type,
        area-hectares: area-hectares,
        verification-status: "pending",
        verifier: none,
        carbon-tons-estimated: carbon-estimate,
        active: true
      }
    )
    (var-set practice-nonce practice-id)
    (ok practice-id)
  )
)

(define-public (verify-practice (practice-id uint) (methodology (string-ascii 100)) (carbon-quantified uint) (notes (string-ascii 256)))
  (let ((practice (unwrap! (map-get? agricultural-practices { practice-id: practice-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> carbon-quantified u0) err-invalid-amount)
    (map-set verification-records
      { practice-id: practice-id }
      {
        verification-date: stacks-block-height,
        methodology: methodology,
        carbon-quantified: carbon-quantified,
        notes: notes
      }
    )
    (ok (map-set agricultural-practices
      { practice-id: practice-id }
      (merge practice { verification-status: "verified", verifier: (some tx-sender) })
    ))
  )
)

(define-public (generate-credit (practice-id uint) (carbon-tons uint))
  (let 
    (
      (practice (unwrap! (map-get? agricultural-practices { practice-id: practice-id }) err-not-found))
      (credit-id (+ (var-get credit-nonce) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get verification-status practice) "verified") err-invalid-amount)
    (asserts! (> carbon-tons u0) err-invalid-amount)
    (map-set carbon-credits
      { credit-id: credit-id }
      {
        practice-id: practice-id,
        carbon-tons: carbon-tons,
        generation-date: stacks-block-height,
        status: "active",
        marketplace-listed: false,
        price-per-ton: u0,
        buyer: none
      }
    )
    (var-set credit-nonce credit-id)
    (ok credit-id)
  )
)

(define-public (list-on-marketplace (credit-id uint) (price-per-ton uint))
  (let ((credit (unwrap! (map-get? carbon-credits { credit-id: credit-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> price-per-ton u0) err-invalid-amount)
    (ok (map-set carbon-credits
      { credit-id: credit-id }
      (merge credit { marketplace-listed: true, price-per-ton: price-per-ton })
    ))
  )
)

(define-public (transfer-credit (credit-id uint) (buyer principal))
  (let ((credit (unwrap! (map-get? carbon-credits { credit-id: credit-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (get marketplace-listed credit) err-invalid-amount)
    (ok (map-set carbon-credits
      { credit-id: credit-id }
      (merge credit { buyer: (some buyer), status: "sold" })
    ))
  )
)

(define-read-only (get-practice (practice-id uint))
  (ok (map-get? agricultural-practices { practice-id: practice-id }))
)

(define-read-only (get-credit (credit-id uint))
  (ok (map-get? carbon-credits { credit-id: credit-id }))
)

(define-read-only (get-verification (practice-id uint))
  (ok (map-get? verification-records { practice-id: practice-id }))
)

(define-read-only (get-practice-count)
  (ok (var-get practice-nonce))
)

(define-read-only (get-credit-count)
  (ok (var-get credit-nonce))
)
