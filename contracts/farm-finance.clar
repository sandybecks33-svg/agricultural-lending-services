(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-invalid-amount (err u104))

(define-map loans
  { loan-id: uint }
  {
    borrower: principal,
    lender: principal,
    amount: uint,
    interest-rate: uint,
    status: (string-ascii 20),
    origination-date: uint,
    crop-type: (string-ascii 30),
    insurance-linked: bool
  }
)

(define-map payments
  { loan-id: uint, payment-id: uint }
  {
    amount: uint,
    payment-date: uint,
    payment-type: (string-ascii 20)
  }
)

(define-data-var loan-counter uint u0)
(define-data-var payment-counter uint u0)

(define-public (originate-loan (borrower principal) (amount uint) (interest-rate uint) (crop-type (string-ascii 30)))
  (let
    (
      (new-loan-id (+ (var-get loan-counter) u1))
    )
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (> (len crop-type) u0) err-invalid-amount)
    (map-set loans
      { loan-id: new-loan-id }
      {
        borrower: borrower,
        lender: tx-sender,
        amount: amount,
        interest-rate: interest-rate,
        status: "active",
        origination-date: burn-block-height,
        crop-type: crop-type,
        insurance-linked: false
      }
    )
    (var-set loan-counter new-loan-id)
    (ok new-loan-id)
  )
)

(define-public (record-payment (loan-id uint) (amount uint) (payment-type (string-ascii 20)))
  (let
    (
      (loan (unwrap! (map-get? loans { loan-id: loan-id }) err-not-found))
      (new-payment-id (+ (var-get payment-counter) u1))
    )
    (asserts! (or (is-eq (get borrower loan) tx-sender) (is-eq (get lender loan) tx-sender)) err-unauthorized)
    (asserts! (> amount u0) err-invalid-amount)
    (map-set payments
      { loan-id: loan-id, payment-id: new-payment-id }
      {
        amount: amount,
        payment-date: burn-block-height,
        payment-type: payment-type
      }
    )
    (var-set payment-counter new-payment-id)
    (ok new-payment-id)
  )
)

(define-public (link-insurance (loan-id uint))
  (let
    (
      (loan (unwrap! (map-get? loans { loan-id: loan-id }) err-not-found))
    )
    (asserts! (is-eq (get lender loan) tx-sender) err-unauthorized)
    (map-set loans
      { loan-id: loan-id }
      (merge loan { insurance-linked: true })
    )
    (ok true)
  )
)

(define-public (update-loan-status (loan-id uint) (new-status (string-ascii 20)))
  (let
    (
      (loan (unwrap! (map-get? loans { loan-id: loan-id }) err-not-found))
    )
    (asserts! (is-eq (get lender loan) tx-sender) err-unauthorized)
    (map-set loans
      { loan-id: loan-id }
      (merge loan { status: new-status })
    )
    (ok true)
  )
)

(define-read-only (get-loan (loan-id uint))
  (ok (map-get? loans { loan-id: loan-id }))
)

(define-read-only (get-payment (loan-id uint) (payment-id uint))
  (ok (map-get? payments { loan-id: loan-id, payment-id: payment-id }))
)

(define-read-only (get-loan-count)
  (ok (var-get loan-counter))
)

