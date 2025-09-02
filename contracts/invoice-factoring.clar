;; Invoice Factoring Network Smart Contract
;; Enables suppliers to sell unpaid invoices to investors with risk assessment and automated collections

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u1))
(define-constant ERR_INVOICE_NOT_FOUND (err u2))
(define-constant ERR_INSUFFICIENT_FUNDS (err u3))
(define-constant ERR_INVALID_STATUS (err u4))
(define-constant ERR_AUCTION_ENDED (err u5))
(define-constant ERR_AUCTION_ACTIVE (err u6))
(define-constant ERR_ALREADY_PAID (err u7))

;; Status constants
(define-constant STATUS_PENDING u1)
(define-constant STATUS_AUCTION u2)
(define-constant STATUS_SOLD u3)
(define-constant STATUS_PAID u4)
(define-constant STATUS_DEFAULTED u5)

;; Data Variables
(define-data-var next-invoice-id uint u1)
(define-data-var platform-fee-rate uint u250) ;; 2.5% in basis points

;; Invoice Data Structure
(define-map invoices
  { invoice-id: uint }
  {
    supplier: principal,
    debtor: principal,
    amount: uint,
    due-date: uint,
    risk-score: uint, ;; 1-100 (100 = highest risk)
    status: uint,
    auction-end: uint,
    winning-bid-rate: uint, ;; basis points
    investor: (optional principal),
    paid-amount: uint
  }
)

;; Bids for invoice auctions
(define-map auction-bids
  { invoice-id: uint, bidder: principal }
  { discount-rate: uint, amount: uint }
)

;; Highest bid tracker for each auction
(define-map highest-bids
  { invoice-id: uint }
  { bidder: principal, discount-rate: uint }
)

;; Investor balances for escrowed funds
(define-map investor-balances
  { investor: principal }
  { balance: uint }
)

;; Public Functions

;; Submit invoice for factoring
(define-public (submit-invoice (debtor principal) (amount uint) (due-date uint))
  (let
    (
      (invoice-id (var-get next-invoice-id))
      (risk-score (calculate-risk-score debtor amount due-date))
    )
    (map-set invoices
      { invoice-id: invoice-id }
      {
        supplier: tx-sender,
        debtor: debtor,
        amount: amount,
        due-date: due-date,
        risk-score: risk-score,
        status: STATUS_PENDING,
        auction-end: u0,
        winning-bid-rate: u0,
        investor: none,
        paid-amount: u0
      }
    )
    (var-set next-invoice-id (+ invoice-id u1))
    (ok invoice-id)
  )
)

;; Start auction for approved invoice
(define-public (start-auction (invoice-id uint) (auction-duration uint))
  (let
    (
      (invoice-data (unwrap! (map-get? invoices { invoice-id: invoice-id }) ERR_INVOICE_NOT_FOUND))
    )
    (asserts! (is-eq (get supplier invoice-data) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status invoice-data) STATUS_PENDING) ERR_INVALID_STATUS)
    (map-set invoices
      { invoice-id: invoice-id }
      (merge invoice-data {
        status: STATUS_AUCTION,
        auction-end: (+ burn-block-height auction-duration)
      })
    )
    (ok true)
  )
)

;; Deposit funds for bidding
(define-public (deposit-funds (amount uint))
  (let
    (
      (current-balance (default-to u0 (get balance (map-get? investor-balances { investor: tx-sender }))))
    )
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set investor-balances
      { investor: tx-sender }
      { balance: (+ current-balance amount) }
    )
    (ok true)
  )
)

;; Place bid on invoice auction
(define-public (place-bid (invoice-id uint) (discount-rate uint))
  (let
    (
      (invoice-data (unwrap! (map-get? invoices { invoice-id: invoice-id }) ERR_INVOICE_NOT_FOUND))
      (purchase-amount (calculate-purchase-amount (get amount invoice-data) discount-rate))
      (investor-balance (default-to u0 (get balance (map-get? investor-balances { investor: tx-sender }))))
      (current-highest (map-get? highest-bids { invoice-id: invoice-id }))
    )
    (asserts! (is-eq (get status invoice-data) STATUS_AUCTION) ERR_INVALID_STATUS)
    (asserts! (<= burn-block-height (get auction-end invoice-data)) ERR_AUCTION_ENDED)
    (asserts! (>= investor-balance purchase-amount) ERR_INSUFFICIENT_FUNDS)
    
    ;; Check if this bid is better than current highest
    (asserts! 
      (match current-highest
        highest (< discount-rate (get discount-rate highest))
        true
      )
      ERR_INVALID_STATUS
    )
    
    (map-set auction-bids
      { invoice-id: invoice-id, bidder: tx-sender }
      { discount-rate: discount-rate, amount: purchase-amount }
    )
    
    (map-set highest-bids
      { invoice-id: invoice-id }
      { bidder: tx-sender, discount-rate: discount-rate }
    )
    
    (ok true)
  )
)

;; Finalize auction and transfer invoice ownership
(define-public (finalize-auction (invoice-id uint))
  (let
    (
      (invoice-data (unwrap! (map-get? invoices { invoice-id: invoice-id }) ERR_INVOICE_NOT_FOUND))
      (highest-bid (unwrap! (map-get? highest-bids { invoice-id: invoice-id }) ERR_INVALID_STATUS))
      (winning-bidder (get bidder highest-bid))
      (discount-rate (get discount-rate highest-bid))
      (purchase-amount (calculate-purchase-amount (get amount invoice-data) discount-rate))
      (platform-fee (calculate-platform-fee purchase-amount))
      (supplier-payout (- purchase-amount platform-fee))
      (investor-balance (default-to u0 (get balance (map-get? investor-balances { investor: winning-bidder }))))
    )
    (asserts! (is-eq (get status invoice-data) STATUS_AUCTION) ERR_INVALID_STATUS)
    (asserts! (> burn-block-height (get auction-end invoice-data)) ERR_AUCTION_ACTIVE)
    
    ;; Transfer funds from investor balance to supplier
    (map-set investor-balances
      { investor: winning-bidder }
      { balance: (- investor-balance purchase-amount) }
    )
    
    ;; Transfer to supplier
    (try! (as-contract (stx-transfer? supplier-payout tx-sender (get supplier invoice-data))))
    
    ;; Update invoice status
    (map-set invoices
      { invoice-id: invoice-id }
      (merge invoice-data {
        status: STATUS_SOLD,
        winning-bid-rate: discount-rate,
        investor: (some winning-bidder)
      })
    )
    
    (ok true)
  )
)

;; Process payment from debtor
(define-public (process-payment (invoice-id uint) (amount uint))
  (let
    (
      (invoice-data (unwrap! (map-get? invoices { invoice-id: invoice-id }) ERR_INVOICE_NOT_FOUND))
      (investor-principal (unwrap! (get investor invoice-data) ERR_INVALID_STATUS))
    )
    (asserts! (is-eq tx-sender (get debtor invoice-data)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status invoice-data) STATUS_SOLD) ERR_INVALID_STATUS)
    (asserts! (is-eq (get paid-amount invoice-data) u0) ERR_ALREADY_PAID)
    
    ;; Transfer payment to investor
    (try! (stx-transfer? amount tx-sender investor-principal))
    
    ;; Update invoice status
    (map-set invoices
      { invoice-id: invoice-id }
      (merge invoice-data {
        status: STATUS_PAID,
        paid-amount: amount
      })
    )
    
    (ok true)
  )
)

;; Withdraw investor funds
(define-public (withdraw-funds (amount uint))
  (let
    (
      (current-balance (default-to u0 (get balance (map-get? investor-balances { investor: tx-sender }))))
    )
    (asserts! (>= current-balance amount) ERR_INSUFFICIENT_FUNDS)
    (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
    (map-set investor-balances
      { investor: tx-sender }
      { balance: (- current-balance amount) }
    )
    (ok true)
  )
)

;; Read-only Functions

(define-read-only (get-invoice (invoice-id uint))
  (map-get? invoices { invoice-id: invoice-id })
)

(define-read-only (get-investor-balance (investor principal))
  (default-to u0 (get balance (map-get? investor-balances { investor: investor })))
)

(define-read-only (get-highest-bid (invoice-id uint))
  (map-get? highest-bids { invoice-id: invoice-id })
)

(define-read-only (get-next-invoice-id)
  (var-get next-invoice-id)
)

;; Private Functions

(define-private (calculate-risk-score (debtor principal) (amount uint) (due-date uint))
  ;; Simplified risk calculation based on amount and time to due date
  (let
    (
      (time-factor (if (> due-date burn-block-height) (- due-date burn-block-height) u0))
      (amount-factor (/ amount u1000)) ;; Simple amount-based risk
      (calculated-risk (+ u20 (/ amount-factor u10) (if (< time-factor u1000) u30 u10)))
    )
    (if (> calculated-risk u100) u100 calculated-risk)
  )
)

(define-private (calculate-purchase-amount (invoice-amount uint) (discount-rate uint))
  ;; Calculate purchase amount after discount (discount-rate in basis points)
  (- invoice-amount (/ (* invoice-amount discount-rate) u10000))
)

(define-private (calculate-platform-fee (amount uint))
  ;; Calculate platform fee (2.5%)
  (/ (* amount (var-get platform-fee-rate)) u10000)
)

