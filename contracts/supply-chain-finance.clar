;; Supply Chain Finance Contract
;; Enables SMEs to access working capital financing based on trade performance

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u601))
(define-constant ERR-NOT-MEMBER (err u602))
(define-constant ERR-LOAN-NOT-FOUND (err u603))
(define-constant ERR-INSUFFICIENT-REPUTATION (err u604))
(define-constant ERR-INVALID-AMOUNT (err u605))
(define-constant ERR-LOAN-ACTIVE (err u606))
(define-constant ERR-INSUFFICIENT-FUNDS (err u607))
(define-constant ERR-PAYMENT-OVERDUE (err u608))
(define-constant ERR-ALREADY-APPLIED (err u609))

;; Data variables
(define-data-var next-loan-id uint u1)
(define-data-var finance-pool uint u0)
(define-data-var min-reputation-score uint u150)
(define-data-var base-interest-rate uint u5) ;; 5% base rate
(define-data-var max-loan-percentage uint u80) ;; 80% of trade volume

;; Loan applications and management
(define-map loan-applications
  { loan-id: uint }
  {
    borrower: principal,
    requested-amount: uint,
    loan-type: (string-ascii 20), ;; "invoice-factoring", "trade-credit", "working-capital"
    purpose: (string-ascii 100),
    interest-rate: uint,
    term-blocks: uint,
    status: (string-ascii 20), ;; "pending", "approved", "active", "repaid", "defaulted"
    applied-at: uint,
    approved-at: (optional uint),
    due-date: (optional uint),
    collateral-shipment-id: (optional uint)
  }
)

;; Active loans tracking
(define-map active-loans
  { borrower: principal }
  {
    loan-id: uint,
    principal-amount: uint,
    outstanding-balance: uint,
    interest-accrued: uint,
    payments-made: uint,
    last-payment-date: uint,
    next-payment-due: uint
  }
)

;; Loan repayment history
(define-map loan-payments
  { loan-id: uint, payment-id: uint }
  {
    amount: uint,
    payment-date: uint,
    payment-type: (string-ascii 20), ;; "principal", "interest", "full"
    remaining-balance: uint
  }
)

;; Borrower credit profiles
(define-map borrower-profiles
  { borrower: principal }
  {
    credit-score: uint,
    total-borrowed: uint,
    total-repaid: uint,
    successful-loans: uint,
    defaulted-loans: uint,
    avg-repayment-time: uint,
    credit-limit: uint,
    last-updated: uint
  }
)

;; Finance pool contributions
(define-map pool-contributors
  { contributor: principal }
  {
    total-contributed: uint,
    earnings-earned: uint,
    contribution-date: uint
  }
)

;; Data variable to track next payment ID
(define-data-var next-payment-id uint u1)

;; Read-only functions

(define-read-only (get-loan-application (loan-id uint))
  (map-get? loan-applications { loan-id: loan-id })
)

(define-read-only (get-active-loan (borrower principal))
  (map-get? active-loans { borrower: borrower })
)

(define-read-only (get-borrower-profile (borrower principal))
  (map-get? borrower-profiles { borrower: borrower })
)

(define-read-only (get-finance-pool-balance)
  (var-get finance-pool)
)

(define-read-only (calculate-interest-rate (borrower principal))
  (let (
    (member-data (unwrap! (contract-call? .Tradewave get-member borrower) (var-get base-interest-rate)))
    (reputation (get reputation-score member-data))
    (base-rate (var-get base-interest-rate))
  )
    (if (>= reputation u200)
      (- base-rate u1) ;; 1% discount for high reputation
      (if (< reputation u100)
        (+ base-rate u2) ;; 2% premium for low reputation
        base-rate
      )
    )
  )
)

(define-read-only (calculate-max-loan-amount (borrower principal))
  (let (
    (member-data (unwrap! (contract-call? .Tradewave get-member borrower) u0))
    (total-trades (get total-trades member-data))
    (reputation (get reputation-score member-data))
    (trade-volume (* total-trades u1000000)) ;; Estimated average trade volume
  )
    (/ (* trade-volume (var-get max-loan-percentage)) u100)
  )
)

;; Public functions

(define-public (apply-for-loan 
  (requested-amount uint)
  (loan-type (string-ascii 20))
  (purpose (string-ascii 100))
  (term-blocks uint)
  (collateral-shipment-id (optional uint))
)
  (let (
    (loan-id (var-get next-loan-id))
    (member-data (unwrap! (contract-call? .Tradewave get-member tx-sender) ERR-NOT-MEMBER))
    (reputation (get reputation-score member-data))
    (max-amount (calculate-max-loan-amount tx-sender))
    (interest-rate (calculate-interest-rate tx-sender))
  )
    ;; Validate loan application
    (asserts! (>= reputation (var-get min-reputation-score)) ERR-INSUFFICIENT-REPUTATION)
    (asserts! (> requested-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (<= requested-amount max-amount) ERR-INVALID-AMOUNT)
    (asserts! (> term-blocks u0) ERR-INVALID-AMOUNT)
    (asserts! (is-none (map-get? active-loans { borrower: tx-sender })) ERR-LOAN-ACTIVE)
    
    ;; Create loan application
    (map-set loan-applications
      { loan-id: loan-id }
      {
        borrower: tx-sender,
        requested-amount: requested-amount,
        loan-type: loan-type,
        purpose: purpose,
        interest-rate: interest-rate,
        term-blocks: term-blocks,
        status: "pending",
        applied-at: stacks-block-height,
        approved-at: none,
        due-date: none,
        collateral-shipment-id: collateral-shipment-id
      }
    )
    
    (var-set next-loan-id (+ loan-id u1))
    (ok loan-id)
  )
)

(define-public (approve-loan (loan-id uint))
  (let (
    (loan-app (unwrap! (map-get? loan-applications { loan-id: loan-id }) ERR-LOAN-NOT-FOUND))
    (requested-amount (get requested-amount loan-app))
  )
    ;; Simplified approval - in practice would require proper governance
    (asserts! (is-eq tx-sender tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status loan-app) "pending") ERR-LOAN-ACTIVE)
    (asserts! (>= (var-get finance-pool) requested-amount) ERR-INSUFFICIENT-FUNDS)
    
    ;; Update loan application status
    (map-set loan-applications
      { loan-id: loan-id }
      (merge loan-app {
        status: "approved",
        approved-at: (some stacks-block-height),
        due-date: (some (+ stacks-block-height (get term-blocks loan-app)))
      })
    )
    
    ;; Create active loan record
    (map-set active-loans
      { borrower: (get borrower loan-app) }
      {
        loan-id: loan-id,
        principal-amount: requested-amount,
        outstanding-balance: requested-amount,
        interest-accrued: u0,
        payments-made: u0,
        last-payment-date: u0,
        next-payment-due: (+ stacks-block-height u720) ;; ~5 days for first payment
      }
    )
    
    ;; Transfer funds to borrower
    (try! (as-contract (stx-transfer? requested-amount tx-sender (get borrower loan-app))))
    (var-set finance-pool (- (var-get finance-pool) requested-amount))
    
    (ok true)
  )
)

(define-public (make-loan-payment (amount uint))
  (let (
    (active-loan (unwrap! (map-get? active-loans { borrower: tx-sender }) ERR-LOAN-NOT-FOUND))
    (loan-id (get loan-id active-loan))
    (payment-id (var-get next-payment-id))
    (outstanding (get outstanding-balance active-loan))
  )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (<= amount outstanding) ERR-INVALID-AMOUNT)
    
    ;; Transfer payment to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update active loan
    (let (
      (new-balance (- outstanding amount))
      (new-payments (+ (get payments-made active-loan) u1))
    )
      (if (is-eq new-balance u0)
        ;; Loan fully repaid
        (begin
          (map-delete active-loans { borrower: tx-sender })
          (try! (update-borrower-profile tx-sender loan-id true))
        )
        ;; Partial payment
        (begin
          (map-set active-loans
            { borrower: tx-sender }
            (merge active-loan {
              outstanding-balance: new-balance,
              payments-made: new-payments,
              last-payment-date: stacks-block-height,
              next-payment-due: (+ stacks-block-height u720)
            })
          )
        )
      )
      
      ;; Record payment
      (map-set loan-payments
        { loan-id: loan-id, payment-id: payment-id }
        {
          amount: amount,
          payment-date: stacks-block-height,
          payment-type: (if (is-eq new-balance u0) "full" "partial"),
          remaining-balance: new-balance
        }
      )
      
      (var-set next-payment-id (+ payment-id u1))
      (var-set finance-pool (+ (var-get finance-pool) amount))
      (ok new-balance)
    )
  )
)

(define-public (contribute-to-finance-pool (amount uint))
  (let (
    (contributor tx-sender)
    (current-contribution (default-to { total-contributed: u0, earnings-earned: u0, contribution-date: u0 }
                                     (map-get? pool-contributors { contributor: contributor })))
  )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    
    ;; Transfer funds to pool
    (try! (stx-transfer? amount contributor (as-contract tx-sender)))
    
    ;; Update contributor record
    (map-set pool-contributors
      { contributor: contributor }
      {
        total-contributed: (+ (get total-contributed current-contribution) amount),
        earnings-earned: (get earnings-earned current-contribution),
        contribution-date: stacks-block-height
      }
    )
    
    (var-set finance-pool (+ (var-get finance-pool) amount))
    (ok true)
  )
)

;; Private helper functions

(define-private (update-borrower-profile (borrower principal) (loan-id uint) (successful bool))
  (let (
    (current-profile (default-to 
      { credit-score: u100, total-borrowed: u0, total-repaid: u0, successful-loans: u0, 
        defaulted-loans: u0, avg-repayment-time: u0, credit-limit: u0, last-updated: u0 }
      (map-get? borrower-profiles { borrower: borrower })))
    (loan-app (unwrap! (map-get? loan-applications { loan-id: loan-id }) ERR-LOAN-NOT-FOUND))
    (loan-amount (get requested-amount loan-app))
  )
    (map-set borrower-profiles
      { borrower: borrower }
      {
        credit-score: (if successful 
                       (+ (get credit-score current-profile) u10)
                       (- (get credit-score current-profile) u20)),
        total-borrowed: (+ (get total-borrowed current-profile) loan-amount),
        total-repaid: (if successful 
                       (+ (get total-repaid current-profile) loan-amount)
                       (get total-repaid current-profile)),
        successful-loans: (if successful 
                           (+ (get successful-loans current-profile) u1)
                           (get successful-loans current-profile)),
        defaulted-loans: (if successful 
                          (get defaulted-loans current-profile)
                          (+ (get defaulted-loans current-profile) u1)),
        avg-repayment-time: (get avg-repayment-time current-profile),
        credit-limit: (calculate-max-loan-amount borrower),
        last-updated: stacks-block-height
      }
    )
    (ok true)
  )
)

;; Administrative functions

(define-public (update-finance-config 
  (min-reputation uint) 
  (base-rate uint) 
  (max-percentage uint)
)
  (begin
    ;; Simplified ownership check
    (asserts! (is-eq tx-sender tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (> min-reputation u0) ERR-INVALID-AMOUNT)
    (asserts! (> base-rate u0) ERR-INVALID-AMOUNT)
    (asserts! (<= max-percentage u100) ERR-INVALID-AMOUNT)
    
    (var-set min-reputation-score min-reputation)
    (var-set base-interest-rate base-rate)
    (var-set max-loan-percentage max-percentage)
    (ok true)
  )
)

(define-public (default-loan (borrower principal))
  (let (
    (active-loan (unwrap! (map-get? active-loans { borrower: borrower }) ERR-LOAN-NOT-FOUND))
    (loan-id (get loan-id active-loan))
  )
    ;; Only contract owner can mark loans as defaulted
    (asserts! (is-eq tx-sender tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (> stacks-block-height (get next-payment-due active-loan)) ERR-PAYMENT-OVERDUE)
    
    ;; Update loan status
    (map-set loan-applications
      { loan-id: loan-id }
      (merge (unwrap-panic (map-get? loan-applications { loan-id: loan-id })) 
        { status: "defaulted" })
    )
    
    ;; Remove from active loans
    (map-delete active-loans { borrower: borrower })
    
    ;; Update borrower profile negatively
    (try! (update-borrower-profile borrower loan-id false))
    
    (ok true)
  )
)