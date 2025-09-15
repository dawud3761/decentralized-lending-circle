;; loan-manager
;; Creates and manages loan agreements, handles automated payments and interest calculations, processes defaults and collections, and maintains borrower payment history records.

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u1))
(define-constant ERR_INVALID_PARAMS (err u2))
(define-constant ERR_NOT_FOUND (err u3))
(define-constant ERR_LOAN_EXISTS (err u4))
(define-constant ERR_INSUFFICIENT_FUNDS (err u5))

;; Data maps
(define-map loans
    { loan-id: (string-ascii 64) }
    {
        borrower: principal,
        lender: principal,
        amount: uint,
        interest-rate: uint,
        term-months: uint,
        monthly-payment: uint,
        payments-made: uint,
        status: (string-ascii 16),
        created-at: uint,
        due-date: uint
    }
)

(define-map payment-history
    { payment-id: (string-ascii 64) }
    {
        loan-id: (string-ascii 64),
        amount: uint,
        payment-date: uint,
        payment-type: (string-ascii 16)
    }
)

(define-map borrower-profiles
    { borrower: principal }
    {
        total-loans: uint,
        active-loans: uint,
        payment-history-score: uint,
        default-count: uint
    }
)

(define-data-var total-loans uint u0)
(define-data-var platform-fee uint u5) ;; 5% platform fee

;; Public functions
(define-public (create-loan (loan-id (string-ascii 64)) (borrower principal) (amount uint) (interest-rate uint) (term-months uint))
    (let (
        (caller tx-sender)
        (current-block block-height)
        (monthly-payment (/ (* amount (+ u100 interest-rate)) (* u100 term-months)))
        (due-date (+ current-block (* term-months u144))) ;; Approximate blocks per month
    )
        (asserts! (> (len loan-id) u0) ERR_INVALID_PARAMS)
        (asserts! (> amount u0) ERR_INVALID_PARAMS)
        (asserts! (> term-months u0) ERR_INVALID_PARAMS)
        (asserts! (is-none (map-get? loans { loan-id: loan-id })) ERR_LOAN_EXISTS)
        
        (map-set loans
            { loan-id: loan-id }
            {
                borrower: borrower,
                lender: caller,
                amount: amount,
                interest-rate: interest-rate,
                term-months: term-months,
                monthly-payment: monthly-payment,
                payments-made: u0,
                status: "active",
                created-at: current-block,
                due-date: due-date
            }
        )
        
        ;; Update borrower profile
        (match (map-get? borrower-profiles { borrower: borrower })
            existing-profile (map-set borrower-profiles
                { borrower: borrower }
                (merge existing-profile {
                    total-loans: (+ (get total-loans existing-profile) u1),
                    active-loans: (+ (get active-loans existing-profile) u1)
                }))
            (map-set borrower-profiles
                { borrower: borrower }
                {
                    total-loans: u1,
                    active-loans: u1,
                    payment-history-score: u50,
                    default-count: u0
                })
        )
        
        (var-set total-loans (+ (var-get total-loans) u1))
        (ok loan-id)
    )
)

(define-public (make-payment (loan-id (string-ascii 64)) (payment-amount uint))
    (let (
        (caller tx-sender)
        (current-block block-height)
        (loan-data (unwrap! (map-get? loans { loan-id: loan-id }) ERR_NOT_FOUND))
        (borrower (get borrower loan-data))
        (payment-id (concat loan-id (int-to-ascii current-block)))
    )
        (asserts! (is-eq caller borrower) ERR_NOT_AUTHORIZED)
        (asserts! (> payment-amount u0) ERR_INVALID_PARAMS)
        (asserts! (is-eq (get status loan-data) "active") ERR_INVALID_PARAMS)
        
        ;; Record payment
        (map-set payment-history
            { payment-id: payment-id }
            {
                loan-id: loan-id,
                amount: payment-amount,
                payment-date: current-block,
                payment-type: "regular"
            }
        )
        
        ;; Update loan
        (map-set loans
            { loan-id: loan-id }
            (merge loan-data {
                payments-made: (+ (get payments-made loan-data) u1)
            })
        )
        
        ;; Check if loan is paid off
        (let ((total-payments (+ (get payments-made loan-data) u1)))
            (if (>= total-payments (get term-months loan-data))
                (map-set loans
                    { loan-id: loan-id }
                    (merge loan-data {
                        status: "completed",
                        payments-made: total-payments
                    }))
                true
            )
        )
        
        (ok true)
    )
)

(define-public (process-default (loan-id (string-ascii 64)))
    (let (
        (loan-data (unwrap! (map-get? loans { loan-id: loan-id }) ERR_NOT_FOUND))
        (borrower (get borrower loan-data))
        (current-block block-height)
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (asserts! (> current-block (get due-date loan-data)) ERR_INVALID_PARAMS)
        
        ;; Mark loan as defaulted
        (map-set loans
            { loan-id: loan-id }
            (merge loan-data { status: "defaulted" })
        )
        
        ;; Update borrower profile
        (match (map-get? borrower-profiles { borrower: borrower })
            existing-profile (map-set borrower-profiles
                { borrower: borrower }
                (merge existing-profile {
                    active-loans: (- (get active-loans existing-profile) u1),
                    default-count: (+ (get default-count existing-profile) u1),
                    payment-history-score: (if (> (get payment-history-score existing-profile) u20)
                                          (- (get payment-history-score existing-profile) u20)
                                          u0)
                }))
            false
        )
        
        (ok true)
    )
)

;; Read-only functions
(define-read-only (get-loan (loan-id (string-ascii 64)))
    (map-get? loans { loan-id: loan-id })
)

(define-read-only (get-borrower-profile (borrower principal))
    (map-get? borrower-profiles { borrower: borrower })
)

(define-read-only (get-contract-stats)
    {
        total-loans: (var-get total-loans),
        platform-fee: (var-get platform-fee),
        owner: CONTRACT_OWNER
    }
)
