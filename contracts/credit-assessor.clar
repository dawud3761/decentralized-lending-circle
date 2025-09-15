;; credit-assessor
;; Evaluates borrower creditworthiness using on-chain and off-chain data, manages community-based reputation scoring, and calculates risk-adjusted interest rates for loan applications.

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u1))
(define-constant ERR_INVALID_PARAMS (err u2))
(define-constant ERR_NOT_FOUND (err u3))

;; Data maps
(define-map credit-scores
    { borrower: principal }
    {
        base-score: uint,
        on-chain-score: uint,
        community-score: uint,
        final-score: uint,
        last-updated: uint,
        assessment-count: uint
    }
)

(define-map risk-assessments
    { assessment-id: (string-ascii 64) }
    {
        borrower: principal,
        requested-amount: uint,
        risk-level: (string-ascii 16),
        recommended-rate: uint,
        assessor: principal,
        assessment-date: uint
    }
)

(define-map community-endorsements
    { endorsement-id: (string-ascii 64) }
    {
        endorser: principal,
        borrower: principal,
        endorsement-type: (string-ascii 32),
        weight: uint,
        created-at: uint
    }
)

(define-data-var total-assessments uint u0)
(define-data-var base-interest-rate uint u12) ;; 12% base rate

;; Public functions
(define-public (assess-creditworthiness (borrower principal) (requested-amount uint))
    (let (
        (caller tx-sender)
        (current-block block-height)
        (assessment-id (concat (principal-to-string borrower) (int-to-ascii current-block)))
        (existing-score (map-get? credit-scores { borrower: borrower }))
        (base-score (match existing-score
                    score (get final-score score)
                    u50)) ;; Default score for new borrowers
        
        ;; Calculate risk-adjusted interest rate
        (risk-multiplier (if (<= base-score u30) u150    ;; High risk: +50%
                        (if (<= base-score u70) u125     ;; Medium risk: +25%
                                              u100)))    ;; Low risk: no change
        (recommended-rate (/ (* (var-get base-interest-rate) risk-multiplier) u100))
        (risk-level (if (<= base-score u30) "high"
                    (if (<= base-score u70) "medium" "low")))
    )
        (asserts! (> requested-amount u0) ERR_INVALID_PARAMS)
        
        ;; Record assessment
        (map-set risk-assessments
            { assessment-id: assessment-id }
            {
                borrower: borrower,
                requested-amount: requested-amount,
                risk-level: risk-level,
                recommended-rate: recommended-rate,
                assessor: caller,
                assessment-date: current-block
            }
        )
        
        ;; Update credit score assessment count
        (match existing-score
            score (map-set credit-scores
                { borrower: borrower }
                (merge score {
                    assessment-count: (+ (get assessment-count score) u1),
                    last-updated: current-block
                }))
            (map-set credit-scores
                { borrower: borrower }
                {
                    base-score: u50,
                    on-chain-score: u50,
                    community-score: u50,
                    final-score: u50,
                    last-updated: current-block,
                    assessment-count: u1
                })
        )
        
        (var-set total-assessments (+ (var-get total-assessments) u1))
        (ok { assessment-id: assessment-id, recommended-rate: recommended-rate, risk-level: risk-level })
    )
)

(define-public (update-credit-score (borrower principal) (new-on-chain-score uint) (new-community-score uint))
    (let (
        (current-block block-height)
        (existing-score (map-get? credit-scores { borrower: borrower }))
        (base-score (match existing-score
                    score (get base-score score)
                    u50))
        (final-score (/ (+ base-score new-on-chain-score new-community-score) u3))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (asserts! (<= new-on-chain-score u100) ERR_INVALID_PARAMS)
        (asserts! (<= new-community-score u100) ERR_INVALID_PARAMS)
        
        (map-set credit-scores
            { borrower: borrower }
            {
                base-score: base-score,
                on-chain-score: new-on-chain-score,
                community-score: new-community-score,
                final-score: final-score,
                last-updated: current-block,
                assessment-count: (match existing-score
                                 score (get assessment-count score)
                                 u0)
            }
        )
        
        (ok final-score)
    )
)

(define-public (endorse-borrower (borrower principal) (endorsement-type (string-ascii 32)) (weight uint))
    (let (
        (caller tx-sender)
        (current-block block-height)
        (endorsement-id (concat (principal-to-string caller) (principal-to-string borrower)))
    )
        (asserts! (not (is-eq caller borrower)) ERR_INVALID_PARAMS)
        (asserts! (> weight u0) ERR_INVALID_PARAMS)
        (asserts! (<= weight u10) ERR_INVALID_PARAMS)
        
        (map-set community-endorsements
            { endorsement-id: endorsement-id }
            {
                endorser: caller,
                borrower: borrower,
                endorsement-type: endorsement-type,
                weight: weight,
                created-at: current-block
            }
        )
        
        (ok true)
    )
)

;; Read-only functions
(define-read-only (get-credit-score (borrower principal))
    (map-get? credit-scores { borrower: borrower })
)

(define-read-only (get-risk-assessment (assessment-id (string-ascii 64)))
    (map-get? risk-assessments { assessment-id: assessment-id })
)

(define-read-only (calculate-interest-rate (borrower principal))
    (let (
        (credit-data (map-get? credit-scores { borrower: borrower }))
        (score (match credit-data
               data (get final-score data)
               u50)) ;; Default for new borrowers
        (risk-multiplier (if (<= score u30) u150
                        (if (<= score u70) u125 u100)))
    )
        (/ (* (var-get base-interest-rate) risk-multiplier) u100)
    )
)

(define-read-only (get-contract-stats)
    {
        total-assessments: (var-get total-assessments),
        base-interest-rate: (var-get base-interest-rate),
        owner: CONTRACT_OWNER
    }
)
