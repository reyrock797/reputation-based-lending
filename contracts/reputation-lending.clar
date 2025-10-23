;; reputation-lending
;; Calculates reputation scores, evaluates loan applications, manages disbursement and repayment with interest

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-loan-not-found (err u102))
(define-constant err-insufficient-reputation (err u103))
(define-constant err-loan-active (err u104))
(define-constant err-invalid-amount (err u105))
(define-constant err-already-repaid (err u106))
(define-constant err-insufficient-payment (err u107))

;; Loan status
(define-constant status-pending u1)
(define-constant status-active u2)
(define-constant status-repaid u3)
(define-constant status-defaulted u4)

;; Reputation tiers
(define-constant tier-bronze u1) ;; 0-299 score
(define-constant tier-silver u2) ;; 300-599 score
(define-constant tier-gold u3) ;; 600-799 score
(define-constant tier-platinum u4) ;; 800+ score

;; Data Variables
(define-data-var loan-nonce uint u0)
(define-data-var total-loans-issued uint u0)
(define-data-var total-volume-lent uint u0)
(define-data-var base-interest-rate uint u10) ;; 10% base rate

;; Data Maps

;; User reputation scores
(define-map reputation-scores
  principal
  {
    score: uint,
    loans-taken: uint,
    loans-repaid: uint,
    defaults: uint,
    last-updated: uint
  }
)

;; Loan records
(define-map loans
  uint
  {
    borrower: principal,
    principal-amount: uint,
    interest-rate: uint,
    due-block: uint,
    status: uint,
    created-at: uint,
    repaid-amount: uint,
    repaid-at: (optional uint)
  }
)

;; Maps borrower to their loan IDs
(define-map borrower-loans
  principal
  (list 50 uint)
)

;; Public Functions

;; Initialize reputation for new user
(define-public (initialize-reputation)
  (begin
    (asserts! (is-none (map-get? reputation-scores tx-sender)) err-loan-active)
    (map-set reputation-scores tx-sender {
      score: u300, ;; Starting silver tier
      loans-taken: u0,
      loans-repaid: u0,
      defaults: u0,
      last-updated: block-height
    })
    (ok true)
  )
)

;; Apply for loan
(define-public (apply-for-loan (amount uint) (duration-blocks uint))
  (let
    (
      (reputation (unwrap! (map-get? reputation-scores tx-sender) err-insufficient-reputation))
      (loan-id (var-get loan-nonce))
      (interest-rate (calculate-interest-rate (get score reputation)))
      (borrower-loan-list (default-to (list) (map-get? borrower-loans tx-sender)))
    )
    (asserts! (>= (get score reputation) u300) err-insufficient-reputation) ;; Min silver tier
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (<= amount (* (get score reputation) u1000)) err-invalid-amount) ;; Max loan = score * 1000
    
    ;; Create loan
    (map-set loans loan-id {
      borrower: tx-sender,
      principal-amount: amount,
      interest-rate: interest-rate,
      due-block: (+ block-height duration-blocks),
      status: status-pending,
      created-at: block-height,
      repaid-amount: u0,
      repaid-at: none
    })
    
    (map-set borrower-loans tx-sender
      (unwrap! (as-max-len? (append borrower-loan-list loan-id) u50) err-loan-active)
    )
    
    (var-set loan-nonce (+ loan-id u1))
    (ok loan-id)
  )
)

;; Approve and disburse loan (owner or automated)
(define-public (disburse-loan (loan-id uint))
  (let
    (
      (loan (unwrap! (map-get? loans loan-id) err-loan-not-found))
      (reputation (unwrap! (map-get? reputation-scores (get borrower loan)) err-insufficient-reputation))
    )
    (asserts! (is-eq (get status loan) status-pending) err-loan-active)
    
    ;; Transfer loan amount to borrower
    (try! (as-contract (stx-transfer? (get principal-amount loan) tx-sender (get borrower loan))))
    
    ;; Update loan status
    (map-set loans loan-id
      (merge loan { status: status-active })
    )
    
    ;; Update reputation
    (map-set reputation-scores (get borrower loan)
      (merge reputation {
        loans-taken: (+ (get loans-taken reputation) u1),
        last-updated: block-height
      })
    )
    
    (var-set total-loans-issued (+ (var-get total-loans-issued) u1))
    (var-set total-volume-lent (+ (var-get total-volume-lent) (get principal-amount loan)))
    (ok true)
  )
)

;; Repay loan
(define-public (repay-loan (loan-id uint) (amount uint))
  (let
    (
      (loan (unwrap! (map-get? loans loan-id) err-loan-not-found))
      (reputation (unwrap! (map-get? reputation-scores tx-sender) err-insufficient-reputation))
      (total-due (+ (get principal-amount loan) (/ (* (get principal-amount loan) (get interest-rate loan)) u100)))
      (new-repaid-amount (+ (get repaid-amount loan) amount))
    )
    (asserts! (is-eq tx-sender (get borrower loan)) err-not-authorized)
    (asserts! (is-eq (get status loan) status-active) err-already-repaid)
    (asserts! (> amount u0) err-invalid-amount)
    
    ;; Transfer payment
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update loan
    (if (>= new-repaid-amount total-due)
      (begin
        (map-set loans loan-id
          (merge loan {
            repaid-amount: new-repaid-amount,
            status: status-repaid,
            repaid-at: (some block-height)
          })
        )
        ;; Update reputation (positive)
        (map-set reputation-scores tx-sender
          (merge reputation {
            score: (+ (get score reputation) u10),
            loans-repaid: (+ (get loans-repaid reputation) u1),
            last-updated: block-height
          })
        )
      )
      (map-set loans loan-id
        (merge loan { repaid-amount: new-repaid-amount })
      )
    )
    (ok true)
  )
)

;; Mark loan as defaulted (automated or owner)
(define-public (mark-default (loan-id uint))
  (let
    (
      (loan (unwrap! (map-get? loans loan-id) err-loan-not-found))
      (reputation (unwrap! (map-get? reputation-scores (get borrower loan)) err-insufficient-reputation))
    )
    (asserts! (is-eq (get status loan) status-active) err-already-repaid)
    (asserts! (> block-height (get due-block loan)) err-invalid-amount)
    
    ;; Update loan status
    (map-set loans loan-id
      (merge loan { status: status-defaulted })
    )
    
    ;; Update reputation (negative)
    (map-set reputation-scores (get borrower loan)
      (merge reputation {
        score: (if (> (get score reputation) u50) (- (get score reputation) u50) u0),
        defaults: (+ (get defaults reputation) u1),
        last-updated: block-height
      })
    )
    (ok true)
  )
)

;; Read-Only Functions

(define-read-only (get-reputation (user principal))
  (ok (map-get? reputation-scores user))
)

(define-read-only (get-loan (loan-id uint))
  (ok (unwrap! (map-get? loans loan-id) err-loan-not-found))
)

(define-read-only (get-borrower-loans (borrower principal))
  (ok (default-to (list) (map-get? borrower-loans borrower)))
)

(define-read-only (get-platform-stats)
  (ok {
    total-loans: (var-get total-loans-issued),
    total-volume: (var-get total-volume-lent)
  })
)

;; Private Functions

(define-private (calculate-interest-rate (score uint))
  (if (>= score u800) u5
    (if (>= score u600) u7
      (if (>= score u300) u10
        u15
      )
    )
  )
)
