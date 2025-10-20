;; Captive Insurance Program Contract
;; Manages captive insurance program design, risk retention, claims administration, and financial reporting

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PROGRAM-NOT-FOUND (err u101))
(define-constant ERR-CLAIM-NOT-FOUND (err u102))
(define-constant ERR-INSUFFICIENT-FUNDS (err u103))
(define-constant ERR-INVALID-AMOUNT (err u104))

;; Data Variables
(define-data-var next-program-id uint u1)
(define-data-var next-policy-id uint u1)
(define-data-var next-claim-id uint u1)

;; Data Maps
(define-map InsurancePrograms
    { program-id: uint }
    {
        name: (string-ascii 50),
        program-type: (string-ascii 30),
        retention-limit: uint,
        total-capacity: uint,
        inception-date: uint,
        status: (string-ascii 20)
    }
)

(define-map Policies
    { policy-id: uint }
    {
        program-id: uint,
        insured-name: (string-ascii 50),
        coverage-amount: uint,
        premium: uint,
        policy-period: uint,
        effective-date: uint,
        status: (string-ascii 20)
    }
)

(define-map Claims
    { claim-id: uint }
    {
        policy-id: uint,
        claimant: (string-ascii 50),
        claim-amount: uint,
        reported-date: uint,
        loss-date: uint,
        claim-type: (string-ascii 30),
        status: (string-ascii 20)
    }
)

(define-map ClaimReserves
    { claim-id: uint }
    {
        reserved-amount: uint,
        paid-amount: uint,
        outstanding: uint,
        last-updated: uint
    }
)

(define-map ProgramFinancials
    { program-id: uint, reporting-period: uint }
    {
        premium-income: uint,
        claim-payments: uint,
        reserves: uint,
        profit-loss: int,
        expense-ratio: uint
    }
)

(define-map RiskRetention
    { program-id: uint }
    {
        retained-limit: uint,
        excess-coverage: uint,
        reinsurance-cost: uint,
        attachment-point: uint
    }
)

;; Authorization check
(define-private (is-authorized)
    (is-eq tx-sender CONTRACT-OWNER)
)

;; Create new insurance program
(define-public (create-program (name (string-ascii 50)) (program-type (string-ascii 30)) (retention-limit uint) (capacity uint))
    (let ((program-id (var-get next-program-id)))
        (asserts! (is-authorized) ERR-NOT-AUTHORIZED)
        (asserts! (> capacity u0) ERR-INVALID-AMOUNT)
        (map-set InsurancePrograms
            { program-id: program-id }
            {
                name: name,
                program-type: program-type,
                retention-limit: retention-limit,
                total-capacity: capacity,
                inception-date: burn-block-height,
                status: "active"
            }
        )
        (var-set next-program-id (+ program-id u1))
        (ok program-id)
    )
)

;; Set risk retention structure
(define-public (set-risk-retention (program-id uint) (retained-limit uint) (excess-coverage uint) (reinsurance-cost uint))
    (begin
        (asserts! (is-authorized) ERR-NOT-AUTHORIZED)
        (asserts! (is-some (map-get? InsurancePrograms { program-id: program-id })) ERR-PROGRAM-NOT-FOUND)
        (map-set RiskRetention
            { program-id: program-id }
            {
                retained-limit: retained-limit,
                excess-coverage: excess-coverage,
                reinsurance-cost: reinsurance-cost,
                attachment-point: retained-limit
            }
        )
        (ok true)
    )
)

;; Issue policy under program
(define-public (issue-policy (program-id uint) (insured-name (string-ascii 50)) (coverage-amount uint) (premium uint) (policy-period uint))
    (let ((policy-id (var-get next-policy-id)))
        (asserts! (is-authorized) ERR-NOT-AUTHORIZED)
        (asserts! (is-some (map-get? InsurancePrograms { program-id: program-id })) ERR-PROGRAM-NOT-FOUND)
        (asserts! (> coverage-amount u0) ERR-INVALID-AMOUNT)
        (map-set Policies
            { policy-id: policy-id }
            {
                program-id: program-id,
                insured-name: insured-name,
                coverage-amount: coverage-amount,
                premium: premium,
                policy-period: policy-period,
                effective-date: burn-block-height,
                status: "active"
            }
        )
        (var-set next-policy-id (+ policy-id u1))
        (ok policy-id)
    )
)

;; File claim
(define-public (file-claim (policy-id uint) (claimant (string-ascii 50)) (claim-amount uint) (loss-date uint) (claim-type (string-ascii 30)))
    (let ((claim-id (var-get next-claim-id)))
        (asserts! (is-some (map-get? Policies { policy-id: policy-id })) (err u105))
        (asserts! (> claim-amount u0) ERR-INVALID-AMOUNT)
        (map-set Claims
            { claim-id: claim-id }
            {
                policy-id: policy-id,
                claimant: claimant,
                claim-amount: claim-amount,
                reported-date: burn-block-height,
                loss-date: loss-date,
                claim-type: claim-type,
                status: "reported"
            }
        )
        (map-set ClaimReserves
            { claim-id: claim-id }
            {
                reserved-amount: claim-amount,
                paid-amount: u0,
                outstanding: claim-amount,
                last-updated: burn-block-height
            }
        )
        (var-set next-claim-id (+ claim-id u1))
        (ok claim-id)
    )
)

;; Process claim payment
(define-public (process-claim-payment (claim-id uint) (payment-amount uint))
    (let (
        (claim (unwrap! (map-get? Claims { claim-id: claim-id }) ERR-CLAIM-NOT-FOUND))
        (reserve (unwrap! (map-get? ClaimReserves { claim-id: claim-id }) ERR-CLAIM-NOT-FOUND))
    )
        (asserts! (is-authorized) ERR-NOT-AUTHORIZED)
        (asserts! (<= payment-amount (get outstanding reserve)) ERR-INSUFFICIENT-FUNDS)
        (let (
            (new-paid (+ (get paid-amount reserve) payment-amount))
            (new-outstanding (- (get outstanding reserve) payment-amount))
        )
            (map-set ClaimReserves
                { claim-id: claim-id }
                (merge reserve {
                    paid-amount: new-paid,
                    outstanding: new-outstanding,
                    last-updated: burn-block-height
                })
            )
            (if (is-eq new-outstanding u0)
                (map-set Claims
                    { claim-id: claim-id }
                    (merge claim { status: "closed" })
                )
                (map-set Claims
                    { claim-id: claim-id }
                    (merge claim { status: "processing" })
                )
            )
            (ok new-outstanding)
        )
    )
)

;; Generate financial report
(define-public (generate-financial-report (program-id uint) (period uint) (premium-income uint) (claim-payments uint) (reserves uint))
    (let (
        (profit-loss (- (to-int premium-income) (to-int (+ claim-payments reserves))))
        (expense-ratio (if (> premium-income u0) (/ (* claim-payments u100) premium-income) u0))
    )
        (asserts! (is-authorized) ERR-NOT-AUTHORIZED)
        (asserts! (is-some (map-get? InsurancePrograms { program-id: program-id })) ERR-PROGRAM-NOT-FOUND)
        (map-set ProgramFinancials
            { program-id: program-id, reporting-period: period }
            {
                premium-income: premium-income,
                claim-payments: claim-payments,
                reserves: reserves,
                profit-loss: profit-loss,
                expense-ratio: expense-ratio
            }
        )
        (ok true)
    )
)

;; Get program details
(define-read-only (get-program (program-id uint))
    (map-get? InsurancePrograms { program-id: program-id })
)

;; Get policy details
(define-read-only (get-policy (policy-id uint))
    (map-get? Policies { policy-id: policy-id })
)

;; Get claim details
(define-read-only (get-claim (claim-id uint))
    (map-get? Claims { claim-id: claim-id })
)

;; Get claim reserves
(define-read-only (get-claim-reserves (claim-id uint))
    (map-get? ClaimReserves { claim-id: claim-id })
)

;; Get financial report
(define-read-only (get-financial-report (program-id uint) (period uint))
    (map-get? ProgramFinancials { program-id: program-id, reporting-period: period })
)

;; Get risk retention structure
(define-read-only (get-risk-retention (program-id uint))
    (map-get? RiskRetention { program-id: program-id })
)

;; Update claim status
(define-public (update-claim-status (claim-id uint) (new-status (string-ascii 20)))
    (let ((claim (unwrap! (map-get? Claims { claim-id: claim-id }) ERR-CLAIM-NOT-FOUND)))
        (asserts! (is-authorized) ERR-NOT-AUTHORIZED)
        (map-set Claims
            { claim-id: claim-id }
            (merge claim { status: new-status })
        )
        (ok true)
    )
)


;; title: captive-program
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

