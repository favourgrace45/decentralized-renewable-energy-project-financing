;; Investment Return Distributor Smart Contract
;; Distribute returns from renewable projects, calculate profit sharing, manage cash flows, and provide investor reporting

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u401))
(define-constant ERR_INVESTMENT_NOT_FOUND (err u404))
(define-constant ERR_INVALID_AMOUNT (err u400))
(define-constant ERR_INSUFFICIENT_FUNDS (err u422))
(define-constant ERR_ALREADY_EXISTS (err u409))
(define-constant ERR_INVALID_PARAMETERS (err u410))

;; Investment status
(define-constant STATUS_ACTIVE u1)
(define-constant STATUS_DISTRIBUTED u2)
(define-constant STATUS_COMPLETED u3)
(define-constant STATUS_CANCELLED u4)

;; Distribution types
(define-constant DIST_DIVIDEND u1)
(define-constant DIST_CAPITAL u2)
(define-constant DIST_BONUS u3)

;; Data Variables
(define-data-var next-investment-id uint u1)
(define-data-var next-distribution-id uint u1)
(define-data-var total-investments uint u0)
(define-data-var total-distributions uint u0)
(define-data-var platform-fee-rate uint u5) ;; 5% platform fee

;; Data Maps
(define-map investments
  { investment-id: uint }
  {
    project-id: uint,
    investor: principal,
    amount-invested: uint,
    investment-date: uint,
    ownership-percentage: uint,
    expected-return-rate: uint,
    total-returns-received: uint,
    status: uint,
    lock-period: uint,
    unlock-date: uint
  }
)

(define-map return-distributions
  { distribution-id: uint }
  {
    project-id: uint,
    distribution-type: uint,
    total-amount: uint,
    per-share-amount: uint,
    distribution-date: uint,
    payment-deadline: uint,
    total-shares: uint,
    distributed-amount: uint,
    status: uint,
    created-by: principal
  }
)

(define-map investor-payments
  { distribution-id: uint, investor: principal }
  {
    investment-id: uint,
    share-count: uint,
    payment-amount: uint,
    payment-date: (optional uint),
    tax-withholding: uint,
    net-payment: uint,
    status: uint
  }
)

(define-map cash-flows
  { project-id: uint, period: uint }
  {
    revenue: uint,
    operating-expenses: uint,
    debt-payments: uint,
    tax-payments: uint,
    net-cash-flow: uint,
    investor-share: uint,
    reinvestment-share: uint,
    recorded-by: principal,
    timestamp: uint
  }
)

(define-map investor-reports
  { report-id: uint }
  {
    investor: principal,
    reporting-period: uint,
    total-investments: uint,
    total-returns: uint,
    current-value: uint,
    ytd-returns: uint,
    roi-percentage: uint,
    projected-returns: uint,
    generated-at: uint
  }
)

(define-map profit-sharing
  { project-id: uint }
  {
    total-profit: uint,
    investor-percentage: uint,
    management-percentage: uint,
    reinvestment-percentage: uint,
    platform-fee: uint,
    last-distribution: uint,
    next-distribution: uint,
    distribution-frequency: uint
  }
)

;; Private Functions
(define-private (is-authorized (project-id uint))
  (or (is-eq tx-sender CONTRACT_OWNER) (is-project-developer project-id tx-sender))
)

(define-private (is-project-developer (project-id uint) (caller principal))
  ;; Simplified - would check against project tracker contract
  true
)

(define-private (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-rate)) u100)
)

(define-private (calculate-ownership-percentage (investment uint) (total-funding uint))
  (if (> total-funding u0)
    (/ (* investment u10000) total-funding) ;; Using 10000 for 2 decimal precision
    u0
  )
)

;; Public Functions

;; Create investment record
(define-public (create-investment
  (project-id uint)
  (amount-invested uint)
  (expected-return-rate uint)
  (lock-period uint)
)
  (let ((investment-id (var-get next-investment-id)))
    (asserts! (> amount-invested u0) ERR_INVALID_AMOUNT)
    (asserts! (> lock-period u0) ERR_INVALID_PARAMETERS)
    
    (map-set investments
      { investment-id: investment-id }
      {
        project-id: project-id,
        investor: tx-sender,
        amount-invested: amount-invested,
        investment-date: stacks-block-height,
        ownership-percentage: u0, ;; Will be calculated later
        expected-return-rate: expected-return-rate,
        total-returns-received: u0,
        status: STATUS_ACTIVE,
        lock-period: lock-period,
        unlock-date: (+ stacks-block-height lock-period)
      }
    )
    
    (var-set next-investment-id (+ investment-id u1))
    (var-set total-investments (+ (var-get total-investments) u1))
    
    (ok investment-id)
  )
)

;; Create return distribution
(define-public (create-distribution
  (project-id uint)
  (distribution-type uint)
  (total-amount uint)
  (total-shares uint)
  (payment-deadline uint)
)
  (let ((distribution-id (var-get next-distribution-id))
        (per-share (if (> total-shares u0) (/ total-amount total-shares) u0)))
    
    (asserts! (is-authorized project-id) ERR_NOT_AUTHORIZED)
    (asserts! (> total-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (and (>= distribution-type u1) (<= distribution-type u3)) ERR_INVALID_PARAMETERS)
    (asserts! (> payment-deadline stacks-block-height) ERR_INVALID_PARAMETERS)
    
    (map-set return-distributions
      { distribution-id: distribution-id }
      {
        project-id: project-id,
        distribution-type: distribution-type,
        total-amount: total-amount,
        per-share-amount: per-share,
        distribution-date: stacks-block-height,
        payment-deadline: payment-deadline,
        total-shares: total-shares,
        distributed-amount: u0,
        status: STATUS_ACTIVE,
        created-by: tx-sender
      }
    )
    
    (var-set next-distribution-id (+ distribution-id u1))
    
    (ok distribution-id)
  )
)

;; Process investor payment
(define-public (process-payment
  (distribution-id uint)
  (investment-id uint)
  (share-count uint)
  (tax-withholding uint)
)
  (let ((distribution (unwrap! (map-get? return-distributions { distribution-id: distribution-id }) ERR_INVESTMENT_NOT_FOUND))
        (investment (unwrap! (map-get? investments { investment-id: investment-id }) ERR_INVESTMENT_NOT_FOUND))
        (gross-payment (* share-count (get per-share-amount distribution)))
        (net-payment (if (> gross-payment tax-withholding) (- gross-payment tax-withholding) u0)))
    
    (asserts! (is-authorized (get project-id distribution)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get project-id distribution) (get project-id investment)) ERR_INVALID_PARAMETERS)
    (asserts! (> share-count u0) ERR_INVALID_PARAMETERS)
    
    (map-set investor-payments
      { distribution-id: distribution-id, investor: (get investor investment) }
      {
        investment-id: investment-id,
        share-count: share-count,
        payment-amount: gross-payment,
        payment-date: (some stacks-block-height),
        tax-withholding: tax-withholding,
        net-payment: net-payment,
        status: STATUS_DISTRIBUTED
      }
    )
    
    ;; Update investment record
    (map-set investments
      { investment-id: investment-id }
      (merge investment {
        total-returns-received: (+ (get total-returns-received investment) net-payment)
      })
    )
    
    ;; Update distribution record
    (map-set return-distributions
      { distribution-id: distribution-id }
      (merge distribution {
        distributed-amount: (+ (get distributed-amount distribution) gross-payment)
      })
    )
    
    (ok net-payment)
  )
)

;; Record cash flow
(define-public (record-cash-flow
  (project-id uint)
  (period uint)
  (revenue uint)
  (operating-expenses uint)
  (debt-payments uint)
  (tax-payments uint)
)
  (let ((net-cash-flow (if (> revenue (+ operating-expenses debt-payments tax-payments))
                         (- revenue (+ operating-expenses debt-payments tax-payments)) u0))
        (investor-share (/ (* net-cash-flow u80) u100)) ;; 80% to investors
        (reinvestment-share (/ (* net-cash-flow u20) u100))) ;; 20% reinvestment
    
    (asserts! (is-authorized project-id) ERR_NOT_AUTHORIZED)
    
    (map-set cash-flows
      { project-id: project-id, period: period }
      {
        revenue: revenue,
        operating-expenses: operating-expenses,
        debt-payments: debt-payments,
        tax-payments: tax-payments,
        net-cash-flow: net-cash-flow,
        investor-share: investor-share,
        reinvestment-share: reinvestment-share,
        recorded-by: tx-sender,
        timestamp: stacks-block-height
      }
    )
    
    (ok net-cash-flow)
  )
)

;; Generate investor report
(define-public (generate-investor-report
  (reporting-period uint)
  (investment-total uint)
  (returns-total uint)
  (current-value uint)
  (projected-returns uint)
)
  (let ((report-id stacks-block-height)
        (ytd-returns (if (> investment-total u0) (/ (* returns-total u365) reporting-period) u0))
        (roi-percentage (if (> investment-total u0) (/ (* returns-total u100) investment-total) u0)))
    
    (map-set investor-reports
      { report-id: report-id }
      {
        investor: tx-sender,
        reporting-period: reporting-period,
        total-investments: investment-total,
        total-returns: returns-total,
        current-value: current-value,
        ytd-returns: ytd-returns,
        roi-percentage: roi-percentage,
        projected-returns: projected-returns,
        generated-at: stacks-block-height
      }
    )
    
    (ok report-id)
  )
)


;; Update ownership percentages
(define-public (update-ownership-percentage
  (investment-id uint)
  (total-project-funding uint)
)
  (let ((investment (unwrap! (map-get? investments { investment-id: investment-id }) ERR_INVESTMENT_NOT_FOUND))
        (ownership-pct (calculate-ownership-percentage (get amount-invested investment) total-project-funding)))
    
    (asserts! (is-authorized (get project-id investment)) ERR_NOT_AUTHORIZED)
    
    (map-set investments
      { investment-id: investment-id }
      (merge investment { ownership-percentage: ownership-pct })
    )
    
    (ok ownership-pct)
  )
)

;; Complete distribution
(define-public (complete-distribution (distribution-id uint))
  (let ((distribution (unwrap! (map-get? return-distributions { distribution-id: distribution-id }) ERR_INVESTMENT_NOT_FOUND)))
    (asserts! (is-authorized (get project-id distribution)) ERR_NOT_AUTHORIZED)
    
    (map-set return-distributions
      { distribution-id: distribution-id }
      (merge distribution { status: STATUS_COMPLETED })
    )
    
    (var-set total-distributions (+ (var-get total-distributions) u1))
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-investment-info (investment-id uint))
  (map-get? investments { investment-id: investment-id })
)

(define-read-only (get-distribution-info (distribution-id uint))
  (map-get? return-distributions { distribution-id: distribution-id })
)

(define-read-only (get-payment-info (distribution-id uint) (investor principal))
  (map-get? investor-payments { distribution-id: distribution-id, investor: investor })
)

(define-read-only (get-cash-flow (project-id uint) (period uint))
  (map-get? cash-flows { project-id: project-id, period: period })
)

(define-read-only (get-investor-report (report-id uint))
  (map-get? investor-reports { report-id: report-id })
)

(define-read-only (get-profit-sharing (project-id uint))
  (map-get? profit-sharing { project-id: project-id })
)

(define-read-only (get-total-investments)
  (var-get total-investments)
)

(define-read-only (get-total-distributions)
  (var-get total-distributions)
)

(define-read-only (get-platform-fee-rate)
  (var-get platform-fee-rate)
)

