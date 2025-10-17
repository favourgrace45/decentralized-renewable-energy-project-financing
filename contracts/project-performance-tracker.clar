;; Project Performance Tracker Smart Contract
;; Track renewable energy project performance, generation metrics, financial returns, and investor transparency

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u401))
(define-constant ERR_PROJECT_NOT_FOUND (err u404))
(define-constant ERR_INVALID_STATUS (err u400))
(define-constant ERR_ALREADY_EXISTS (err u409))
(define-constant ERR_INSUFFICIENT_FUNDS (err u422))
(define-constant ERR_INVALID_PARAMETERS (err u410))

;; Project status constants
(define-constant STATUS_PROPOSED u1)
(define-constant STATUS_FUNDED u2)
(define-constant STATUS_CONSTRUCTION u3)
(define-constant STATUS_OPERATIONAL u4)
(define-constant STATUS_COMPLETED u5)

;; Project types
(define-constant TYPE_SOLAR u1)
(define-constant TYPE_WIND u2)
(define-constant TYPE_HYDRO u3)
(define-constant TYPE_GEOTHERMAL u4)
(define-constant TYPE_BIOMASS u5)

;; Data Variables
(define-data-var next-project-id uint u1)
(define-data-var next-metric-id uint u1)
(define-data-var total-projects uint u0)
(define-data-var total-capacity uint u0) ;; in MW
(define-data-var total-generation uint u0) ;; in MWh

;; Data Maps
(define-map renewable-projects
  { project-id: uint }
  {
    name: (string-ascii 100),
    project-type: uint,
    location: (string-ascii 100),
    capacity: uint, ;; in MW
    developer: principal,
    funding-target: uint,
    funding-raised: uint,
    construction-start: (optional uint),
    operational-date: (optional uint),
    status: uint,
    created-at: uint
  }
)

(define-map performance-metrics
  { project-id: uint, period: uint }
  {
    energy-generated: uint, ;; in MWh
    capacity-factor: uint, ;; percentage
    uptime: uint, ;; percentage
    revenue: uint,
    operating-costs: uint,
    net-profit: uint,
    recorded-by: principal,
    timestamp: uint
  }
)

(define-map financial-returns
  { project-id: uint, return-period: uint }
  {
    gross-revenue: uint,
    operating-expenses: uint,
    debt-service: uint,
    net-cash-flow: uint,
    investor-distribution: uint,
    reinvestment: uint,
    roi-percentage: uint,
    calculated-at: uint
  }
)

(define-map project-investments
  { project-id: uint, investor: principal }
  {
    investment-amount: uint,
    investment-date: uint,
    ownership-percentage: uint,
    returns-received: uint,
    status: uint ;; 1=Active, 2=Exited
  }
)

(define-map performance-guarantees
  { project-id: uint }
  {
    guaranteed-capacity-factor: uint,
    guaranteed-uptime: uint,
    penalty-rate: uint,
    guarantee-period: uint,
    current-performance: uint,
    penalties-applied: uint,
    verified: bool
  }
)

(define-map environmental-impact
  { project-id: uint, impact-id: uint }
  {
    co2-avoided: uint, ;; tons per year
    renewable-certificates: uint,
    environmental-credits: uint,
    sustainability-score: uint,
    certification-body: (string-ascii 100),
    verified-at: uint
  }
)

;; Private Functions
(define-private (is-authorized (project-id uint))
  (let ((project (unwrap! (map-get? renewable-projects { project-id: project-id }) false)))
    (or (is-eq tx-sender CONTRACT_OWNER) (is-eq tx-sender (get developer project)))
  )
)

(define-private (calculate-capacity-factor (generated uint) (capacity uint) (hours uint))
  (if (and (> capacity u0) (> hours u0))
    (/ (* generated u100) (* capacity hours))
    u0
  )
)

(define-private (calculate-roi (net-profit uint) (investment uint))
  (if (> investment u0)
    (/ (* net-profit u100) investment)
    u0
  )
)

;; Public Functions

;; Register new renewable energy project
(define-public (register-project
  (name (string-ascii 100))
  (project-type uint)
  (location (string-ascii 100))
  (capacity uint)
  (funding-target uint)
)
  (let ((project-id (var-get next-project-id)))
    (asserts! (> (len name) u0) ERR_INVALID_PARAMETERS)
    (asserts! (and (>= project-type u1) (<= project-type u5)) ERR_INVALID_PARAMETERS)
    (asserts! (> capacity u0) ERR_INVALID_PARAMETERS)
    (asserts! (> funding-target u0) ERR_INSUFFICIENT_FUNDS)
    
    (map-set renewable-projects
      { project-id: project-id }
      {
        name: name,
        project-type: project-type,
        location: location,
        capacity: capacity,
        developer: tx-sender,
        funding-target: funding-target,
        funding-raised: u0,
        construction-start: none,
        operational-date: none,
        status: STATUS_PROPOSED,
        created-at: stacks-block-height
      }
    )
    
    (var-set next-project-id (+ project-id u1))
    (var-set total-projects (+ (var-get total-projects) u1))
    (var-set total-capacity (+ (var-get total-capacity) capacity))
    
    (ok project-id)
  )
)

;; Update project status
(define-public (update-project-status (project-id uint) (new-status uint))
  (let ((project (unwrap! (map-get? renewable-projects { project-id: project-id }) ERR_PROJECT_NOT_FOUND)))
    (asserts! (is-authorized project-id) ERR_NOT_AUTHORIZED)
    (asserts! (and (>= new-status u1) (<= new-status u5)) ERR_INVALID_STATUS)
    
    (map-set renewable-projects
      { project-id: project-id }
      (merge project {
        status: new-status,
        construction-start: (if (is-eq new-status STATUS_CONSTRUCTION) (some stacks-block-height) (get construction-start project)),
        operational-date: (if (is-eq new-status STATUS_OPERATIONAL) (some stacks-block-height) (get operational-date project))
      })
    )
    
    (ok true)
  )
)

;; Record performance metrics
(define-public (record-performance
  (project-id uint)
  (period uint)
  (energy-generated uint)
  (uptime uint)
  (revenue uint)
  (operating-costs uint)
)
  (let ((project (unwrap! (map-get? renewable-projects { project-id: project-id }) ERR_PROJECT_NOT_FOUND))
        (capacity-factor (calculate-capacity-factor energy-generated (get capacity project) u720)) ;; 30 days * 24 hours
        (net-profit (if (> revenue operating-costs) (- revenue operating-costs) u0)))
    
    (asserts! (is-authorized project-id) ERR_NOT_AUTHORIZED)
    (asserts! (and (>= uptime u0) (<= uptime u100)) ERR_INVALID_PARAMETERS)
    
    (map-set performance-metrics
      { project-id: project-id, period: period }
      {
        energy-generated: energy-generated,
        capacity-factor: capacity-factor,
        uptime: uptime,
        revenue: revenue,
        operating-costs: operating-costs,
        net-profit: net-profit,
        recorded-by: tx-sender,
        timestamp: stacks-block-height
      }
    )
    
    (var-set total-generation (+ (var-get total-generation) energy-generated))
    
    (ok true)
  )
)

;; Calculate financial returns
(define-public (calculate-returns
  (project-id uint)
  (return-period uint)
  (gross-revenue uint)
  (operating-expenses uint)
  (debt-service uint)
)
  (let ((net-cash-flow (if (> gross-revenue (+ operating-expenses debt-service)) 
                         (- gross-revenue (+ operating-expenses debt-service)) u0))
        (project (unwrap! (map-get? renewable-projects { project-id: project-id }) ERR_PROJECT_NOT_FOUND))
        (investor-distribution (/ (* net-cash-flow u80) u100)) ;; 80% to investors
        (reinvestment (/ (* net-cash-flow u20) u100)) ;; 20% reinvestment
        (roi (calculate-roi net-cash-flow (get funding-raised project))))
    
    (asserts! (is-authorized project-id) ERR_NOT_AUTHORIZED)
    
    (map-set financial-returns
      { project-id: project-id, return-period: return-period }
      {
        gross-revenue: gross-revenue,
        operating-expenses: operating-expenses,
        debt-service: debt-service,
        net-cash-flow: net-cash-flow,
        investor-distribution: investor-distribution,
        reinvestment: reinvestment,
        roi-percentage: roi,
        calculated-at: stacks-block-height
      }
    )
    
    (ok roi)
  )
)

;; Set performance guarantees
(define-public (set-performance-guarantee
  (project-id uint)
  (guaranteed-capacity-factor uint)
  (guaranteed-uptime uint)
  (penalty-rate uint)
  (guarantee-period uint)
)
  (let ((project (unwrap! (map-get? renewable-projects { project-id: project-id }) ERR_PROJECT_NOT_FOUND)))
    (asserts! (is-authorized project-id) ERR_NOT_AUTHORIZED)
    (asserts! (and (<= guaranteed-capacity-factor u100) (<= guaranteed-uptime u100)) ERR_INVALID_PARAMETERS)
    
    (map-set performance-guarantees
      { project-id: project-id }
      {
        guaranteed-capacity-factor: guaranteed-capacity-factor,
        guaranteed-uptime: guaranteed-uptime,
        penalty-rate: penalty-rate,
        guarantee-period: guarantee-period,
        current-performance: u0,
        penalties-applied: u0,
        verified: false
      }
    )
    
    (ok true)
  )
)

;; Track environmental impact
(define-public (track-environmental-impact
  (project-id uint)
  (co2-avoided uint)
  (renewable-certificates uint)
  (sustainability-score uint)
  (certification-body (string-ascii 100))
)
  (let ((impact-id (var-get next-metric-id)))
    (asserts! (is-authorized project-id) ERR_NOT_AUTHORIZED)
    (asserts! (and (>= sustainability-score u0) (<= sustainability-score u100)) ERR_INVALID_PARAMETERS)
    
    (map-set environmental-impact
      { project-id: project-id, impact-id: impact-id }
      {
        co2-avoided: co2-avoided,
        renewable-certificates: renewable-certificates,
        environmental-credits: u0,
        sustainability-score: sustainability-score,
        certification-body: certification-body,
        verified-at: stacks-block-height
      }
    )
    
    (var-set next-metric-id (+ impact-id u1))
    
    (ok impact-id)
  )
)

;; Verify performance guarantee
(define-public (verify-performance-guarantee (project-id uint) (actual-performance uint))
  (let ((guarantee (unwrap! (map-get? performance-guarantees { project-id: project-id }) ERR_PROJECT_NOT_FOUND)))
    (asserts! (is-authorized project-id) ERR_NOT_AUTHORIZED)
    
    (map-set performance-guarantees
      { project-id: project-id }
      (merge guarantee {
        current-performance: actual-performance,
        verified: true
      })
    )
    
    (ok (>= actual-performance (get guaranteed-capacity-factor guarantee)))
  )
)

;; Read-only functions
(define-read-only (get-project-info (project-id uint))
  (map-get? renewable-projects { project-id: project-id })
)

(define-read-only (get-performance-metrics (project-id uint) (period uint))
  (map-get? performance-metrics { project-id: project-id, period: period })
)

(define-read-only (get-financial-returns (project-id uint) (return-period uint))
  (map-get? financial-returns { project-id: project-id, return-period: return-period })
)

(define-read-only (get-investment-info (project-id uint) (investor principal))
  (map-get? project-investments { project-id: project-id, investor: investor })
)

(define-read-only (get-performance-guarantee (project-id uint))
  (map-get? performance-guarantees { project-id: project-id })
)

(define-read-only (get-environmental-impact (project-id uint) (impact-id uint))
  (map-get? environmental-impact { project-id: project-id, impact-id: impact-id })
)

(define-read-only (get-total-capacity)
  (var-get total-capacity)
)

(define-read-only (get-total-generation)
  (var-get total-generation)
)

(define-read-only (get-total-projects)
  (var-get total-projects)
)

