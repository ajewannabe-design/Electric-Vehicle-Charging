;; Dynamic Pricing Engine for Electric Vehicle Charging Network
;; This contract manages intelligent pricing based on demand, renewable energy availability, and grid load

;; Constants for error handling and calculations
(define-constant ERR-UNAUTHORIZED (err u200))
(define-constant ERR-INVALID-STATION (err u201))
(define-constant ERR-INVALID-PRICING-DATA (err u202))
(define-constant ERR-INSUFFICIENT-BALANCE (err u203))
(define-constant ERR-PRICING-UPDATE-FAILED (err u204))
(define-constant ERR-INVALID-TIME-PERIOD (err u205))
(define-constant ERR-GRID-OVERLOAD (err u206))
(define-constant ERR-RENEWABLE-UNAVAILABLE (err u207))
(define-constant ERR-DEMAND-THRESHOLD-EXCEEDED (err u208))
(define-constant ERR-INVALID-ENERGY-SOURCE (err u209))

;; Pricing calculation constants
(define-constant BASE-PRICE-PER-KWH u50000) ;; 0.05 STX per kWh in micro-STX
(define-constant PEAK-MULTIPLIER u200) ;; 2.0x multiplier during peak hours
(define-constant OFF-PEAK-MULTIPLIER u75) ;; 0.75x multiplier during off-peak hours
(define-constant RENEWABLE-DISCOUNT u80) ;; 20% discount for renewable energy
(define-constant GRID-STRESS-MULTIPLIER u300) ;; 3.0x multiplier during grid stress
(define-constant HIGH-DEMAND-MULTIPLIER u150) ;; 1.5x multiplier for high demand
(define-constant MAX-PRICE-CAP u500000) ;; Maximum price cap of 0.5 STX per kWh
(define-constant MIN-PRICE-FLOOR u10000) ;; Minimum price floor of 0.01 STX per kWh

;; Time period definitions (in blocks)
(define-constant PEAK-HOURS-START u360) ;; 6 AM (assuming 1 block = 1 minute)
(define-constant PEAK-HOURS-END u1200) ;; 8 PM
(define-constant PRICING-UPDATE-INTERVAL u60) ;; Update pricing every hour
(define-constant DEMAND-CALCULATION-WINDOW u1440) ;; 24 hours for demand calculation

;; Data variables for pricing engine management
(define-data-var contract-owner principal tx-sender)
(define-data-var global-base-price uint BASE-PRICE-PER-KWH)
(define-data-var renewable-energy-available uint u75) ;; Percentage of renewable energy available
(define-data-var grid-load-factor uint u100) ;; Current grid load as percentage of capacity
(define-data-var peak-demand-threshold uint u80) ;; Peak demand threshold percentage
(define-data-var last-pricing-update uint u0) ;; Block height of last pricing update
(define-data-var total-energy-transactions uint u0)
(define-data-var carbon-credit-rate uint u1000) ;; Carbon credits per kWh of renewable energy

;; Station-specific pricing data
(define-map station-pricing
  { station-id: uint }
  {
    current-price-per-kwh: uint,
    base-price: uint,
    demand-multiplier: uint, ;; Current demand-based multiplier
    renewable-multiplier: uint, ;; Renewable energy discount multiplier
    grid-load-multiplier: uint, ;; Grid load adjustment multiplier
    time-of-use-multiplier: uint, ;; Time-based pricing multiplier
    last-price-update: uint, ;; Block height of last price update
    pricing-strategy: (string-ascii 32), ;; "dynamic", "fixed", "competitive"
    competitor-price-reference: uint, ;; Reference price from competitors
    profit-margin: uint ;; Desired profit margin percentage
  }
)

;; Demand tracking and analytics
(define-map demand-analytics
  { station-id: uint, time-period: uint } ;; time-period is hour of day (0-23)
  {
    total-sessions: uint,
    total-energy-consumed: uint,
    average-session-duration: uint,
    peak-concurrent-sessions: uint,
    demand-score: uint, ;; Calculated demand intensity (0-100)
    queue-wait-time: uint, ;; Average waiting time in minutes
    user-satisfaction-score: uint ;; User satisfaction based on wait times and pricing
  }
)

;; Grid and renewable energy data
(define-map energy-source-data
  { region-id: uint, time-slot: uint } ;; time-slot is 15-minute intervals
  {
    renewable-percentage: uint,
    grid-load-percentage: uint,
    carbon-intensity: uint, ;; grams CO2 per kWh
    wholesale-energy-price: uint, ;; Cost of energy from grid
    renewable-energy-price: uint, ;; Cost of renewable energy
    grid-stability-score: uint, ;; Grid stability indicator (0-100)
    energy-forecast-accuracy: uint ;; Accuracy of energy availability forecasts
  }
)

;; Historical pricing and market data
(define-map pricing-history
  { station-id: uint, timestamp: uint }
  {
    price-per-kwh: uint,
    demand-level: uint,
    renewable-percentage: uint,
    grid-load: uint,
    sessions-count: uint,
    revenue-generated: uint,
    customer-satisfaction: uint
  }
)

;; Competitive pricing intelligence
(define-map market-pricing
  { region-id: uint, competitor-id: uint }
  {
    competitor-name: (string-ascii 64),
    average-price: uint,
    pricing-model: (string-ascii 32),
    service-quality-score: uint,
    market-share: uint, ;; Percentage of market share
    last-updated: uint,
    pricing-trend: (string-ascii 16) ;; "increasing", "decreasing", "stable"
  }
)

;; Carbon credit and sustainability tracking
(define-map carbon-credits
  { station-id: uint, period: uint } ;; period is month number
  {
    renewable-kwh-delivered: uint,
    carbon-credits-earned: uint,
    carbon-offset-value: uint, ;; Value in micro-STX
    sustainability-bonus: uint, ;; Additional pricing bonus for green energy
    environmental-impact-score: uint, ;; Overall environmental benefit score
    green-certification-level: (string-ascii 16) ;; "bronze", "silver", "gold", "platinum"
  }
)

;; Primary pricing calculation function
(define-public (calculate-dynamic-pricing
    (station-id uint)
    (energy-requested uint)
    (session-duration-estimate uint)
    (user-preference (string-ascii 32)) ;; "cost", "speed", "renewable"
  )
  (let (
    (current-hour (mod (/ stacks-block-height u60) u24))
    (current-demand (get-current-demand station-id))
    (renewable-availability (get-renewable-availability station-id))
    (grid-load (get-grid-load-factor station-id))
    (base-price (var-get global-base-price))
  )
    ;; Calculate time-of-use multiplier
    (let (
      (time-multiplier (calculate-time-multiplier current-hour))
      (demand-multiplier (calculate-demand-multiplier current-demand))
      (renewable-multiplier (calculate-renewable-multiplier renewable-availability))
      (grid-multiplier (calculate-grid-multiplier grid-load))
      (user-preference-multiplier (calculate-preference-multiplier user-preference))
    )
      ;; Combine all multipliers to get final price
      (let (
        (raw-price (* base-price (/ (* (* (* time-multiplier demand-multiplier) renewable-multiplier) grid-multiplier) u10000)))
        (adjusted-price (* raw-price user-preference-multiplier))
        (final-price (enforce-price-bounds adjusted-price))
      )
        ;; Update pricing history and analytics
        (update-pricing-data station-id final-price current-demand renewable-availability grid-load)
        
        ;; Return calculated pricing with breakdown
        (ok {
          final-price-per-kwh: final-price,
          total-cost: (* final-price energy-requested),
          time-multiplier: time-multiplier,
          demand-multiplier: demand-multiplier,
          renewable-multiplier: renewable-multiplier,
          grid-multiplier: grid-multiplier,
          estimated-session-cost: (* final-price energy-requested),
          carbon-credits-earned: (if (> renewable-availability u50)
                                   (/ (* energy-requested (var-get carbon-credit-rate)) u100)
                                   u0),
          sustainability-bonus: (calculate-sustainability-bonus renewable-availability energy-requested)
        })
      )
    )
  )
)

;; Update real-time pricing for a station
(define-public (update-station-pricing
    (station-id uint)
    (new-base-price uint)
    (pricing-strategy (string-ascii 32))
  )
  (let (
    (current-pricing (default-to
      {
        current-price-per-kwh: (var-get global-base-price),
        base-price: (var-get global-base-price),
        demand-multiplier: u100,
        renewable-multiplier: u100,
        grid-load-multiplier: u100,
        time-of-use-multiplier: u100,
        last-price-update: stacks-block-height,
        pricing-strategy: "dynamic",
        competitor-price-reference: u0,
        profit-margin: u20
      }
      (map-get? station-pricing { station-id: station-id })
    ))
  )
    ;; Validate pricing parameters
    (asserts! (>= new-base-price MIN-PRICE-FLOOR) ERR-INVALID-PRICING-DATA)
    (asserts! (<= new-base-price MAX-PRICE-CAP) ERR-INVALID-PRICING-DATA)
    
    ;; Calculate new dynamic price based on current conditions
    (let (
      (current-demand (get-current-demand station-id))
      (renewable-availability (get-renewable-availability station-id))
      (grid-load (get-grid-load-factor station-id))
      (current-hour (mod (/ stacks-block-height u60) u24))
    )
      (let (
        (time-multiplier (calculate-time-multiplier current-hour))
        (demand-multiplier (calculate-demand-multiplier current-demand))
        (renewable-multiplier (calculate-renewable-multiplier renewable-availability))
        (grid-multiplier (calculate-grid-multiplier grid-load))
        (dynamic-price (* new-base-price (/ (* (* (* time-multiplier demand-multiplier) renewable-multiplier) grid-multiplier) u10000)))
        (final-price (enforce-price-bounds dynamic-price))
      )
        ;; Update station pricing record
        (map-set station-pricing
          { station-id: station-id }
          {
            current-price-per-kwh: final-price,
            base-price: new-base-price,
            demand-multiplier: demand-multiplier,
            renewable-multiplier: renewable-multiplier,
            grid-load-multiplier: grid-multiplier,
            time-of-use-multiplier: time-multiplier,
            last-price-update: stacks-block-height,
            pricing-strategy: pricing-strategy,
            competitor-price-reference: (get competitor-price-reference current-pricing),
            profit-margin: (get profit-margin current-pricing)
          }
        )
        
        ;; Record pricing history
        (record-pricing-history station-id final-price current-demand renewable-availability grid-load)
        
        (ok final-price)
      )
    )
  )
)

;; Process energy transaction with dynamic pricing
(define-public (process-energy-transaction
    (station-id uint)
    (energy-consumed uint)
    (payment-amount uint)
    (renewable-energy-used uint)
    (session-duration uint)
  )
  (let (
    (pricing-data (unwrap! (map-get? station-pricing { station-id: station-id }) ERR-INVALID-STATION))
    (calculated-cost (* (get current-price-per-kwh pricing-data) energy-consumed))
  )
    ;; Validate payment amount
    (asserts! (>= payment-amount calculated-cost) ERR-INSUFFICIENT-BALANCE)
    (asserts! (<= renewable-energy-used energy-consumed) ERR-INVALID-ENERGY-SOURCE)
    
    ;; Update demand analytics
    (update-demand-analytics station-id energy-consumed session-duration)
    
    ;; Calculate and award carbon credits for renewable energy usage
    (let (
      (carbon-credits-earned (if (> renewable-energy-used u0)
                              (/ (* renewable-energy-used (var-get carbon-credit-rate)) u100)
                              u0))
      (sustainability-bonus (calculate-sustainability-bonus 
                            (/ (* renewable-energy-used u100) energy-consumed) 
                            energy-consumed))
    )
      ;; Update carbon credit tracking
      (update-carbon-credits station-id renewable-energy-used carbon-credits-earned)
      
      ;; Update global transaction counter
      (var-set total-energy-transactions (+ (var-get total-energy-transactions) u1))
      
      ;; Calculate refund if overpaid
      (let (
        (refund-amount (- payment-amount calculated-cost))
      )
        (ok {
          transaction-cost: calculated-cost,
          refund-amount: refund-amount,
          carbon-credits-earned: carbon-credits-earned,
          sustainability-bonus: sustainability-bonus,
          energy-consumed: energy-consumed,
          renewable-percentage: (/ (* renewable-energy-used u100) energy-consumed),
          session-efficiency: (calculate-session-efficiency energy-consumed session-duration)
        })
      )
    )
  )
)

;; Update grid and renewable energy conditions
(define-public (update-energy-conditions
    (region-id uint)
    (renewable-percentage uint)
    (grid-load-percentage uint)
    (wholesale-price uint)
    (renewable-price uint)
    (carbon-intensity uint)
  )
  (let (
    (time-slot (/ stacks-block-height u15)) ;; 15-minute intervals
  )
    ;; Only authorized entities can update energy conditions
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (asserts! (<= renewable-percentage u100) ERR-INVALID-PRICING-DATA)
    (asserts! (<= grid-load-percentage u100) ERR-INVALID-PRICING-DATA)
    
    ;; Update energy source data
    (map-set energy-source-data
      { region-id: region-id, time-slot: time-slot }
      {
        renewable-percentage: renewable-percentage,
        grid-load-percentage: grid-load-percentage,
        carbon-intensity: carbon-intensity,
        wholesale-energy-price: wholesale-price,
        renewable-energy-price: renewable-price,
        grid-stability-score: (calculate-grid-stability grid-load-percentage),
        energy-forecast-accuracy: u85 ;; Default forecast accuracy
      }
    )
    
    ;; Update global variables
    (var-set renewable-energy-available renewable-percentage)
    (var-set grid-load-factor grid-load-percentage)
    
    (ok true)
  )
)

;; Read-only functions for pricing queries
(define-read-only (get-current-pricing (station-id uint))
  (map-get? station-pricing { station-id: station-id })
)

(define-read-only (get-demand-analytics (station-id uint) (time-period uint))
  (map-get? demand-analytics { station-id: station-id, time-period: time-period })
)

(define-read-only (get-energy-source-data (region-id uint) (time-slot uint))
  (map-get? energy-source-data { region-id: region-id, time-slot: time-slot })
)

(define-read-only (get-pricing-history (station-id uint) (timestamp uint))
  (map-get? pricing-history { station-id: station-id, timestamp: timestamp })
)

(define-read-only (get-carbon-credits (station-id uint) (period uint))
  (map-get? carbon-credits { station-id: station-id, period: period })
)

(define-read-only (get-market-pricing (region-id uint) (competitor-id uint))
  (map-get? market-pricing { region-id: region-id, competitor-id: competitor-id })
)

(define-read-only (get-global-pricing-stats)
  {
    base-price: (var-get global-base-price),
    renewable-availability: (var-get renewable-energy-available),
    grid-load-factor: (var-get grid-load-factor),
    total-transactions: (var-get total-energy-transactions),
    last-update: (var-get last-pricing-update)
  }
)

(define-read-only (estimate-session-cost
    (station-id uint)
    (energy-amount uint)
    (preferred-renewable-percentage uint)
  )
  (let (
    (current-pricing (default-to
      { current-price-per-kwh: (var-get global-base-price) }
      (map-get? station-pricing { station-id: station-id })
    ))
    (base-cost (* (get current-price-per-kwh current-pricing) energy-amount))
    (renewable-discount (if (>= preferred-renewable-percentage u50)
                         (/ (* base-cost RENEWABLE-DISCOUNT) u100)
                         u0))
  )
    {
      base-cost: base-cost,
      renewable-discount: renewable-discount,
      estimated-total: (- base-cost renewable-discount),
      carbon-credits-potential: (/ (* energy-amount preferred-renewable-percentage (var-get carbon-credit-rate)) u10000)
    }
  )
)

;; Private helper functions
(define-private (calculate-time-multiplier (hour uint))
  (if (and (>= hour u6) (< hour u20)) ;; Peak hours 6 AM to 8 PM
    PEAK-MULTIPLIER
    OFF-PEAK-MULTIPLIER
  )
)

(define-private (calculate-demand-multiplier (demand-score uint))
  (if (> demand-score u80)
    HIGH-DEMAND-MULTIPLIER
    u100
  )
)

(define-private (calculate-renewable-multiplier (renewable-percentage uint))
  (if (> renewable-percentage u50)
    RENEWABLE-DISCOUNT
    u100
  )
)

(define-private (calculate-grid-multiplier (grid-load uint))
  (if (> grid-load u90)
    GRID-STRESS-MULTIPLIER
    u100
  )
)

(define-private (calculate-preference-multiplier (preference (string-ascii 32)))
  (if (is-eq preference "speed")
    u120 ;; 20% premium for fast charging
    (if (is-eq preference "renewable")
      u90  ;; 10% discount for renewable preference
      u100 ;; Standard pricing for cost preference
    )
  )
)

(define-private (enforce-price-bounds (price uint))
  (let ((floor-adjusted (if (< price MIN-PRICE-FLOOR) MIN-PRICE-FLOOR price)))
    (if (> floor-adjusted MAX-PRICE-CAP) MAX-PRICE-CAP floor-adjusted)
  )
)

(define-private (get-current-demand (station-id uint))
  (let (
    (current-hour (mod (/ stacks-block-height u60) u24))
    (demand-data (map-get? demand-analytics { station-id: station-id, time-period: current-hour }))
  )
    (match demand-data
      data (get demand-score data)
      u50 ;; Default medium demand
    )
  )
)

(define-private (get-renewable-availability (station-id uint))
  (var-get renewable-energy-available)
)

(define-private (get-grid-load-factor (station-id uint))
  (var-get grid-load-factor)
)

(define-private (calculate-sustainability-bonus (renewable-percentage uint) (energy-amount uint))
  (/ (* energy-amount renewable-percentage u1000) u10000) ;; Bonus in micro-STX
)

(define-private (calculate-session-efficiency (energy-consumed uint) (session-duration uint))
  (if (> session-duration u0)
    (/ (* energy-consumed u100) session-duration) ;; kWh per unit time
    u0
  )
)

(define-private (calculate-grid-stability (grid-load uint))
  (- u100 (if (> grid-load u100) u100 grid-load)) ;; Inverse relationship
)

(define-private (update-pricing-data
    (station-id uint)
    (price uint)
    (demand uint)
    (renewable-pct uint)
    (grid-load uint)
  )
  (begin
    (map-set pricing-history
      { station-id: station-id, timestamp: stacks-block-height }
      {
        price-per-kwh: price,
        demand-level: demand,
        renewable-percentage: renewable-pct,
        grid-load: grid-load,
        sessions-count: u1,
        revenue-generated: u0,
        customer-satisfaction: u85 ;; Default satisfaction score
      }
    )
    true
  )
)

(define-private (record-pricing-history
    (station-id uint)
    (price uint)
    (demand uint)
    (renewable-pct uint)
    (grid-load uint)
  )
  (map-set pricing-history
    { station-id: station-id, timestamp: stacks-block-height }
    {
      price-per-kwh: price,
      demand-level: demand,
      renewable-percentage: renewable-pct,
      grid-load: grid-load,
      sessions-count: u1,
      revenue-generated: u0,
      customer-satisfaction: u85
    }
  )
)

(define-private (update-demand-analytics
    (station-id uint)
    (energy-consumed uint)
    (session-duration uint)
  )
  (let (
    (current-hour (mod (/ stacks-block-height u60) u24))
    (current-analytics (default-to
      {
        total-sessions: u0,
        total-energy-consumed: u0,
        average-session-duration: u0,
        peak-concurrent-sessions: u1,
        demand-score: u50,
        queue-wait-time: u0,
        user-satisfaction-score: u85
      }
      (map-get? demand-analytics { station-id: station-id, time-period: current-hour })
    ))
  )
    (map-set demand-analytics
      { station-id: station-id, time-period: current-hour }
      {
        total-sessions: (+ (get total-sessions current-analytics) u1),
        total-energy-consumed: (+ (get total-energy-consumed current-analytics) energy-consumed),
        average-session-duration: (/ (+ (* (get average-session-duration current-analytics) (get total-sessions current-analytics)) session-duration)
                                   (+ (get total-sessions current-analytics) u1)),
        peak-concurrent-sessions: (get peak-concurrent-sessions current-analytics),
        demand-score: (calculate-demand-score (+ (get total-sessions current-analytics) u1) current-hour),
        queue-wait-time: (get queue-wait-time current-analytics),
        user-satisfaction-score: u85
      }
    )
  )
)

(define-private (update-carbon-credits
    (station-id uint)
    (renewable-energy uint)
    (credits-earned uint)
  )
  (let (
    (current-month (/ stacks-block-height u43200)) ;; Approximate month calculation
    (current-credits (default-to
      {
        renewable-kwh-delivered: u0,
        carbon-credits-earned: u0,
        carbon-offset-value: u0,
        sustainability-bonus: u0,
        environmental-impact-score: u50,
        green-certification-level: "bronze"
      }
      (map-get? carbon-credits { station-id: station-id, period: current-month })
    ))
  )
    (map-set carbon-credits
      { station-id: station-id, period: current-month }
      {
        renewable-kwh-delivered: (+ (get renewable-kwh-delivered current-credits) renewable-energy),
        carbon-credits-earned: (+ (get carbon-credits-earned current-credits) credits-earned),
        carbon-offset-value: (+ (get carbon-offset-value current-credits) (* credits-earned u100)),
        sustainability-bonus: (+ (get sustainability-bonus current-credits) (/ (* renewable-energy u50) u100)),
        environmental-impact-score: (calculate-environmental-impact renewable-energy),
        green-certification-level: (determine-green-certification (+ (get renewable-kwh-delivered current-credits) renewable-energy))
      }
    )
  )
)

(define-private (calculate-demand-score (session-count uint) (hour uint))
  (let ((score (+ (* session-count u10) (if (and (>= hour u6) (< hour u20)) u20 u0))))
    (if (> score u100) u100 score)
  )
)

(define-private (calculate-environmental-impact (renewable-energy uint))
  (let ((impact (+ u50 (/ (* renewable-energy u50) u100))))
    (if (> impact u100) u100 impact)
  )
)

(define-private (determine-green-certification (total-renewable-kwh uint))
  (if (> total-renewable-kwh u10000)
    "platinum"
    (if (> total-renewable-kwh u5000)
      "gold"
      (if (> total-renewable-kwh u1000)
        "silver"
        "bronze"
      )
    )
  )
)
