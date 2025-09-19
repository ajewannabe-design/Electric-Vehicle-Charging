;; Electric Vehicle Charging Station Registry Smart Contract
;; This contract manages EV charging station registration, availability tracking, and quality assurance

;; Constants for error handling
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-STATION-NOT-FOUND (err u101))
(define-constant ERR-STATION-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-LOCATION (err u103))
(define-constant ERR-INVALID-PRICING (err u104))
(define-constant ERR-STATION-OFFLINE (err u105))
(define-constant ERR-INSUFFICIENT-RATING (err u106))
(define-constant ERR-MAINTENANCE-REQUIRED (err u107))
(define-constant ERR-RESERVATION-CONFLICT (err u108))
(define-constant ERR-INVALID-CAPACITY (err u109))

;; Data variables for contract management
(define-data-var contract-owner principal tx-sender)
(define-data-var total-stations uint u0)
(define-data-var maintenance-threshold uint u72) ;; 72 hours for maintenance alerts
(define-data-var min-rating-threshold uint u300) ;; Minimum rating (3.0 out of 5.0)

;; Data structures for charging station management
(define-map charging-stations
  { station-id: uint }
  {
    operator: principal,
    location-lat: int,
    location-lng: int,
    address: (string-ascii 256),
    connector-types: (list 10 (string-ascii 32)),
    power-capacity: uint, ;; in kilowatts
    pricing-per-kwh: uint, ;; in micro-STX per kWh
    availability-status: (string-ascii 16), ;; "available", "occupied", "offline", "maintenance"
    total-sessions: uint,
    total-energy-delivered: uint, ;; in kWh
    average-rating: uint, ;; out of 500 (5.00 * 100 for precision)
    rating-count: uint,
    last-maintenance: uint, ;; block height
    registration-block: uint,
    is-renewable-powered: bool,
    renewable-percentage: uint, ;; percentage of renewable energy
    certification-level: (string-ascii 32) ;; "basic", "certified", "premium"
  }
)

;; Station availability and reservation tracking
(define-map station-availability
  { station-id: uint, connector-index: uint }
  {
    is-available: bool,
    reserved-until: (optional uint), ;; block height
    reserved-by: (optional principal),
    last-used: uint, ;; block height
    usage-count: uint,
    maintenance-due: bool
  }
)

;; Station ratings and reviews
(define-map station-ratings
  { station-id: uint, reviewer: principal }
  {
    rating: uint, ;; 1-5 stars * 100 for precision
    review-text: (optional (string-utf8 512)),
    review-block: uint,
    verified-user: bool
  }
)

;; Maintenance records and scheduling
(define-map maintenance-records
  { station-id: uint, maintenance-id: uint }
  {
    maintenance-type: (string-ascii 64),
    scheduled-block: uint,
    completed-block: (optional uint),
    technician: principal,
    cost: uint,
    description: (string-utf8 256),
    status: (string-ascii 16) ;; "scheduled", "in-progress", "completed", "cancelled"
  }
)

;; Operator verification and reputation
(define-map operator-profiles
  { operator: principal }
  {
    company-name: (string-utf8 128),
    contact-info: (string-ascii 256),
    verification-status: (string-ascii 16), ;; "pending", "verified", "suspended"
    total-stations: uint,
    average-rating: uint,
    registration-block: uint,
    license-number: (string-ascii 64),
    insurance-valid: bool
  }
)

;; Energy usage and sustainability tracking
(define-map energy-statistics
  { station-id: uint, period: uint } ;; period is week number
  {
    total-energy-delivered: uint,
    renewable-energy-used: uint,
    carbon-offset: uint, ;; in grams of CO2
    peak-usage-hours: (list 24 uint),
    efficiency-rating: uint,
    grid-load-impact: int ;; positive or negative grid impact
  }
)

;; Station registration and management functions
(define-public (register-charging-station
    (location-lat int)
    (location-lng int)
    (address (string-ascii 256))
    (connector-types (list 10 (string-ascii 32)))
    (power-capacity uint)
    (pricing-per-kwh uint)
    (is-renewable-powered bool)
    (renewable-percentage uint)
  )
  (let (
    (station-id (+ (var-get total-stations) u1))
    (operator tx-sender)
  )
    ;; Validate input parameters
    (asserts! (and (> location-lat -9000000) (< location-lat 9000000)) ERR-INVALID-LOCATION)
    (asserts! (and (> location-lng -18000000) (< location-lng 18000000)) ERR-INVALID-LOCATION)
    (asserts! (> power-capacity u0) ERR-INVALID-CAPACITY)
    (asserts! (> pricing-per-kwh u0) ERR-INVALID-PRICING)
    (asserts! (<= renewable-percentage u100) ERR-INVALID-LOCATION)
    
    ;; Create station record
    (map-set charging-stations
      { station-id: station-id }
      {
        operator: operator,
        location-lat: location-lat,
        location-lng: location-lng,
        address: address,
        connector-types: connector-types,
        power-capacity: power-capacity,
        pricing-per-kwh: pricing-per-kwh,
        availability-status: "available",
        total-sessions: u0,
        total-energy-delivered: u0,
        average-rating: u500, ;; Start with 5.0 rating
        rating-count: u0,
        last-maintenance: stacks-block-height,
        registration-block: stacks-block-height,
        is-renewable-powered: is-renewable-powered,
        renewable-percentage: renewable-percentage,
        certification-level: "basic"
      }
    )
    
    ;; Initialize connector availability (inline to avoid recursion)
    (begin
      (map-set station-availability
        { station-id: station-id, connector-index: u0 }
        {
          is-available: true,
          reserved-until: none,
          reserved-by: none,
          last-used: stacks-block-height,
          usage-count: u0,
          maintenance-due: false
        }
      )
    )
    
    ;; Update total stations count
    (var-set total-stations station-id)
    
    ;; Update operator profile
    (update-operator-stations operator)
    
    (ok station-id)
  )
)

;; Update station availability and status
(define-public (update-station-status
    (station-id uint)
    (new-status (string-ascii 16))
  )
  (let (
    (station (unwrap! (map-get? charging-stations { station-id: station-id }) ERR-STATION-NOT-FOUND))
  )
    ;; Only station operator can update status
    (asserts! (is-eq tx-sender (get operator station)) ERR-UNAUTHORIZED)
    
    ;; Update station status
    (map-set charging-stations
      { station-id: station-id }
      (merge station { availability-status: new-status })
    )
    (ok true)
  )
)

;; Rate and review a charging station
(define-public (rate-charging-station
    (station-id uint)
    (rating uint)
    (review-text (optional (string-utf8 512)))
  )
  (let (
    (station (unwrap! (map-get? charging-stations { station-id: station-id }) ERR-STATION-NOT-FOUND))
    (current-rating (get average-rating station))
    (rating-count (get rating-count station))
  )
    ;; Validate rating (1-5 stars * 100)
    (asserts! (and (>= rating u100) (<= rating u500)) ERR-INSUFFICIENT-RATING)
    
    ;; Store individual rating
    (map-set station-ratings
      { station-id: station-id, reviewer: tx-sender }
      {
        rating: rating,
        review-text: review-text,
        review-block: stacks-block-height,
        verified-user: true
      }
    )
    
    ;; Calculate new average rating
    (let (
      (new-rating-count (+ rating-count u1))
      (new-average (/ (+ (* current-rating rating-count) rating) new-rating-count))
    )
      ;; Update station with new rating
      (map-set charging-stations
        { station-id: station-id }
        (merge station {
          average-rating: new-average,
          rating-count: new-rating-count
        })
      )
    )
    (ok true)
  )
)

;; Schedule maintenance for a charging station
(define-public (schedule-maintenance
    (station-id uint)
    (maintenance-type (string-ascii 64))
    (scheduled-block uint)
    (description (string-utf8 256))
    (estimated-cost uint)
  )
  (let (
    (station (unwrap! (map-get? charging-stations { station-id: station-id }) ERR-STATION-NOT-FOUND))
    (maintenance-id (+ (get total-sessions station) u1))
  )
    ;; Only station operator can schedule maintenance
    (asserts! (is-eq tx-sender (get operator station)) ERR-UNAUTHORIZED)
    
    ;; Create maintenance record
    (map-set maintenance-records
      { station-id: station-id, maintenance-id: maintenance-id }
      {
        maintenance-type: maintenance-type,
        scheduled-block: scheduled-block,
        completed-block: none,
        technician: tx-sender,
        cost: estimated-cost,
        description: description,
        status: "scheduled"
      }
    )
    
    ;; Update station status if maintenance is due soon
    (if (< (- scheduled-block stacks-block-height) (var-get maintenance-threshold))
      (begin
        (map-set charging-stations
          { station-id: station-id }
          (merge station { availability-status: "maintenance" })
        )
        (ok maintenance-id)
      )
      (ok maintenance-id)
    )
  )
)

;; Private helper functions (moved before usage)
(define-private (calculate-efficiency-rating (energy-delivered uint) (session-duration uint))
  (if (> session-duration u0)
    (let ((rating (/ (* energy-delivered u100) session-duration)))
      (if (< rating u100) rating u100))
    u100
  )
)

(define-private (calculate-grid-impact (energy-delivered uint) (renewable-energy uint))
  (let (
    (grid-energy (- energy-delivered renewable-energy))
  )
    (if (> renewable-energy grid-energy)
      (to-int renewable-energy) ;; Positive impact
      (- (to-int grid-energy))   ;; Negative impact
    )
  )
)

;; Record energy usage and sustainability metrics
(define-public (record-energy-usage
    (station-id uint)
    (energy-delivered uint)
    (renewable-energy uint)
    (session-duration uint)
  )
  (let (
    (station (unwrap! (map-get? charging-stations { station-id: station-id }) ERR-STATION-NOT-FOUND))
    (week-period (/ stacks-block-height u1008)) ;; Approximate week calculation
  )
    ;; Only station operator can record usage
    (asserts! (is-eq tx-sender (get operator station)) ERR-UNAUTHORIZED)
    (asserts! (>= renewable-energy u0) ERR-INVALID-CAPACITY)
    (asserts! (<= renewable-energy energy-delivered) ERR-INVALID-CAPACITY)
    
    ;; Update station totals
    (map-set charging-stations
      { station-id: station-id }
      (merge station {
        total-sessions: (+ (get total-sessions station) u1),
        total-energy-delivered: (+ (get total-energy-delivered station) energy-delivered)
      })
    )
    
    ;; Update weekly energy statistics
    (let (
      (current-stats (default-to
        {
          total-energy-delivered: u0,
          renewable-energy-used: u0,
          carbon-offset: u0,
          peak-usage-hours: (list),
          efficiency-rating: u100,
          grid-load-impact: 0
        }
        (map-get? energy-statistics { station-id: station-id, period: week-period })
      ))
    )
      (map-set energy-statistics
        { station-id: station-id, period: week-period }
        {
          total-energy-delivered: (+ (get total-energy-delivered current-stats) energy-delivered),
          renewable-energy-used: (+ (get renewable-energy-used current-stats) renewable-energy),
          carbon-offset: (+ (get carbon-offset current-stats) (* renewable-energy u500)), ;; 500g CO2/kWh offset
          peak-usage-hours: (get peak-usage-hours current-stats),
          efficiency-rating: (calculate-efficiency-rating energy-delivered session-duration),
          grid-load-impact: (calculate-grid-impact energy-delivered renewable-energy)
        }
      )
    )
    (ok true)
  )
)

;; Read-only functions for querying station data
(define-read-only (get-station-details (station-id uint))
  (map-get? charging-stations { station-id: station-id })
)

(define-read-only (get-station-availability (station-id uint) (connector-index uint))
  (map-get? station-availability { station-id: station-id, connector-index: connector-index })
)

(define-read-only (get-station-rating (station-id uint) (reviewer principal))
  (map-get? station-ratings { station-id: station-id, reviewer: reviewer })
)

(define-read-only (get-maintenance-record (station-id uint) (maintenance-id uint))
  (map-get? maintenance-records { station-id: station-id, maintenance-id: maintenance-id })
)

(define-read-only (get-operator-profile (operator principal))
  (map-get? operator-profiles { operator: operator })
)

(define-read-only (get-energy-statistics (station-id uint) (period uint))
  (map-get? energy-statistics { station-id: station-id, period: period })
)

(define-read-only (get-total-stations)
  (var-get total-stations)
)

(define-read-only (is-station-available (station-id uint))
  (match (map-get? charging-stations { station-id: station-id })
    station (is-eq (get availability-status station) "available")
    false
  )
)

;; Private helper functions
(define-private (update-operator-stations (operator principal))
  (let (
    (current-profile (default-to
      {
        company-name: u"",
        contact-info: "",
        verification-status: "pending",
        total-stations: u0,
        average-rating: u500,
        registration-block: stacks-block-height,
        license-number: "",
        insurance-valid: false
      }
      (map-get? operator-profiles { operator: operator })
    ))
  )
    (map-set operator-profiles
      { operator: operator }
      (merge current-profile {
        total-stations: (+ (get total-stations current-profile) u1)
      })
    )
  )
)
