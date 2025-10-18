;; Transportation Network Optimization Smart Contract
;; Logistics design platform with network modeling, facility location,
;; route planning, and cost analysis

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NETWORK_NOT_FOUND (err u101))
(define-constant ERR_FACILITY_NOT_FOUND (err u102))
(define-constant ERR_ROUTE_NOT_FOUND (err u103))
(define-constant ERR_INVALID_INPUT (err u104))
(define-constant ERR_OPTIMIZATION_FAILED (err u105))

(define-data-var network-counter uint u0)
(define-data-var facility-counter uint u0)
(define-data-var route-counter uint u0)
(define-data-var analysis-counter uint u0)

(define-map transportation-networks
  { network-id: uint }
  {
    consultant: principal,
    network-name: (string-ascii 100),
    network-type: (string-ascii 50),
    coverage-area: (string-ascii 100),
    total-facilities: uint,
    total-routes: uint,
    creation-date: uint,
    optimization-status: (string-ascii 20)
  }
)

(define-map facility-locations
  { facility-id: uint }
  {
    network-id: uint,
    facility-type: (string-ascii 50),
    location-coordinates: (string-ascii 50),
    capacity: uint,
    operational-cost: uint,
    service-radius: uint,
    efficiency-score: uint
  }
)

(define-map route-planning
  { route-id: uint }
  {
    network-id: uint,
    origin-facility: uint,
    destination-facility: uint,
    distance: uint,
    transit-time: uint,
    transportation-cost: uint,
    route-priority: uint,
    optimization-score: uint
  }
)

(define-map cost-analysis
  { analysis-id: uint }
  {
    network-id: uint,
    analyst: principal,
    fixed-costs: uint,
    variable-costs: uint,
    total-operational-cost: uint,
    projected-savings: uint,
    roi-percentage: uint,
    analysis-date: uint
  }
)

(define-map network-modeling
  { network-id: uint }
  {
    modeling-algorithm: (string-ascii 50),
    demand-patterns: (string-ascii 100),
    capacity-constraints: uint,
    service-levels: uint,
    optimization-objectives: (string-ascii 100)
  }
)

(define-public (create-transportation-network (network-name (string-ascii 100)) (network-type (string-ascii 50)) (coverage-area (string-ascii 100)))
  (let ((network-id (+ (var-get network-counter) u1)))
    (asserts! (> (len network-name) u0) ERR_INVALID_INPUT)
    (asserts! (> (len network-type) u0) ERR_INVALID_INPUT)
    
    (map-set transportation-networks
      { network-id: network-id }
      {
        consultant: tx-sender,
        network-name: network-name,
        network-type: network-type,
        coverage-area: coverage-area,
        total-facilities: u0,
        total-routes: u0,
        creation-date: stacks-block-height,
        optimization-status: "designing"
      }
    )
    
    (var-set network-counter network-id)
    (ok network-id)
  )
)

(define-public (add-facility-location (network-id uint) (facility-type (string-ascii 50)) 
                                     (location-coordinates (string-ascii 50)) (capacity uint)
                                     (operational-cost uint) (service-radius uint))
  (let ((facility-id (+ (var-get facility-counter) u1))
        (network (unwrap! (map-get? transportation-networks { network-id: network-id })
                         ERR_NETWORK_NOT_FOUND)))
    (asserts! (is-eq (get consultant network) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> capacity u0) ERR_INVALID_INPUT)
    
    (map-set facility-locations
      { facility-id: facility-id }
      {
        network-id: network-id,
        facility-type: facility-type,
        location-coordinates: location-coordinates,
        capacity: capacity,
        operational-cost: operational-cost,
        service-radius: service-radius,
        efficiency-score: u0
      }
    )
    
    (map-set transportation-networks
      { network-id: network-id }
      (merge network {
        total-facilities: (+ (get total-facilities network) u1)
      })
    )
    
    (var-set facility-counter facility-id)
    (ok facility-id)
  )
)

(define-public (plan-route (network-id uint) (origin-facility uint) (destination-facility uint)
                          (distance uint) (transit-time uint) (transportation-cost uint) (route-priority uint))
  (let ((route-id (+ (var-get route-counter) u1))
        (network (unwrap! (map-get? transportation-networks { network-id: network-id })
                         ERR_NETWORK_NOT_FOUND)))
    (asserts! (is-eq (get consultant network) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> distance u0) ERR_INVALID_INPUT)
    (asserts! (<= route-priority u10) ERR_INVALID_INPUT)
    
    (let ((optimization-score (calculate-route-optimization distance transit-time transportation-cost)))
      (map-set route-planning
        { route-id: route-id }
        {
          network-id: network-id,
          origin-facility: origin-facility,
          destination-facility: destination-facility,
          distance: distance,
          transit-time: transit-time,
          transportation-cost: transportation-cost,
          route-priority: route-priority,
          optimization-score: optimization-score
        }
      )
    )
    
    (map-set transportation-networks
      { network-id: network-id }
      (merge network {
        total-routes: (+ (get total-routes network) u1)
      })
    )
    
    (var-set route-counter route-id)
    (ok route-id)
  )
)

(define-public (perform-cost-analysis (network-id uint) (fixed-costs uint) (variable-costs uint))
  (let ((analysis-id (+ (var-get analysis-counter) u1))
        (network (unwrap! (map-get? transportation-networks { network-id: network-id })
                         ERR_NETWORK_NOT_FOUND))
        (total-cost (+ fixed-costs variable-costs))
        (projected-savings (/ (* total-cost u15) u100))
        (roi-percentage (if (> total-cost u0) (/ (* projected-savings u100) total-cost) u0)))
    
    (asserts! (is-eq (get consultant network) tx-sender) ERR_UNAUTHORIZED)
    
    (map-set cost-analysis
      { analysis-id: analysis-id }
      {
        network-id: network-id,
        analyst: tx-sender,
        fixed-costs: fixed-costs,
        variable-costs: variable-costs,
        total-operational-cost: total-cost,
        projected-savings: projected-savings,
        roi-percentage: roi-percentage,
        analysis-date: stacks-block-height
      }
    )
    
    (var-set analysis-counter analysis-id)
    (ok analysis-id)
  )
)

(define-public (optimize-network (network-id uint) (modeling-algorithm (string-ascii 50))
                                (demand-patterns (string-ascii 100)) (capacity-constraints uint)
                                (service-levels uint) (optimization-objectives (string-ascii 100)))
  (let ((network (unwrap! (map-get? transportation-networks { network-id: network-id })
                         ERR_NETWORK_NOT_FOUND)))
    (asserts! (is-eq (get consultant network) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> (get total-facilities network) u0) ERR_INVALID_INPUT)
    
    (map-set network-modeling
      { network-id: network-id }
      {
        modeling-algorithm: modeling-algorithm,
        demand-patterns: demand-patterns,
        capacity-constraints: capacity-constraints,
        service-levels: service-levels,
        optimization-objectives: optimization-objectives
      }
    )
    
    (map-set transportation-networks
      { network-id: network-id }
      (merge network {
        optimization-status: "optimized"
      })
    )
    
    (ok true)
  )
)

(define-public (update-facility-efficiency (facility-id uint) (efficiency-score uint))
  (let ((facility (unwrap! (map-get? facility-locations { facility-id: facility-id })
                          ERR_FACILITY_NOT_FOUND))
        (network (unwrap! (map-get? transportation-networks { network-id: (get network-id facility) })
                         ERR_NETWORK_NOT_FOUND)))
    (asserts! (is-eq (get consultant network) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (<= efficiency-score u100) ERR_INVALID_INPUT)
    
    (map-set facility-locations
      { facility-id: facility-id }
      (merge facility { efficiency-score: efficiency-score })
    )
    
    (ok efficiency-score)
  )
)

(define-private (calculate-route-optimization (distance uint) (transit-time uint) (cost uint))
  (let ((distance-factor (if (<= distance u100) u90
                        (if (<= distance u500) u70 u50)))
        (time-factor (if (<= transit-time u60) u90
                    (if (<= transit-time u180) u70 u50)))
        (cost-factor (if (<= cost u1000) u90
                    (if (<= cost u5000) u70 u50))))
    (/ (+ distance-factor time-factor cost-factor) u3)
  )
)

(define-read-only (get-network-details (network-id uint))
  (map-get? transportation-networks { network-id: network-id })
)

(define-read-only (get-facility-details (facility-id uint))
  (map-get? facility-locations { facility-id: facility-id })
)

(define-read-only (get-route-details (route-id uint))
  (map-get? route-planning { route-id: route-id })
)

(define-read-only (get-cost-analysis (analysis-id uint))
  (map-get? cost-analysis { analysis-id: analysis-id })
)

(define-read-only (get-network-modeling (network-id uint))
  (map-get? network-modeling { network-id: network-id })
)

(define-read-only (get-total-networks)
  (var-get network-counter)
)
