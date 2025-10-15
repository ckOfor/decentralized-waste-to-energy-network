;; Waste Collection Optimizer Contract
;; Optimize waste collection routes, track waste types/quantities, coordinate logistics, maximize energy yield

(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID (err u103))
(define-constant ERR-STATUS (err u104))

(define-constant CONTRACT-OWNER tx-sender)

;; Facilities registry
(define-map facilities
  { facility-id: uint }
  {
    operator: principal,
    name: (string-ascii 80),
    location: (string-ascii 120),
    capacity-tons-day: uint,
    energy-efficiency: uint,  ;; kWh per ton (nominal)
    status: (string-ascii 12), ;; active, paused
    registered-at: uint
  }
)

;; Collection zones
(define-map zones
  { zone-id: uint }
  {
    name: (string-ascii 60),
    municipality: (string-ascii 60),
    households: uint,
    avg-daily-waste-kg: uint,
    contamination-rate: uint, ;; percentage 0-100
    active: bool,
    created-at: uint
  }
)

;; Vehicle registry
(define-map vehicles
  { vehicle-id: uint }
  {
    owner: principal,
    plate: (string-ascii 20),
    capacity-kg: uint,
    fuel-type: (string-ascii 20),
    active: bool,
    assigned-zone: (optional uint),
    created-at: uint
  }
)

;; Route plan per day
(define-map route-plans
  { plan-id: uint }
  {
    zone-id: uint,
    facility-id: uint,
    vehicle-id: uint,
    plan-date: uint,
    expected-stops: uint,
    expected-kg: uint,
    status: (string-ascii 12) ;; planned, running, completed, cancelled
  }
)

;; Waste drop records per plan
(define-map waste-drops
  { plan-id: uint, drop-idx: uint }
  {
    timestamp: uint,
    waste-kg: uint,
    organic-kg: uint,
    recyclables-kg: uint,
    residue-kg: uint,
    contamination-rate: uint, ;; 0-100
    measured-energy-kwh: (optional uint)
  }
)

;; Stats and counters
(define-data-var next-facility-id uint u1)
(define-data-var next-zone-id uint u1)
(define-data-var next-vehicle-id uint u1)
(define-data-var next-plan-id uint u1)
(define-data-var total-waste-kg uint u0)
(define-data-var total-energy-kwh uint u0)

;; Read helpers
(define-read-only (get-facility (facility-id uint)) (map-get? facilities { facility-id: facility-id }))
(define-read-only (get-zone (zone-id uint)) (map-get? zones { zone-id: zone-id }))
(define-read-only (get-vehicle (vehicle-id uint)) (map-get? vehicles { vehicle-id: vehicle-id }))
(define-read-only (get-route-plan (plan-id uint)) (map-get? route-plans { plan-id: plan-id }))
(define-read-only (get-waste-drop (plan-id uint) (drop-idx uint)) (map-get? waste-drops { plan-id: plan-id, drop-idx: drop-idx }))

;; Facility registration
(define-public (register-facility (name (string-ascii 80)) (location (string-ascii 120)) (capacity-tons-day uint) (energy-efficiency uint))
  (let ((id (var-get next-facility-id)))
    (asserts! (> capacity-tons-day u0) ERR-INVALID)
    (asserts! (> energy-efficiency u0) ERR-INVALID)
    (map-set facilities { facility-id: id }
      { operator: tx-sender,
        name: name,
        location: location,
        capacity-tons-day: capacity-tons-day,
        energy-efficiency: energy-efficiency,
        status: "active",
        registered-at: stacks-block-height })
    (var-set next-facility-id (+ id u1))
    (ok id)))

(define-public (update-facility-status (facility-id uint) (new-status (string-ascii 12)))
  (let ((f (unwrap! (map-get? facilities { facility-id: facility-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq (get operator f) tx-sender) ERR-NOT-AUTHORIZED)
    (map-set facilities { facility-id: facility-id } (merge f { status: new-status }))
    (ok true)))

;; Zone registration
(define-public (register-zone (name (string-ascii 60)) (municipality (string-ascii 60)) (households uint) (avg-daily-waste-kg uint) (contamination-rate uint))
  (let ((id (var-get next-zone-id)))
    (asserts! (> households u0) ERR-INVALID)
    (asserts! (<= contamination-rate u100) ERR-INVALID)
    (map-set zones { zone-id: id }
      { name: name,
        municipality: municipality,
        households: households,
        avg-daily-waste-kg: avg-daily-waste-kg,
        contamination-rate: contamination-rate,
        active: true,
        created-at: stacks-block-height })
    (var-set next-zone-id (+ id u1))
    (ok id)))

(define-public (toggle-zone (zone-id uint) (active bool))
  (let ((z (unwrap! (map-get? zones { zone-id: zone-id }) ERR-NOT-FOUND)))
    (map-set zones { zone-id: zone-id } (merge z { active: active }))
    (ok true)))

;; Vehicle registration
(define-public (register-vehicle (plate (string-ascii 20)) (capacity-kg uint) (fuel-type (string-ascii 20)))
  (let ((id (var-get next-vehicle-id)))
    (asserts! (> capacity-kg u0) ERR-INVALID)
    (map-set vehicles { vehicle-id: id }
      { owner: tx-sender,
        plate: plate,
        capacity-kg: capacity-kg,
        fuel-type: fuel-type,
        active: true,
        assigned-zone: none,
        created-at: stacks-block-height })
    (var-set next-vehicle-id (+ id u1))
    (ok id)))

(define-public (assign-vehicle-zone (vehicle-id uint) (zone-id uint))
  (let ((v (unwrap! (map-get? vehicles { vehicle-id: vehicle-id }) ERR-NOT-FOUND))
        (z (unwrap! (map-get? zones { zone-id: zone-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq (get owner v) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (get active z) ERR-STATUS)
    (map-set vehicles { vehicle-id: vehicle-id } (merge v { assigned-zone: (some zone-id) }))
    (ok true)))

;; Route planning heuristics (simple deterministic)
(define-read-only (estimate-energy-kwh (waste-kg uint) (efficiency-kwh-per-ton uint))
  (let ((tons (/ waste-kg u1000))) ;; 1000 kg = 1 ton
    (* tons efficiency-kwh-per-ton)))

(define-public (create-route-plan (zone-id uint) (facility-id uint) (vehicle-id uint) (plan-date uint) (expected-stops uint) (expected-kg uint))
  (let ((id (var-get next-plan-id))
        (z (unwrap! (map-get? zones { zone-id: zone-id }) ERR-NOT-FOUND))
        (f (unwrap! (map-get? facilities { facility-id: facility-id }) ERR-NOT-FOUND))
        (v (unwrap! (map-get? vehicles { vehicle-id: vehicle-id }) ERR-NOT-FOUND)))
    (asserts! (is-some (get assigned-zone v)) ERR-INVALID)
    (asserts! (is-eq (unwrap-panic (get assigned-zone v)) zone-id) ERR-INVALID)
    (asserts! (get active z) ERR-STATUS)
    (asserts! (> expected-stops u0) ERR-INVALID)
    (asserts! (> expected-kg u0) ERR-INVALID)
    (asserts! (<= expected-kg (get capacity-kg v)) ERR-INVALID)
    (map-set route-plans { plan-id: id }
      { zone-id: zone-id,
        facility-id: facility-id,
        vehicle-id: vehicle-id,
        plan-date: plan-date,
        expected-stops: expected-stops,
        expected-kg: expected-kg,
        status: "planned" })
    (var-set next-plan-id (+ id u1))
    (ok id)))

(define-public (start-route (plan-id uint))
  (let ((p (unwrap! (map-get? route-plans { plan-id: plan-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq (get status p) "planned") ERR-STATUS)
    (map-set route-plans { plan-id: plan-id } (merge p { status: "running" }))
    (ok true)))

(define-public (record-drop (plan-id uint) (drop-idx uint) (waste-kg uint) (organic-kg uint) (recyclables-kg uint) (residue-kg uint) (contamination-rate uint))
  (let ((p (unwrap! (map-get? route-plans { plan-id: plan-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq (get status p) "running") ERR-STATUS)
    (asserts! (<= contamination-rate u100) ERR-INVALID)
    (asserts! (is-eq (+ organic-kg recyclables-kg residue-kg) waste-kg) ERR-INVALID)
    (map-set waste-drops { plan-id: plan-id, drop-idx: drop-idx }
      { timestamp: stacks-block-height,
        waste-kg: waste-kg,
        organic-kg: organic-kg,
        recyclables-kg: recyclables-kg,
        residue-kg: residue-kg,
        contamination-rate: contamination-rate,
        measured-energy-kwh: none })
    (var-set total-waste-kg (+ (var-get total-waste-kg) waste-kg))
    (ok true)))

(define-public (complete-route (plan-id uint))
  (let ((p (unwrap! (map-get? route-plans { plan-id: plan-id }) ERR-NOT-FOUND)))
    (asserts! (or (is-eq (get status p) "running") (is-eq (get status p) "planned")) ERR-STATUS)
    (map-set route-plans { plan-id: plan-id } (merge p { status: "completed" }))
    (ok true)))

;; Facility energy measurement entry
(define-public (record-energy (plan-id uint) (drop-idx uint) (energy-kwh uint))
  (let ((p (unwrap! (map-get? route-plans { plan-id: plan-id }) ERR-NOT-FOUND))
        (f (unwrap! (map-get? facilities { facility-id: (get facility-id p) }) ERR-NOT-FOUND))
        (d (unwrap! (map-get? waste-drops { plan-id: plan-id, drop-idx: drop-idx }) ERR-NOT-FOUND)))
    (asserts! (is-eq (get operator f) tx-sender) ERR-NOT-AUTHORIZED)
    (map-set waste-drops { plan-id: plan-id, drop-idx: drop-idx }
      (merge d { measured-energy-kwh: (some energy-kwh) }))
    (var-set total-energy-kwh (+ (var-get total-energy-kwh) energy-kwh))
    (ok true)))

;; Summaries
(define-read-only (plan-yield-summary (plan-id uint))
  (let ((p (map-get? route-plans { plan-id: plan-id })))
    (match p plan
      (let (
            (facility (unwrap-panic (map-get? facilities { facility-id: (get facility-id plan) }))))
        (some {
          status: (get status plan),
          expected-kg: (get expected-kg plan),
          nominal-kwh: (estimate-energy-kwh (get expected-kg plan) (get energy-efficiency facility))
        }))
      none)) )

(define-read-only (system-stats)
  {
    total-waste-kg: (var-get total-waste-kg),
    total-energy-kwh: (var-get total-energy-kwh),
    next-plan-id: (var-get next-plan-id)
  })

;; title: waste-collection-optimizer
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

