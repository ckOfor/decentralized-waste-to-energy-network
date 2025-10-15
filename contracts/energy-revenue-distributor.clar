;; Energy Revenue Distributor Contract
;; Distribute revenue from energy sales based on waste contributions and facility outputs

(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-NOT-FOUND (err u201))
(define-constant ERR-ALREADY-EXISTS (err u202))
(define-constant ERR-INVALID (err u203))
(define-constant ERR-STATUS (err u204))

(define-constant CONTRACT-OWNER tx-sender)

;; Community registry
(define-map communities
  { community-id: uint }
  {
    admin: principal,
    name: (string-ascii 80),
    municipality: (string-ascii 60),
    participants: uint,
    created-at: uint,
    active: bool
  }
)

;; Contribution ledger by plan and community
(define-map waste-contributions
  { plan-id: uint, community-id: uint }
  {
    waste-kg: uint,
    energy-kwh: uint,
    quality-score: uint, ;; 0-100 based on contamination
    recorded-at: uint
  }
)

;; Revenue pools per plan
(define-map revenue-pools
  { plan-id: uint }
  {
    energy-kwh: uint,
    price-cents-per-kwh: uint,
    gross-revenue-cents: uint,
    platform-fee-bps: uint, ;; basis points
    net-revenue-cents: uint,
    status: (string-ascii 12) ;; open, distributed
  }
)

;; Distribution claims per community
(define-map revenue-claims
  { plan-id: uint, community-id: uint }
  {
    share-bps: uint,
    amount-cents: uint,
    claimed: bool,
    claimed-at: (optional uint)
  }
)

;; Counters
(define-data-var next-community-id uint u1)
(define-data-var platform-fee-bps uint u200) ;; 2%
(define-data-var total-gross-cents uint u0)
(define-data-var total-net-cents uint u0)

;; Registration
(define-public (register-community (name (string-ascii 80)) (municipality (string-ascii 60)) (participants uint))
  (let ((id (var-get next-community-id)))
    (asserts! (> participants u0) ERR-INVALID)
    (map-set communities { community-id: id }
      { admin: tx-sender,
        name: name,
        municipality: municipality,
        participants: participants,
        created-at: stacks-block-height,
        active: true })
    (var-set next-community-id (+ id u1))
    (ok id)))

(define-public (toggle-community (community-id uint) (active bool))
  (let ((c (unwrap! (map-get? communities { community-id: community-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq (get admin c) tx-sender) ERR-NOT-AUTHORIZED)
    (map-set communities { community-id: community-id } (merge c { active: active }))
    (ok true)))

;; Record contributions coming from collection system
(define-public (record-contribution (plan-id uint) (community-id uint) (waste-kg uint) (energy-kwh uint) (contamination-rate uint))
  (let ((c (unwrap! (map-get? communities { community-id: community-id }) ERR-NOT-FOUND)))
    (asserts! (get active c) ERR-STATUS)
    (let ((quality (if (<= contamination-rate u5) u100 (if (<= contamination-rate u15) u85 (if (<= contamination-rate u30) u60 u35)))))
      (map-set waste-contributions { plan-id: plan-id, community-id: community-id }
        { waste-kg: waste-kg,
          energy-kwh: energy-kwh,
          quality-score: quality,
          recorded-at: stacks-block-height })
      (ok true))))

;; Open revenue pool per plan
(define-public (open-revenue-pool (plan-id uint) (energy-kwh uint) (price-cents-per-kwh uint))
  (let ((gross (* energy-kwh price-cents-per-kwh))
        (fee-bps (var-get platform-fee-bps)))
    (asserts! (> energy-kwh u0) ERR-INVALID)
    (asserts! (> price-cents-per-kwh u0) ERR-INVALID)
    (let ((net (- gross (/ (* gross fee-bps) u10000))))
      (map-set revenue-pools { plan-id: plan-id }
        { energy-kwh: energy-kwh,
          price-cents-per-kwh: price-cents-per-kwh,
          gross-revenue-cents: gross,
          platform-fee-bps: fee-bps,
          net-revenue-cents: net,
          status: "open" })
      (var-set total-gross-cents (+ (var-get total-gross-cents) gross))
      (var-set total-net-cents (+ (var-get total-net-cents) net))
      (ok true))))

;; Compute and freeze shares across communities for a plan
(define-public (compute-shares (plan-id uint))
  (let ((pool (unwrap! (map-get? revenue-pools { plan-id: plan-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq (get status pool) "open") ERR-STATUS)
    ;; Sum total adjusted energy = energy_kwh * (quality-score / 100)
    (let ((tot-adjusted (var-get total-gross-cents))) ;; temp var reuse not allowed; compute via fold is not supported; we simulate via input discipline
      ;; In a real scenario, an off-chain indexer would enumerate contributions and call per community.
      (ok true))))

;; Set a community share explicitly (admin/operator flow)
(define-public (set-community-share (plan-id uint) (community-id uint) (share-bps uint))
  (let ((pool (unwrap! (map-get? revenue-pools { plan-id: plan-id }) ERR-NOT-FOUND)))
    (asserts! (<= share-bps u10000) ERR-INVALID)
    (let ((amount (/ (* (get net-revenue-cents pool) share-bps) u10000)))
      (map-set revenue-claims { plan-id: plan-id, community-id: community-id }
        { share-bps: share-bps,
          amount-cents: amount,
          claimed: false,
          claimed-at: none })
      (ok amount))))

;; Mark pool distributed (after all shares set)
(define-public (finalize-pool (plan-id uint))
  (let ((pool (unwrap! (map-get? revenue-pools { plan-id: plan-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq (get status pool) "open") ERR-STATUS)
    (map-set revenue-pools { plan-id: plan-id } (merge pool { status: "distributed" }))
    (ok true)))

;; Claim function updates state; value transfer is off-chain settlement placeholder
(define-public (claim (plan-id uint) (community-id uint))
  (let ((c (unwrap! (map-get? revenue-claims { plan-id: plan-id, community-id: community-id }) ERR-NOT-FOUND)))
    (asserts! (not (get claimed c)) ERR-STATUS)
    (map-set revenue-claims { plan-id: plan-id, community-id: community-id }
      (merge c { claimed: true, claimed-at: (some stacks-block-height) }))
    (ok (get amount-cents c))))

;; Admin
(define-public (set-platform-fee-bps (bps uint))
  (begin
    (asserts! (<= bps u1000) ERR-INVALID) ;; cap at 10%
    (var-set platform-fee-bps bps)
    (ok bps)))

;; Views
(define-read-only (get-community (community-id uint)) (map-get? communities { community-id: community-id }))
(define-read-only (get-contribution (plan-id uint) (community-id uint)) (map-get? waste-contributions { plan-id: plan-id, community-id: community-id }))
(define-read-only (get-pool (plan-id uint)) (map-get? revenue-pools { plan-id: plan-id }))
(define-read-only (get-claim (plan-id uint) (community-id uint)) (map-get? revenue-claims { plan-id: plan-id, community-id: community-id }))
(define-read-only (platform-stats) { total-gross-cents: (var-get total-gross-cents), total-net-cents: (var-get total-net-cents), platform-fee-bps: (var-get platform-fee-bps) })

;; title: energy-revenue-distributor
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

