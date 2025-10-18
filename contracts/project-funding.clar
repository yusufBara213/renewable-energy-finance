;; Renewable Energy Finance Platform
;; Smart contract for project funding with financial modeling, investor coordination, and performance tracking

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-unauthorized (err u105))

;; Data Variables
(define-data-var next-project-id uint u1)
(define-data-var next-investor-id uint u1)
(define-data-var next-funding-round-id uint u1)

;; Data Maps
(define-map renewable-projects
  { project-id: uint }
  {
    developer: principal,
    project-name: (string-ascii 100),
    project-type: (string-ascii 50),
    capacity-mw: uint,
    total-funding-required: uint,
    funding-raised: uint,
    project-status: (string-ascii 20),
    expected-return: uint,
    project-duration: uint,
    created-date: uint
  }
)

(define-map investors
  { investor-id: uint }
  {
    principal: principal,
    investor-name: (string-ascii 100),
    investment-capacity: uint,
    risk-profile: (string-ascii 20),
    active: bool,
    total-invested: uint,
    total-returns: uint
  }
)

(define-map funding-rounds
  { funding-round-id: uint }
  {
    project-id: uint,
    round-type: (string-ascii 30),
    target-amount: uint,
    raised-amount: uint,
    minimum-investment: uint,
    round-status: (string-ascii 20),
    start-date: uint,
    end-date: uint
  }
)

(define-map project-investments
  { project-id: uint, investor-id: uint }
  {
    investment-amount: uint,
    investment-date: uint,
    expected-return: uint,
    returns-received: uint,
    investment-status: (string-ascii 20)
  }
)

(define-map financial-models
  { project-id: uint }
  {
    initial-capex: uint,
    annual-opex: uint,
    revenue-projection: uint,
    payback-period: uint,
    irr-percentage: uint,
    npv: uint,
    lcoe: uint,
    model-version: uint
  }
)

(define-map performance-tracking
  { project-id: uint, tracking-month: uint }
  {
    energy-generated: uint,
    revenue-earned: uint,
    operational-costs: uint,
    performance-ratio: uint,
    carbon-offset: uint,
    maintenance-events: uint
  }
)

;; Public Functions

;; Register a new renewable energy project
(define-public (register-project (developer principal) (project-name (string-ascii 100)) (project-type (string-ascii 50)) (capacity-mw uint) (total-funding-required uint) (expected-return uint) (project-duration uint))
  (let ((project-id (var-get next-project-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-none (map-get? renewable-projects { project-id: project-id })) err-already-exists)
    (map-set renewable-projects
      { project-id: project-id }
      {
        developer: developer,
        project-name: project-name,
        project-type: project-type,
        capacity-mw: capacity-mw,
        total-funding-required: total-funding-required,
        funding-raised: u0,
        project-status: "registered",
        expected-return: expected-return,
        project-duration: project-duration,
        created-date: stacks-block-height
      }
    )
    (var-set next-project-id (+ project-id u1))
    (ok project-id)
  )
)

;; Register a new investor
(define-public (register-investor (investor-principal principal) (investor-name (string-ascii 100)) (investment-capacity uint) (risk-profile (string-ascii 20)))
  (let ((investor-id (var-get next-investor-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-none (map-get? investors { investor-id: investor-id })) err-already-exists)
    (map-set investors
      { investor-id: investor-id }
      {
        principal: investor-principal,
        investor-name: investor-name,
        investment-capacity: investment-capacity,
        risk-profile: risk-profile,
        active: true,
        total-invested: u0,
        total-returns: u0
      }
    )
    (var-set next-investor-id (+ investor-id u1))
    (ok investor-id)
  )
)

;; Create a funding round for a project
(define-public (create-funding-round (project-id uint) (round-type (string-ascii 30)) (target-amount uint) (minimum-investment uint) (duration-blocks uint))
  (let (
    (funding-round-id (var-get next-funding-round-id))
    (project-data (unwrap! (map-get? renewable-projects { project-id: project-id }) err-not-found))
  )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get developer project-data))) err-unauthorized)
    (map-set funding-rounds
      { funding-round-id: funding-round-id }
      {
        project-id: project-id,
        round-type: round-type,
        target-amount: target-amount,
        raised-amount: u0,
        minimum-investment: minimum-investment,
        round-status: "active",
        start-date: stacks-block-height,
        end-date: (+ stacks-block-height duration-blocks)
      }
    )
    (var-set next-funding-round-id (+ funding-round-id u1))
    (ok funding-round-id)
  )
)

;; Make an investment in a project
(define-public (make-investment (project-id uint) (investor-id uint) (investment-amount uint))
  (let (
    (project-data (unwrap! (map-get? renewable-projects { project-id: project-id }) err-not-found))
    (investor-data (unwrap! (map-get? investors { investor-id: investor-id }) err-not-found))
    (expected-return (* investment-amount (get expected-return project-data)))
  )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get principal investor-data))) err-unauthorized)
    (asserts! (get active investor-data) err-unauthorized)
    (asserts! (> investment-amount u0) err-insufficient-funds)
    ;; Record the investment
    (map-set project-investments
      { project-id: project-id, investor-id: investor-id }
      {
        investment-amount: investment-amount,
        investment-date: stacks-block-height,
        expected-return: expected-return,
        returns-received: u0,
        investment-status: "active"
      }
    )
    ;; Update project funding raised
    (map-set renewable-projects
      { project-id: project-id }
      (merge project-data { funding-raised: (+ (get funding-raised project-data) investment-amount) })
    )
    ;; Update investor total invested
    (map-set investors
      { investor-id: investor-id }
      (merge investor-data { total-invested: (+ (get total-invested investor-data) investment-amount) })
    )
    (ok true)
  )
)

;; Update financial model for a project
(define-public (update-financial-model (project-id uint) (initial-capex uint) (annual-opex uint) (revenue-projection uint) (payback-period uint) (irr-percentage uint) (npv uint) (lcoe uint) (model-version uint))
  (let (
    (project-data (unwrap! (map-get? renewable-projects { project-id: project-id }) err-not-found))
  )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get developer project-data))) err-unauthorized)
    (map-set financial-models
      { project-id: project-id }
      {
        initial-capex: initial-capex,
        annual-opex: annual-opex,
        revenue-projection: revenue-projection,
        payback-period: payback-period,
        irr-percentage: irr-percentage,
        npv: npv,
        lcoe: lcoe,
        model-version: model-version
      }
    )
    (ok true)
  )
)

;; Update project status
(define-public (update-project-status (project-id uint) (new-status (string-ascii 20)))
  (let (
    (project-data (unwrap! (map-get? renewable-projects { project-id: project-id }) err-not-found))
  )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get developer project-data))) err-unauthorized)
    (map-set renewable-projects
      { project-id: project-id }
      (merge project-data { project-status: new-status })
    )
    (ok true)
  )
)

;; Record performance tracking data
(define-public (record-performance (project-id uint) (tracking-month uint) (energy-generated uint) (revenue-earned uint) (operational-costs uint) (performance-ratio uint) (carbon-offset uint) (maintenance-events uint))
  (let (
    (project-data (unwrap! (map-get? renewable-projects { project-id: project-id }) err-not-found))
  )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get developer project-data))) err-unauthorized)
    (map-set performance-tracking
      { project-id: project-id, tracking-month: tracking-month }
      {
        energy-generated: energy-generated,
        revenue-earned: revenue-earned,
        operational-costs: operational-costs,
        performance-ratio: performance-ratio,
        carbon-offset: carbon-offset,
        maintenance-events: maintenance-events
      }
    )
    (ok true)
  )
)

;; Distribute returns to investors
(define-public (distribute-returns (project-id uint) (investor-id uint) (return-amount uint))
  (let (
    (project-data (unwrap! (map-get? renewable-projects { project-id: project-id }) err-not-found))
    (investment-data (unwrap! (map-get? project-investments { project-id: project-id, investor-id: investor-id }) err-not-found))
    (investor-data (unwrap! (map-get? investors { investor-id: investor-id }) err-not-found))
  )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get developer project-data))) err-unauthorized)
    ;; Update investment returns
    (map-set project-investments
      { project-id: project-id, investor-id: investor-id }
      (merge investment-data { returns-received: (+ (get returns-received investment-data) return-amount) })
    )
    ;; Update investor total returns
    (map-set investors
      { investor-id: investor-id }
      (merge investor-data { total-returns: (+ (get total-returns investor-data) return-amount) })
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get project information
(define-read-only (get-project (project-id uint))
  (map-get? renewable-projects { project-id: project-id })
)

;; Get investor information
(define-read-only (get-investor (investor-id uint))
  (map-get? investors { investor-id: investor-id })
)

;; Get funding round details
(define-read-only (get-funding-round (funding-round-id uint))
  (map-get? funding-rounds { funding-round-id: funding-round-id })
)

;; Get investment details
(define-read-only (get-investment (project-id uint) (investor-id uint))
  (map-get? project-investments { project-id: project-id, investor-id: investor-id })
)

;; Get financial model
(define-read-only (get-financial-model (project-id uint))
  (map-get? financial-models { project-id: project-id })
)

;; Get performance data
(define-read-only (get-performance-data (project-id uint) (tracking-month uint))
  (map-get? performance-tracking { project-id: project-id, tracking-month: tracking-month })
)

;; Get next project ID
(define-read-only (get-next-project-id)
  (var-get next-project-id)
)

;; Get next investor ID
(define-read-only (get-next-investor-id)
  (var-get next-investor-id)
)

;; Get next funding round ID
(define-read-only (get-next-funding-round-id)
  (var-get next-funding-round-id)
)


;; title: project-funding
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

