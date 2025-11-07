;; Homeless Services Coordinator Contract
;; Match individuals with shelters, coordinate meal services, connect healthcare resources, track housing placements, and measure outcomes

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-params (err u104))
(define-constant err-no-capacity (err u105))
(define-constant err-already-placed (err u106))

;; Service Type Constants
(define-constant service-shelter u1)
(define-constant service-meal u2)
(define-constant service-healthcare u3)
(define-constant service-housing u4)

;; Status Constants
(define-constant status-active u1)
(define-constant status-placed u2)
(define-constant status-completed u3)

;; Data Variables
(define-data-var next-org-id uint u1)
(define-data-var next-client-id uint u1)
(define-data-var next-placement-id uint u1)
(define-data-var next-resource-id uint u1)

;; Data Maps

;; Service organizations
(define-map organizations
  { org-id: uint }
  {
    name: (string-ascii 100),
    admin: principal,
    service-type: uint,
    capacity: uint,
    available: uint,
    total-served: uint,
    verified: bool
  }
)

;; Clients (homeless individuals)
(define-map clients
  { client-id: uint }
  {
    identifier: (string-ascii 50),
    case-manager: principal,
    registration-block: uint,
    total-services: uint,
    status: uint
  }
)

;; Service placements
(define-map placements
  { placement-id: uint }
  {
    client-id: uint,
    org-id: uint,
    service-type: uint,
    start-block: uint,
    end-block: uint,
    status: uint,
    outcome-tracked: bool
  }
)

;; Resources provided
(define-map resources
  { resource-id: uint }
  {
    client-id: uint,
    org-id: uint,
    service-type: uint,
    provided-block: uint,
    notes: (string-ascii 200)
  }
)

;; Outcomes measurement
(define-map outcomes
  { client-id: uint }
  {
    shelter-nights: uint,
    meals-received: uint,
    healthcare-visits: uint,
    housing-secured: bool,
    last-service-block: uint
  }
)

;; Principal mappings
(define-map principal-to-org
  { admin: principal }
  { org-id: uint }
)

(define-map principal-to-case-manager
  { manager: principal }
  { active-clients: uint }
)

;; Read-only functions

(define-read-only (get-organization (org-id uint))
  (map-get? organizations { org-id: org-id })
)

(define-read-only (get-client (client-id uint))
  (map-get? clients { client-id: client-id })
)

(define-read-only (get-placement (placement-id uint))
  (map-get? placements { placement-id: placement-id })
)

(define-read-only (get-outcome (client-id uint))
  (map-get? outcomes { client-id: client-id })
)

(define-read-only (get-available-capacity (org-id uint))
  (match (map-get? organizations { org-id: org-id })
    org (ok (get available org))
    err-not-found
  )
)

;; Public functions

;; Register service organization
(define-public (register-organization (name (string-ascii 100)) (service-type uint) (capacity uint))
  (let
    (
      (org-id (var-get next-org-id))
    )
    (asserts! (is-none (map-get? principal-to-org { admin: tx-sender })) err-already-exists)
    (asserts! (or (is-eq service-type service-shelter)
                  (is-eq service-type service-meal)
                  (is-eq service-type service-healthcare)
                  (is-eq service-type service-housing)) err-invalid-params)
    (map-set organizations
      { org-id: org-id }
      {
        name: name,
        admin: tx-sender,
        service-type: service-type,
        capacity: capacity,
        available: capacity,
        total-served: u0,
        verified: false
      }
    )
    (map-set principal-to-org { admin: tx-sender } { org-id: org-id })
    (var-set next-org-id (+ org-id u1))
    (ok org-id)
  )
)

;; Register client
(define-public (register-client (identifier (string-ascii 50)))
  (let
    (
      (client-id (var-get next-client-id))
    )
    (map-set clients
      { client-id: client-id }
      {
        identifier: identifier,
        case-manager: tx-sender,
        registration-block: block-height,
        total-services: u0,
        status: status-active
      }
    )
    (map-set outcomes
      { client-id: client-id }
      {
        shelter-nights: u0,
        meals-received: u0,
        healthcare-visits: u0,
        housing-secured: false,
        last-service-block: u0
      }
    )
    (let
      (
        (manager-data (default-to { active-clients: u0 } (map-get? principal-to-case-manager { manager: tx-sender })))
      )
      (map-set principal-to-case-manager
        { manager: tx-sender }
        { active-clients: (+ (get active-clients manager-data) u1) }
      )
    )
    (var-set next-client-id (+ client-id u1))
    (ok client-id)
  )
)

;; Create placement
(define-public (create-placement (client-id uint) (org-id uint) (end-block uint))
  (let
    (
      (placement-id (var-get next-placement-id))
      (client (unwrap! (map-get? clients { client-id: client-id }) err-not-found))
      (org (unwrap! (map-get? organizations { org-id: org-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get case-manager client)) err-unauthorized)
    (asserts! (> (get available org) u0) err-no-capacity)
    (asserts! (> end-block block-height) err-invalid-params)
    (map-set placements
      { placement-id: placement-id }
      {
        client-id: client-id,
        org-id: org-id,
        service-type: (get service-type org),
        start-block: block-height,
        end-block: end-block,
        status: status-placed,
        outcome-tracked: false
      }
    )
    (map-set organizations
      { org-id: org-id }
      (merge org {
        available: (- (get available org) u1),
        total-served: (+ (get total-served org) u1)
      })
    )
    (map-set clients
      { client-id: client-id }
      (merge client {
        total-services: (+ (get total-services client) u1),
        status: status-placed
      })
    )
    (var-set next-placement-id (+ placement-id u1))
    (ok placement-id)
  )
)

;; Record service provided
(define-public (record-service (client-id uint) (service-type uint) (notes (string-ascii 200)))
  (let
    (
      (resource-id (var-get next-resource-id))
      (org-info (unwrap! (map-get? principal-to-org { admin: tx-sender }) err-unauthorized))
      (org (unwrap! (map-get? organizations { org-id: (get org-id org-info) }) err-not-found))
      (client (unwrap! (map-get? clients { client-id: client-id }) err-not-found))
      (outcome (unwrap! (map-get? outcomes { client-id: client-id }) err-not-found))
    )
    (asserts! (is-eq (get service-type org) service-type) err-invalid-params)
    (map-set resources
      { resource-id: resource-id }
      {
        client-id: client-id,
        org-id: (get org-id org-info),
        service-type: service-type,
        provided-block: block-height,
        notes: notes
      }
    )
    (map-set outcomes
      { client-id: client-id }
      (merge outcome {
        shelter-nights: (if (is-eq service-type service-shelter) (+ (get shelter-nights outcome) u1) (get shelter-nights outcome)),
        meals-received: (if (is-eq service-type service-meal) (+ (get meals-received outcome) u1) (get meals-received outcome)),
        healthcare-visits: (if (is-eq service-type service-healthcare) (+ (get healthcare-visits outcome) u1) (get healthcare-visits outcome)),
        last-service-block: block-height
      })
    )
    (var-set next-resource-id (+ resource-id u1))
    (ok resource-id)
  )
)

;; Complete placement
(define-public (complete-placement (placement-id uint))
  (let
    (
      (placement (unwrap! (map-get? placements { placement-id: placement-id }) err-not-found))
      (client (unwrap! (map-get? clients { client-id: (get client-id placement) }) err-not-found))
      (org (unwrap! (map-get? organizations { org-id: (get org-id placement) }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get admin org)) err-unauthorized)
    (asserts! (is-eq (get status placement) status-placed) err-invalid-params)
    (map-set placements
      { placement-id: placement-id }
      (merge placement {
        status: status-completed,
        outcome-tracked: true
      })
    )
    (map-set organizations
      { org-id: (get org-id placement) }
      (merge org {
        available: (+ (get available org) u1)
      })
    )
    (ok true)
  )
)

;; Mark housing secured
(define-public (mark-housing-secured (client-id uint))
  (let
    (
      (client (unwrap! (map-get? clients { client-id: client-id }) err-not-found))
      (outcome (unwrap! (map-get? outcomes { client-id: client-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get case-manager client)) err-unauthorized)
    (map-set outcomes
      { client-id: client-id }
      (merge outcome { housing-secured: true })
    )
    (map-set clients
      { client-id: client-id }
      (merge client { status: status-completed })
    )
    (ok true)
  )
)

;; Update capacity
(define-public (update-capacity (new-capacity uint))
  (let
    (
      (org-info (unwrap! (map-get? principal-to-org { admin: tx-sender }) err-unauthorized))
      (org (unwrap! (map-get? organizations { org-id: (get org-id org-info) }) err-not-found))
      (currently-occupied (- (get capacity org) (get available org)))
    )
    (asserts! (>= new-capacity currently-occupied) err-invalid-params)
    (map-set organizations
      { org-id: (get org-id org-info) }
      (merge org {
        capacity: new-capacity,
        available: (- new-capacity currently-occupied)
      })
    )
    (ok true)
  )
)
