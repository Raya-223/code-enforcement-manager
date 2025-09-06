;; Code Enforcement Management Contract
;; A comprehensive property compliance platform for city code enforcement
;; Handles violation reporting, inspection scheduling, citation processing, and abatement tracking

;; Constants
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_STATUS (err u103))
(define-constant ERR_INVALID_PRIORITY (err u104))
(define-constant CONTRACT_OWNER tx-sender)

;; Define status codes
(define-constant STATUS_OPEN u1)
(define-constant STATUS_SCHEDULED u2)
(define-constant STATUS_INSPECTED u3)
(define-constant STATUS_CITED u4)
(define-constant STATUS_RESOLVED u5)
(define-constant STATUS_CLOSED u6)

;; Define priority levels
(define-constant PRIORITY_LOW u1)
(define-constant PRIORITY_MEDIUM u2)
(define-constant PRIORITY_HIGH u3)
(define-constant PRIORITY_CRITICAL u4)

;; Data Variables
(define-data-var next-violation-id uint u1)
(define-data-var next-inspection-id uint u1)
(define-data-var next-citation-id uint u1)

;; Data Maps
(define-map violations
  { violation-id: uint }
  {
    property-address: (string-ascii 200),
    violation-type: (string-ascii 100),
    description: (string-ascii 500),
    reporter: principal,
    status: uint,
    priority: uint,
    reported-at: uint,
    assigned-inspector: (optional principal),
    updated-at: uint
  }
)

(define-map inspections
  { inspection-id: uint }
  {
    violation-id: uint,
    inspector: principal,
    scheduled-date: uint,
    completed-date: (optional uint),
    findings: (string-ascii 1000),
    status: uint,
    photos-hash: (optional (string-ascii 64))
  }
)

(define-map citations
  { citation-id: uint }
  {
    violation-id: uint,
    citation-number: (string-ascii 50),
    fine-amount: uint,
    due-date: uint,
    issued-by: principal,
    issued-at: uint,
    paid: bool,
    paid-at: (optional uint)
  }
)

(define-map inspectors
  { inspector: principal }
  {
    name: (string-ascii 100),
    badge-number: (string-ascii 20),
    active: bool,
    assigned-violations: (list 50 uint)
  }
)

(define-map property-violations
  { property-address: (string-ascii 200) }
  { violation-ids: (list 100 uint) }
)

;; Authorization functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT_OWNER)
)

(define-private (is-authorized-inspector (inspector principal))
  (match (map-get? inspectors { inspector: inspector })
    inspector-data (get active inspector-data)
    false
  )
)

(define-private (is-valid-status (status uint))
  (and (>= status STATUS_OPEN) (<= status STATUS_CLOSED))
)

(define-private (is-valid-priority (priority uint))
  (and (>= priority PRIORITY_LOW) (<= priority PRIORITY_CRITICAL))
)

;; Utility functions
(define-private (add-violation-to-property (property-address (string-ascii 200)) (violation-id uint))
  (let (
    (current-violations (default-to (list) (get violation-ids (map-get? property-violations { property-address: property-address }))))
    (updated-violations (unwrap! (as-max-len? (append current-violations violation-id) u100) false))
  )
    (map-set property-violations
      { property-address: property-address }
      { violation-ids: updated-violations }
    )
    true
  )
)

;; Public Functions

;; Register a new inspector
(define-public (register-inspector (inspector principal) (name (string-ascii 100)) (badge-number (string-ascii 20)))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (is-none (map-get? inspectors { inspector: inspector })) ERR_ALREADY_EXISTS)
    (ok (map-set inspectors
      { inspector: inspector }
      {
        name: name,
        badge-number: badge-number,
        active: true,
        assigned-violations: (list)
      }
    ))
  )
)

;; Deactivate an inspector
(define-public (deactivate-inspector (inspector principal))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (match (map-get? inspectors { inspector: inspector })
      inspector-data
        (ok (map-set inspectors
          { inspector: inspector }
          (merge inspector-data { active: false })
        ))
      ERR_NOT_FOUND
    )
  )
)

;; Report a violation
(define-public (report-violation 
  (property-address (string-ascii 200))
  (violation-type (string-ascii 100))
  (description (string-ascii 500))
  (priority uint)
)
  (let (
    (violation-id (var-get next-violation-id))
  )
    (asserts! (is-valid-priority priority) ERR_INVALID_PRIORITY)
    (map-set violations
      { violation-id: violation-id }
      {
        property-address: property-address,
        violation-type: violation-type,
        description: description,
        reporter: tx-sender,
        status: STATUS_OPEN,
        priority: priority,
        reported-at: stacks-block-height,
        assigned-inspector: none,
        updated-at: stacks-block-height
      }
    )
    (add-violation-to-property property-address violation-id)
    (var-set next-violation-id (+ violation-id u1))
    (ok violation-id)
  )
)

;; Assign inspector to violation
(define-public (assign-inspector (violation-id uint) (inspector principal))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (is-authorized-inspector inspector) ERR_UNAUTHORIZED)
    (match (map-get? violations { violation-id: violation-id })
      violation-data
        (ok (map-set violations
          { violation-id: violation-id }
          (merge violation-data {
            assigned-inspector: (some inspector),
            status: STATUS_SCHEDULED,
            updated-at: stacks-block-height
          })
        ))
      ERR_NOT_FOUND
    )
  )
)

;; Schedule inspection
(define-public (schedule-inspection (violation-id uint) (scheduled-date uint))
  (let (
    (inspection-id (var-get next-inspection-id))
  )
    (asserts! (is-authorized-inspector tx-sender) ERR_UNAUTHORIZED)
    (match (map-get? violations { violation-id: violation-id })
      violation-data
        (begin
          (map-set inspections
            { inspection-id: inspection-id }
            {
              violation-id: violation-id,
              inspector: tx-sender,
              scheduled-date: scheduled-date,
              completed-date: none,
              findings: "",
              status: STATUS_SCHEDULED,
              photos-hash: none
            }
          )
          (map-set violations
            { violation-id: violation-id }
            (merge violation-data {
              status: STATUS_SCHEDULED,
              updated-at: stacks-block-height
            })
          )
          (var-set next-inspection-id (+ inspection-id u1))
          (ok inspection-id)
        )
      ERR_NOT_FOUND
    )
  )
)

;; Complete inspection
(define-public (complete-inspection 
  (inspection-id uint)
  (findings (string-ascii 1000))
  (photos-hash (optional (string-ascii 64)))
)
  (begin
    (asserts! (is-authorized-inspector tx-sender) ERR_UNAUTHORIZED)
    (match (map-get? inspections { inspection-id: inspection-id })
      inspection-data
        (begin
          (asserts! (is-eq (get inspector inspection-data) tx-sender) ERR_UNAUTHORIZED)
          (map-set inspections
            { inspection-id: inspection-id }
            (merge inspection-data {
              completed-date: (some stacks-block-height),
              findings: findings,
              status: STATUS_INSPECTED,
              photos-hash: photos-hash
            })
          )
          (match (map-get? violations { violation-id: (get violation-id inspection-data) })
            violation-data
              (ok (map-set violations
                { violation-id: (get violation-id inspection-data) }
                (merge violation-data {
                  status: STATUS_INSPECTED,
                  updated-at: stacks-block-height
                })
              ))
            ERR_NOT_FOUND
          )
        )
      ERR_NOT_FOUND
    )
  )
)

;; Issue citation
(define-public (issue-citation
  (violation-id uint)
  (citation-number (string-ascii 50))
  (fine-amount uint)
  (due-date uint)
)
  (let (
    (citation-id (var-get next-citation-id))
  )
    (asserts! (is-authorized-inspector tx-sender) ERR_UNAUTHORIZED)
    (match (map-get? violations { violation-id: violation-id })
      violation-data
        (begin
          (map-set citations
            { citation-id: citation-id }
            {
              violation-id: violation-id,
              citation-number: citation-number,
              fine-amount: fine-amount,
              due-date: due-date,
              issued-by: tx-sender,
              issued-at: stacks-block-height,
              paid: false,
              paid-at: none
            }
          )
          (map-set violations
            { violation-id: violation-id }
            (merge violation-data {
              status: STATUS_CITED,
              updated-at: stacks-block-height
            })
          )
          (var-set next-citation-id (+ citation-id u1))
          (ok citation-id)
        )
      ERR_NOT_FOUND
    )
  )
)

;; Pay citation
(define-public (pay-citation (citation-id uint))
  (match (map-get? citations { citation-id: citation-id })
    citation-data
      (begin
        (asserts! (not (get paid citation-data)) ERR_INVALID_STATUS)
        (ok (map-set citations
          { citation-id: citation-id }
          (merge citation-data {
            paid: true,
            paid-at: (some stacks-block-height)
          })
        ))
      )
    ERR_NOT_FOUND
  )
)

;; Update violation status
(define-public (update-violation-status (violation-id uint) (new-status uint))
  (begin
    (asserts! (or (is-contract-owner) (is-authorized-inspector tx-sender)) ERR_UNAUTHORIZED)
    (asserts! (is-valid-status new-status) ERR_INVALID_STATUS)
    (match (map-get? violations { violation-id: violation-id })
      violation-data
        (ok (map-set violations
          { violation-id: violation-id }
          (merge violation-data {
            status: new-status,
            updated-at: stacks-block-height
          })
        ))
      ERR_NOT_FOUND
    )
  )
)

;; Read-only functions

;; Get violation details
(define-read-only (get-violation (violation-id uint))
  (map-get? violations { violation-id: violation-id })
)

;; Get inspection details
(define-read-only (get-inspection (inspection-id uint))
  (map-get? inspections { inspection-id: inspection-id })
)

;; Get citation details
(define-read-only (get-citation (citation-id uint))
  (map-get? citations { citation-id: citation-id })
)

;; Get inspector details
(define-read-only (get-inspector (inspector principal))
  (map-get? inspectors { inspector: inspector })
)

;; Get property violations
(define-read-only (get-property-violations (property-address (string-ascii 200)))
  (map-get? property-violations { property-address: property-address })
)

;; Get next violation ID
(define-read-only (get-next-violation-id)
  (var-get next-violation-id)
)

;; Get violation count
(define-read-only (get-violation-count)
  (- (var-get next-violation-id) u1)
)
