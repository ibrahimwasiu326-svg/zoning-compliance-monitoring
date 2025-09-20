;; Zoning Compliance Monitoring System
;; Manages land use permits, violation detection, and enforcement actions

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-PERMIT (err u101))
(define-constant ERR-NOT-FOUND (err u102))
(define-constant ERR-ALREADY-EXISTS (err u103))
(define-constant ERR-INVALID-STATUS (err u104))
(define-constant ERR-APPEAL-EXPIRED (err u105))

;; Data variables
(define-data-var zoning-authority principal tx-sender)
(define-data-var next-permit-id uint u1)
(define-data-var next-violation-id uint u1)

;; Permit statuses
(define-constant STATUS-PENDING u0)
(define-constant STATUS-APPROVED u1)
(define-constant STATUS-REJECTED u2)
(define-constant STATUS-EXPIRED u3)
(define-constant STATUS-SUSPENDED u4)

;; Violation statuses
(define-constant VIOLATION-REPORTED u0)
(define-constant VIOLATION-INVESTIGATING u1)
(define-constant VIOLATION-CONFIRMED u2)
(define-constant VIOLATION-RESOLVED u3)
(define-constant VIOLATION-DISMISSED u4)

;; Zone types
(define-constant ZONE-RESIDENTIAL u1)
(define-constant ZONE-COMMERCIAL u2)
(define-constant ZONE-INDUSTRIAL u3)
(define-constant ZONE-MIXED u4)
(define-constant ZONE-AGRICULTURAL u5)

;; Data maps
(define-map land-permits
  { permit-id: uint }
  {
    property-owner: principal,
    property-address: (string-ascii 200),
    zone-type: uint,
    land-use: (string-ascii 100),
    permit-type: (string-ascii 50),
    status: uint,
    issued-at: uint,
    expires-at: uint,
    conditions: (string-ascii 500)
  }
)

(define-map zoning-violations
  { violation-id: uint }
  {
    property-address: (string-ascii 200),
    violation-type: (string-ascii 100),
    description: (string-ascii 500),
    reporter: principal,
    status: uint,
    reported-at: uint,
    investigated-at: (optional uint),
    fine-amount: uint,
    resolved-at: (optional uint)
  }
)

(define-map property-zones
  { address: (string-ascii 200) }
  {
    zone-type: uint,
    zoning-restrictions: (string-ascii 300),
    max-height: uint,
    max-density: uint,
    setback-requirements: (string-ascii 100)
  }
)

(define-map enforcement-actions
  { action-id: uint }
  {
    violation-id: uint,
    action-type: (string-ascii 50),
    description: (string-ascii 300),
    fine-amount: uint,
    deadline: uint,
    completed: bool,
    officer: principal
  }
)

(define-map appeals
  { appeal-id: uint }
  {
    violation-id: uint,
    appellant: principal,
    appeal-reason: (string-ascii 500),
    submitted-at: uint,
    status: uint,
    decision: (optional (string-ascii 300))
  }
)

(define-map authorized-inspectors
  { inspector: principal }
  { authorized: bool, badge-number: (string-ascii 20) }
)

;; Public functions
(define-public (apply-for-permit (property-address (string-ascii 200)) (zone-type uint) (land-use (string-ascii 100)) (permit-type (string-ascii 50)) (duration-blocks uint))
  (let
    (
      (permit-id (var-get next-permit-id))
      (zone-info (map-get? property-zones { address: property-address }))
    )
    (asserts! (<= zone-type ZONE-AGRICULTURAL) ERR-INVALID-PERMIT)
    (asserts! (>= zone-type ZONE-RESIDENTIAL) ERR-INVALID-PERMIT)
    (asserts! (> (len property-address) u0) ERR-INVALID-PERMIT)
    (asserts! (> (len land-use) u0) ERR-INVALID-PERMIT)
    
    ;; Check if zone type matches property zoning if exists
    (match zone-info
      some-zone (asserts! (is-eq (get zone-type some-zone) zone-type) ERR-INVALID-PERMIT)
      true ;; No existing zone info, allow any zone type
    )
    
    ;; Create permit application
    (map-set land-permits
      { permit-id: permit-id }
      {
        property-owner: tx-sender,
        property-address: property-address,
        zone-type: zone-type,
        land-use: land-use,
        permit-type: permit-type,
        status: STATUS-PENDING,
        issued-at: stacks-block-height,
        expires-at: (+ stacks-block-height duration-blocks),
        conditions: ""
      }
    )
    
    ;; Increment permit ID
    (var-set next-permit-id (+ permit-id u1))
    
    (ok permit-id)
  )
)

(define-public (process-permit (permit-id uint) (approve bool) (conditions (string-ascii 500)))
  (let
    (
      (permit (unwrap! (map-get? land-permits { permit-id: permit-id }) ERR-NOT-FOUND))
      (new-status (if approve STATUS-APPROVED STATUS-REJECTED))
    )
    (asserts! (is-authorized-inspector tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status permit) STATUS-PENDING) ERR-INVALID-STATUS)
    
    ;; Update permit status
    (map-set land-permits
      { permit-id: permit-id }
      (merge permit {
        status: new-status,
        conditions: conditions
      })
    )
    
    (ok new-status)
  )
)

(define-public (report-violation (property-address (string-ascii 200)) (violation-type (string-ascii 100)) (description (string-ascii 500)))
  (let
    (
      (violation-id (var-get next-violation-id))
    )
    (asserts! (> (len property-address) u0) ERR-INVALID-PERMIT)
    (asserts! (> (len violation-type) u0) ERR-INVALID-PERMIT)
    (asserts! (> (len description) u0) ERR-INVALID-PERMIT)
    
    ;; Create violation report
    (map-set zoning-violations
      { violation-id: violation-id }
      {
        property-address: property-address,
        violation-type: violation-type,
        description: description,
        reporter: tx-sender,
        status: VIOLATION-REPORTED,
        reported-at: stacks-block-height,
        investigated-at: none,
        fine-amount: u0,
        resolved-at: none
      }
    )
    
    ;; Increment violation ID
    (var-set next-violation-id (+ violation-id u1))
    
    (ok violation-id)
  )
)

(define-public (investigate-violation (violation-id uint) (confirmed bool) (fine-amount uint))
  (let
    (
      (violation (unwrap! (map-get? zoning-violations { violation-id: violation-id }) ERR-NOT-FOUND))
      (new-status (if confirmed VIOLATION-CONFIRMED VIOLATION-DISMISSED))
    )
    (asserts! (is-authorized-inspector tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status violation) VIOLATION-REPORTED) ERR-INVALID-STATUS)
    
    ;; Update violation status
    (map-set zoning-violations
      { violation-id: violation-id }
      (merge violation {
        status: new-status,
        investigated-at: (some stacks-block-height),
        fine-amount: fine-amount
      })
    )
    
    (ok new-status)
  )
)

(define-public (create-enforcement-action (violation-id uint) (action-type (string-ascii 50)) (description (string-ascii 300)) (fine-amount uint) (deadline-blocks uint))
  (let
    (
      (action-id violation-id) ;; Use same ID for simplicity
      (violation (unwrap! (map-get? zoning-violations { violation-id: violation-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-authorized-inspector tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status violation) VIOLATION-CONFIRMED) ERR-INVALID-STATUS)
    
    ;; Create enforcement action
    (map-set enforcement-actions
      { action-id: action-id }
      {
        violation-id: violation-id,
        action-type: action-type,
        description: description,
        fine-amount: fine-amount,
        deadline: (+ stacks-block-height deadline-blocks),
        completed: false,
        officer: tx-sender
      }
    )
    
    (ok action-id)
  )
)

(define-public (submit-appeal (violation-id uint) (appeal-reason (string-ascii 500)))
  (let
    (
      (appeal-id violation-id) ;; Use same ID for simplicity
      (violation (unwrap! (map-get? zoning-violations { violation-id: violation-id }) ERR-NOT-FOUND))
    )
    (asserts! (>= (get status violation) VIOLATION-CONFIRMED) ERR-INVALID-STATUS)
    (asserts! (> (len appeal-reason) u0) ERR-INVALID-PERMIT)
    
    ;; Create appeal
    (map-set appeals
      { appeal-id: appeal-id }
      {
        violation-id: violation-id,
        appellant: tx-sender,
        appeal-reason: appeal-reason,
        submitted-at: stacks-block-height,
        status: STATUS-PENDING,
        decision: none
      }
    )
    
    (ok appeal-id)
  )
)

(define-public (process-appeal (appeal-id uint) (approve bool) (decision-text (string-ascii 300)))
  (let
    (
      (appeal (unwrap! (map-get? appeals { appeal-id: appeal-id }) ERR-NOT-FOUND))
      (new-status (if approve STATUS-APPROVED STATUS-REJECTED))
    )
    (asserts! (is-eq tx-sender (var-get zoning-authority)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status appeal) STATUS-PENDING) ERR-INVALID-STATUS)
    
    ;; Update appeal status
    (map-set appeals
      { appeal-id: appeal-id }
      (merge appeal {
        status: new-status,
        decision: (some decision-text)
      })
    )
    
    (ok new-status)
  )
)

(define-public (set-property-zoning (address (string-ascii 200)) (zone-type uint) (restrictions (string-ascii 300)) (max-height uint) (max-density uint) (setbacks (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender (var-get zoning-authority)) ERR-NOT-AUTHORIZED)
    (asserts! (<= zone-type ZONE-AGRICULTURAL) ERR-INVALID-PERMIT)
    (asserts! (>= zone-type ZONE-RESIDENTIAL) ERR-INVALID-PERMIT)
    
    (map-set property-zones
      { address: address }
      {
        zone-type: zone-type,
        zoning-restrictions: restrictions,
        max-height: max-height,
        max-density: max-density,
        setback-requirements: setbacks
      }
    )
    
    (ok true)
  )
)

(define-public (authorize-inspector (inspector principal) (badge-number (string-ascii 20)))
  (begin
    (asserts! (is-eq tx-sender (var-get zoning-authority)) ERR-NOT-AUTHORIZED)
    (map-set authorized-inspectors
      { inspector: inspector }
      { authorized: true, badge-number: badge-number }
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-permit (permit-id uint))
  (map-get? land-permits { permit-id: permit-id })
)

(define-read-only (get-violation (violation-id uint))
  (map-get? zoning-violations { violation-id: violation-id })
)

(define-read-only (get-property-zoning (address (string-ascii 200)))
  (map-get? property-zones { address: address })
)

(define-read-only (get-enforcement-action (action-id uint))
  (map-get? enforcement-actions { action-id: action-id })
)

(define-read-only (get-appeal (appeal-id uint))
  (map-get? appeals { appeal-id: appeal-id })
)

(define-read-only (is-authorized-inspector (user principal))
  (match (map-get? authorized-inspectors { inspector: user })
    some-auth (get authorized some-auth)
    false
  )
)

(define-read-only (is-permit-valid (permit-id uint))
  (match (map-get? land-permits { permit-id: permit-id })
    some-permit (and (is-eq (get status some-permit) STATUS-APPROVED) (< stacks-block-height (get expires-at some-permit)))
    false
  )
)
