;; title: urban_planning_permit_registry
;; version: 1.0.0
;; summary: Smart contract for Urban Planning Permit Registry

;; Error codes
(define-constant ERR-PERMIT-NOT-FOUND (err u100))
(define-constant ERR-UNAUTHORIZED (err u101))
(define-constant ERR-INVALID-STATUS (err u102))
(define-constant ERR-PERMIT-EXPIRED (err u103))
(define-constant ERR-DUPLICATE-PERMIT (err u104))
(define-constant ERR-INVALID-COORDINATES (err u105))

;; Data structures
(define-map permits
  { permit-id: uint }
  {
    applicant: principal,
    property-address: (string-ascii 256),
    latitude: int,
    longitude: int,
    permit-type: (string-ascii 64),
    status: (string-ascii 32),
    issue-date: uint,
    expiry-date: uint,
    description: (string-ascii 512),
    inspector: (optional principal),
    approved-date: (optional uint)
  }
)

(define-map permit-history
  { permit-id: uint, record-index: uint }
  {
    old-status: (string-ascii 32),
    new-status: (string-ascii 32),
    changed-by: principal,
    change-date: uint
  }
)

(define-map inspector-assignments
  { inspector: principal }
  {
    assigned-permits: uint,
    total-inspections: uint,
    active: bool
  }
)

(define-data-var next-permit-id uint u1)
(define-data-var admin principal tx-sender)
(define-data-var permit-validity-period uint u157680000)

;; Public function: Submit a new permit application
(define-public (submit-permit-application
  (property-address (string-ascii 256))
  (latitude int)
  (longitude int)
  (permit-type (string-ascii 64))
  (description (string-ascii 512))
  (validity-days uint)
)
  (let ((permit-id (var-get next-permit-id)))
    (asserts! (and (>= latitude -90) (<= latitude 90)) ERR-INVALID-COORDINATES)
    (asserts! (and (>= longitude -180) (<= longitude 180)) ERR-INVALID-COORDINATES)
    (asserts! (is-none (map-get? permits { permit-id: permit-id })) ERR-DUPLICATE-PERMIT)
    
    (map-set permits
      { permit-id: permit-id }
      {
        applicant: tx-sender,
        property-address: property-address,
        latitude: latitude,
        longitude: longitude,
        permit-type: permit-type,
        status: "pending",
        issue-date: burn-block-height,
        expiry-date: (+ burn-block-height (* validity-days u144)),
        description: description,
        inspector: none,
        approved-date: none
      }
    )
    
    (var-set next-permit-id (+ permit-id u1))
    (ok permit-id)
  )
)

;; Public function: Assign inspector to permit
(define-public (assign-inspector (permit-id uint) (inspector principal))
  (let ((permit (unwrap! (map-get? permits { permit-id: permit-id }) ERR-PERMIT-NOT-FOUND)))
    (asserts! (is-eq tx-sender (var-get admin)) ERR-UNAUTHORIZED)
    
    (map-set permits
      { permit-id: permit-id }
      (merge permit { inspector: (some inspector) })
    )
    
    (match (map-get? inspector-assignments { inspector: inspector })
      existing-assignment
      (map-set inspector-assignments
        { inspector: inspector }
        (merge existing-assignment { assigned-permits: (+ (get assigned-permits existing-assignment) u1) })
      )
      (map-set inspector-assignments
        { inspector: inspector }
        { assigned-permits: u1, total-inspections: u0, active: true }
      )
    )
    
    (ok true)
  )
)

;; Public function: Update permit status
(define-public (update-permit-status (permit-id uint) (new-status (string-ascii 32)))
  (let (
    (permit (unwrap! (map-get? permits { permit-id: permit-id }) ERR-PERMIT-NOT-FOUND))
    (current-height burn-block-height)
  )
    (asserts! (is-eq tx-sender (var-get admin)) ERR-UNAUTHORIZED)
    (asserts! (<= current-height (get expiry-date permit)) ERR-PERMIT-EXPIRED)
    
    (map-set permit-history
      { permit-id: permit-id, record-index: (+ (get total-inspections (default-to { assigned-permits: u0, total-inspections: u0, active: true } (map-get? inspector-assignments { inspector: (default-to tx-sender (get inspector permit)) }))) u1) }
      {
        old-status: (get status permit),
        new-status: new-status,
        changed-by: tx-sender,
        change-date: current-height
      }
    )
    
    (map-set permits
      { permit-id: permit-id }
      (merge permit { 
        status: new-status,
        approved-date: (if (is-eq new-status "approved") (some current-height) (get approved-date permit))
      })
    )
    
    (ok true)
  )
)

;; Public function: Approve permit
(define-public (approve-permit (permit-id uint))
  (let ((permit (unwrap! (map-get? permits { permit-id: permit-id }) ERR-PERMIT-NOT-FOUND)))
    (asserts! (is-eq tx-sender (var-get admin)) ERR-UNAUTHORIZED)
    (update-permit-status permit-id "approved")
  )
)

;; Public function: Reject permit with reason
(define-public (reject-permit (permit-id uint) (reason (string-ascii 256)))
  (let ((permit (unwrap! (map-get? permits { permit-id: permit-id }) ERR-PERMIT-NOT-FOUND)))
    (asserts! (is-eq tx-sender (var-get admin)) ERR-UNAUTHORIZED)
    (update-permit-status permit-id "rejected")
  )
)

;; Read-only function: Get permit details
(define-read-only (get-permit (permit-id uint))
  (map-get? permits { permit-id: permit-id })
)

;; Read-only function: Get permit status
(define-read-only (get-permit-status (permit-id uint))
  (match (map-get? permits { permit-id: permit-id })
    permit (ok (get status permit))
    ERR-PERMIT-NOT-FOUND
  )
)

;; Read-only function: Check permit validity
(define-read-only (is-permit-valid (permit-id uint))
  (match (map-get? permits { permit-id: permit-id })
    permit (ok (<= burn-block-height (get expiry-date permit)))
    ERR-PERMIT-NOT-FOUND
  )
)

;; Read-only function: Get permits by applicant
(define-read-only (get-applicant-permits (applicant principal))
  (ok (var-get next-permit-id))
)

;; Read-only function: Get inspector statistics
(define-read-only (get-inspector-stats (inspector principal))
  (map-get? inspector-assignments { inspector: inspector })
)
