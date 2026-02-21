;; title: building_inspection_permit_system
;; version: 1.0.0
;; summary: Smart contract for Building Inspection Permit System

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-EXPIRED u410)

(define-constant CONTRACT-OWNER tx-sender)
(define-constant PERMIT-VALIDITY-BLOCKS u52560)

(define-data-var next-permit-id uint u0)
(define-data-var total-inspections uint u0)

(define-map permits
  { permit-id: uint }
  {
    property-address: (string-ascii 100),
    owner: principal,
    issue-date: uint,
    status: (string-ascii 20),
    inspector: principal,
    last-inspection-block: uint
  }
)

(define-map inspection-records
  { record-id: uint }
  {
    permit-id: uint,
    inspection-date: uint,
    inspector: principal,
    findings: (string-ascii 500),
    passed: bool
  }
)

(define-map inspector-registry
  { inspector-address: principal }
  { approved: bool, license-number: (string-ascii 50) }
)

(define-read-only (get-permit (permit-id uint))
  (map-get? permits { permit-id: permit-id })
)

(define-read-only (get-inspection-record (record-id uint))
  (map-get? inspection-records { record-id: record-id })
)

(define-read-only (is-inspector-approved (inspector principal))
  (match (map-get? inspector-registry { inspector-address: inspector })
    inspector-data (get approved inspector-data)
    false
  )
)

(define-public (register-inspector (license-number (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (map-set inspector-registry
      { inspector-address: tx-sender }
      { approved: true, license-number: license-number }
    )
    (ok true)
  )
)

(define-public (issue-permit (property-address (string-ascii 100)) (owner principal))
  (let ((new-id (var-get next-permit-id)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (map-set permits
      { permit-id: new-id }
      {
        property-address: property-address,
        owner: owner,
        issue-date: burn-block-height,
        status: "active",
        inspector: tx-sender,
        last-inspection-block: burn-block-height
      }
    )
    (var-set next-permit-id (+ new-id u1))
    (ok new-id)
  )
)

(define-public (submit-inspection (permit-id uint) (findings (string-ascii 500)) (passed bool))
  (let ((permit (map-get? permits { permit-id: permit-id })))
    (asserts! (is-some permit) (err ERR-NOT-FOUND))
    (asserts! (is-inspector-approved tx-sender) (err ERR-UNAUTHORIZED))
    (let ((current-permit (unwrap! permit (err ERR-NOT-FOUND))))
      (let ((record-id (var-get total-inspections)))
        (map-set inspection-records
          { record-id: record-id }
          {
            permit-id: permit-id,
            inspection-date: burn-block-height,
            inspector: tx-sender,
            findings: findings,
            passed: passed
          }
        )
        (map-set permits
          { permit-id: permit-id }
          (merge current-permit { last-inspection-block: burn-block-height, status: (if passed "passed" "failed") })
        )
        (var-set total-inspections (+ record-id u1))
        (ok record-id)
      )
    )
  )
)

(define-public (renew-permit (permit-id uint))
  (let ((permit (map-get? permits { permit-id: permit-id })))
    (asserts! (is-some permit) (err ERR-NOT-FOUND))
    (let ((current-permit (unwrap! permit (err ERR-NOT-FOUND))))
      (asserts! (is-eq (get owner current-permit) tx-sender) (err ERR-UNAUTHORIZED))
      (map-set permits
        { permit-id: permit-id }
        (merge current-permit { issue-date: burn-block-height, status: "active" })
      )
      (ok true)
    )
  )
)

(define-public (revoke-permit (permit-id uint))
  (let ((permit (map-get? permits { permit-id: permit-id })))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (asserts! (is-some permit) (err ERR-NOT-FOUND))
    (let ((current-permit (unwrap! permit (err ERR-NOT-FOUND))))
      (map-set permits
        { permit-id: permit-id }
        (merge current-permit { status: "revoked" })
      )
      (ok true)
    )
  )
)
