;; Adult Day Care Care Plan Coordination Contract
;; Manages individualized care plans and staff assignments

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-PLAN-NOT-FOUND (err u201))
(define-constant ERR-INVALID-INPUT (err u202))
(define-constant ERR-STAFF-NOT-FOUND (err u203))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Data structures
(define-map care-plans
  { plan-id: uint }
  {
    participant-id: uint,
    care-goals: (string-ascii 500),
    daily-activities: (string-ascii 500),
    dietary-requirements: (string-ascii 300),
    mobility-needs: (string-ascii 300),
    social-preferences: (string-ascii 300),
    created-date: uint,
    last-updated: uint,
    assigned-staff: uint
  }
)

(define-map staff-members
  { staff-id: uint }
  {
    name: (string-ascii 100),
    role: (string-ascii 50),
    certifications: (string-ascii 300),
    active: bool,
    assigned-participants: uint
  }
)

(define-map care-activities
  { activity-id: uint }
  {
    plan-id: uint,
    activity-name: (string-ascii 100),
    duration: uint,
    frequency: (string-ascii 50),
    notes: (string-ascii 300),
    completed: bool
  }
)

;; Data variables
(define-data-var next-plan-id uint u1)
(define-data-var next-staff-id uint u1)
(define-data-var next-activity-id uint u1)

;; Authorization check
(define-private (is-authorized (caller principal))
  (or (is-eq caller CONTRACT-OWNER)
      (is-eq caller tx-sender)))

;; Create care plan
(define-public (create-care-plan
  (participant-id uint)
  (care-goals (string-ascii 500))
  (daily-activities (string-ascii 500))
  (dietary-requirements (string-ascii 300))
  (mobility-needs (string-ascii 300))
  (social-preferences (string-ascii 300)))

  (let ((plan-id (var-get next-plan-id)))
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (> participant-id u0) ERR-INVALID-INPUT)
    (asserts! (> (len care-goals) u0) ERR-INVALID-INPUT)

    (map-set care-plans
      { plan-id: plan-id }
      {
        participant-id: participant-id,
        care-goals: care-goals,
        daily-activities: daily-activities,
        dietary-requirements: dietary-requirements,
        mobility-needs: mobility-needs,
        social-preferences: social-preferences,
        created-date: block-height,
        last-updated: block-height,
        assigned-staff: u0
      })

    (var-set next-plan-id (+ plan-id u1))
    (ok plan-id)))

;; Add staff member
(define-public (add-staff-member
  (name (string-ascii 100))
  (role (string-ascii 50))
  (certifications (string-ascii 300)))

  (let ((staff-id (var-get next-staff-id)))
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)
    (asserts! (> (len role) u0) ERR-INVALID-INPUT)

    (map-set staff-members
      { staff-id: staff-id }
      {
        name: name,
        role: role,
        certifications: certifications,
        active: true,
        assigned-participants: u0
      })

    (var-set next-staff-id (+ staff-id u1))
    (ok staff-id)))

;; Assign staff to care plan
(define-public (assign-staff-to-plan (plan-id uint) (staff-id uint))
  (let ((plan (unwrap! (map-get? care-plans { plan-id: plan-id }) ERR-PLAN-NOT-FOUND))
        (staff (unwrap! (map-get? staff-members { staff-id: staff-id }) ERR-STAFF-NOT-FOUND)))

    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (get active staff) ERR-STAFF-NOT-FOUND)

    (map-set care-plans
      { plan-id: plan-id }
      (merge plan { assigned-staff: staff-id, last-updated: block-height }))

    (map-set staff-members
      { staff-id: staff-id }
      (merge staff { assigned-participants: (+ (get assigned-participants staff) u1) }))

    (ok true)))

;; Add care activity
(define-public (add-care-activity
  (plan-id uint)
  (activity-name (string-ascii 100))
  (duration uint)
  (frequency (string-ascii 50))
  (notes (string-ascii 300)))

  (let ((activity-id (var-get next-activity-id)))
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? care-plans { plan-id: plan-id })) ERR-PLAN-NOT-FOUND)
    (asserts! (> (len activity-name) u0) ERR-INVALID-INPUT)
    (asserts! (> duration u0) ERR-INVALID-INPUT)

    (map-set care-activities
      { activity-id: activity-id }
      {
        plan-id: plan-id,
        activity-name: activity-name,
        duration: duration,
        frequency: frequency,
        notes: notes,
        completed: false
      })

    (var-set next-activity-id (+ activity-id u1))
    (ok activity-id)))

;; Mark activity as completed
(define-public (complete-activity (activity-id uint))
  (let ((activity (unwrap! (map-get? care-activities { activity-id: activity-id }) ERR-PLAN-NOT-FOUND)))
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)

    (map-set care-activities
      { activity-id: activity-id }
      (merge activity { completed: true }))

    (ok true)))

;; Read-only functions
(define-read-only (get-care-plan (plan-id uint))
  (map-get? care-plans { plan-id: plan-id }))

(define-read-only (get-staff-member (staff-id uint))
  (map-get? staff-members { staff-id: staff-id }))

(define-read-only (get-care-activity (activity-id uint))
  (map-get? care-activities { activity-id: activity-id }))
