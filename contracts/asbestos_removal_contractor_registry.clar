;; title: asbestos_removal_contractor_registry
;; version: 1.0.0
;; summary: Smart contract for Asbestos Removal Contractor Registry

;; Error constants
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-REGISTERED u409)
(define-constant ERR-INVALID-LICENSE u400)

;; Data structures
(define-map contractors
  { contractor-id: principal }
  {
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    certification-level: uint,
    registered-at: uint,
    is-active: bool,
    projects-completed: uint
  }
)

(define-map project-history
  { contractor-id: principal, project-id: uint }
  {
    project-name: (string-ascii 100),
    completion-date: uint,
    project-status: (string-ascii 20)
  }
)

(define-data-var registry-owner principal tx-sender)
(define-data-var total-contractors uint u0)

;; Register a new contractor
(define-public (register-contractor (name (string-ascii 100)) (license-number (string-ascii 50)) (cert-level uint))
  (let ((contractor-exists (map-get? contractors { contractor-id: tx-sender })))
    (if (is-some contractor-exists)
      (err ERR-ALREADY-REGISTERED)
      (begin
        (map-set contractors
          { contractor-id: tx-sender }
          {
            name: name,
            license-number: license-number,
            certification-level: cert-level,
            registered-at: burn-block-height,
            is-active: true,
            projects-completed: u0
          }
        )
        (var-set total-contractors (+ (var-get total-contractors) u1))
        (ok true)
      )
    )
  )
)

;; Record completed project
(define-public (record-project-completion (project-id uint) (project-name (string-ascii 100)) (status (string-ascii 20)))
  (let ((contractor (map-get? contractors { contractor-id: tx-sender })))
    (if (is-none contractor)
      (err ERR-NOT-FOUND)
      (begin
        (map-set project-history
          { contractor-id: tx-sender, project-id: project-id }
          {
            project-name: project-name,
            completion-date: burn-block-height,
            project-status: status
          }
        )
        (let ((current-contractor (unwrap! contractor (err ERR-NOT-FOUND))))
          (map-set contractors
            { contractor-id: tx-sender }
            (merge current-contractor { projects-completed: (+ (get projects-completed current-contractor) u1) })
          )
        )
        (ok true)
      )
    )
  )
)

;; Deactivate contractor license
(define-public (deactivate-contractor (target principal))
  (if (not (is-eq tx-sender (var-get registry-owner)))
    (err ERR-UNAUTHORIZED)
    (let ((contractor (map-get? contractors { contractor-id: target })))
      (if (is-none contractor)
        (err ERR-NOT-FOUND)
        (begin
          (let ((current-contractor (unwrap! contractor (err ERR-NOT-FOUND))))
            (map-set contractors
              { contractor-id: target }
              (merge current-contractor { is-active: false })
            )
          )
          (ok true)
        )
      )
    )
  )
)

;; Update certification level (admin only)
(define-public (update-certification-level (target principal) (new-level uint))
  (if (not (is-eq tx-sender (var-get registry-owner)))
    (err ERR-UNAUTHORIZED)
    (let ((contractor (map-get? contractors { contractor-id: target })))
      (if (is-none contractor)
        (err ERR-NOT-FOUND)
        (begin
          (let ((current-contractor (unwrap! contractor (err ERR-NOT-FOUND))))
            (map-set contractors
              { contractor-id: target }
              (merge current-contractor { certification-level: new-level })
            )
          )
          (ok true)
        )
      )
    )
  )
)

;; Query contractor details
(define-read-only (get-contractor (contractor-id principal))
  (map-get? contractors { contractor-id: contractor-id })
)

;; Query project history
(define-read-only (get-project-details (contractor-id principal) (project-id uint))
  (map-get? project-history { contractor-id: contractor-id, project-id: project-id })
)

;; Get total registered contractors
(define-read-only (get-total-contractors)
  (ok (var-get total-contractors))
)
