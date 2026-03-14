;; title: art_conservation_lab_registry
;; version: 1.0.0
;; summary: Smart contract for Art Conservation Lab Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-DATA u400)

(define-map labs
  { lab-id: uint }
  { name: (string-ascii 100), owner: principal, specialization: (string-ascii 50), created-at: uint, active: bool }
)

(define-map lab-certifications
  { lab-id: uint, cert-id: uint }
  { cert-name: (string-ascii 50), issuer: (string-ascii 50), expiry-block: uint }
)

(define-map artwork-submissions
  { submission-id: uint }
  { lab-id: uint, artwork-title: (string-ascii 100), submitter: principal, status: (string-ascii 20), received-at: uint }
)

(define-data-var lab-counter uint u0)
(define-data-var submission-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-public (register-lab (name (string-ascii 100)) (specialization (string-ascii 50)))
  (let ((lab-id (+ (var-get lab-counter) u1)))
    (if (> (len name) u0)
      (begin
        (map-set labs
          { lab-id: lab-id }
          { name: name, owner: tx-sender, specialization: specialization, created-at: burn-block-height, active: true }
        )
        (var-set lab-counter lab-id)
        (ok lab-id)
      )
      (err ERR-INVALID-DATA)
    )
  )
)

(define-public (add-certification (lab-id uint) (cert-name (string-ascii 50)) (issuer (string-ascii 50)) (expiry-blocks uint))
  (let ((lab (map-get? labs { lab-id: lab-id })))
    (if (is-some lab)
      (if (is-eq tx-sender (get owner (unwrap! lab (err ERR-NOT-FOUND))))
        (let ((cert-id (+ lab-id u1)))
          (map-set lab-certifications
            { lab-id: lab-id, cert-id: cert-id }
            { cert-name: cert-name, issuer: issuer, expiry-block: (+ burn-block-height expiry-blocks) }
          )
          (ok cert-id)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (submit-artwork (lab-id uint) (artwork-title (string-ascii 100)))
  (let ((submission-id (+ (var-get submission-counter) u1)))
    (if (is-some (map-get? labs { lab-id: lab-id }))
      (begin
        (map-set artwork-submissions
          { submission-id: submission-id }
          { lab-id: lab-id, artwork-title: artwork-title, submitter: tx-sender, status: "received", received-at: burn-block-height }
        )
        (var-set submission-counter submission-id)
        (ok submission-id)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-submission-status (submission-id uint) (new-status (string-ascii 20)))
  (let ((submission (map-get? artwork-submissions { submission-id: submission-id })))
    (if (is-some submission)
      (let ((sub (unwrap! submission (err ERR-NOT-FOUND)))
            (lab (map-get? labs { lab-id: (get lab-id sub) })))
        (if (and (is-some lab) (is-eq tx-sender (get owner (unwrap! lab (err ERR-NOT-FOUND)))))
          (begin
            (map-set artwork-submissions
              { submission-id: submission-id }
              (merge sub { status: new-status })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-lab (lab-id uint))
  (let ((lab (map-get? labs { lab-id: lab-id })))
    (if (is-some lab)
      (if (is-eq tx-sender (get owner (unwrap! lab (err ERR-NOT-FOUND))))
        (begin
          (map-set labs { lab-id: lab-id } (merge (unwrap! lab (err ERR-NOT-FOUND)) { active: false }))
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-lab (lab-id uint))
  (map-get? labs { lab-id: lab-id })
)

(define-read-only (get-submission (submission-id uint))
  (map-get? artwork-submissions { submission-id: submission-id })
)

(define-read-only (get-lab-certification (lab-id uint) (cert-id uint))
  (map-get? lab-certifications { lab-id: lab-id, cert-id: cert-id })
)
