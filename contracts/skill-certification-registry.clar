;; title: skill-certification-registry
;; version: 1.0.0
;; summary: Manages competency-based skill assessment and professional certification
;; description: Coordinates skill verification, certification issuance, portfolio management,
;;              and career development tracking

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-not-verified (err u105))

;; data vars
(define-data-var certification-nonce uint u0)
(define-data-var assessment-nonce uint u0)
(define-data-var portfolio-nonce uint u0)
(define-data-var skill-standard-nonce uint u0)

;; data maps

;; Professionals
(define-map professionals
  principal
  {
    name: (string-ascii 50),
    profession: (string-ascii 100),
    registered-at: uint,
    certifications-earned: uint,
    assessments-passed: uint,
    portfolio-items: uint,
    verified: bool
  }
)

;; Certifications
(define-map certifications
  uint
  {
    cert-name: (string-ascii 100),
    skill-area: (string-ascii 100),
    recipient: principal,
    issuer: principal,
    issue-date: uint,
    expiry-date: uint,
    level: (string-ascii 20),
    score: uint,
    valid: bool
  }
)

;; Skill assessments
(define-map skill-assessments
  uint
  {
    assessment-name: (string-ascii 100),
    skill-area: (string-ascii 100),
    candidate: principal,
    assessor: principal,
    date: uint,
    score: uint,
    max-score: uint,
    passed: bool,
    feedback: (string-utf8 300)
  }
)

;; Portfolio items
(define-map portfolio-items
  uint
  {
    title: (string-ascii 100),
    description: (string-utf8 400),
    owner: principal,
    skill-demonstrated: (string-ascii 100),
    created-at: uint,
    verified: bool,
    verifier: (optional principal)
  }
)

;; Skill standards
(define-map skill-standards
  uint
  {
    skill-name: (string-ascii 100),
    industry: (string-ascii 50),
    level: (string-ascii 20),
    requirements: (string-utf8 400),
    assessment-criteria: (string-utf8 300),
    active: bool
  }
)

;; Mentorship relationships
(define-map mentorships
  { mentor: principal, mentee: principal }
  { started-at: uint, active: bool, sessions-completed: uint }
)

;; Assessor authorization
(define-map authorized-assessors
  principal
  { authorized: bool, specialization: (string-ascii 100), assessments-conducted: uint }
)

;; public functions

;; Register as professional
(define-public (register-professional (name (string-ascii 50)) (profession (string-ascii 100)))
  (let ((professional tx-sender))
    (asserts! (is-none (map-get? professionals professional)) err-already-exists)
    (ok (map-set professionals professional {
      name: name,
      profession: profession,
      registered-at: stacks-block-height,
      certifications-earned: u0,
      assessments-passed: u0,
      portfolio-items: u0,
      verified: false
    }))
  )
)

;; Authorize assessor
(define-public (authorize-assessor (assessor principal) (specialization (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (ok (map-set authorized-assessors assessor
      { authorized: true, specialization: specialization, assessments-conducted: u0 }))
  )
)

;; Create skill assessment
(define-public (create-skill-assessment
    (assessment-name (string-ascii 100))
    (skill-area (string-ascii 100))
    (candidate principal)
    (score uint)
    (max-score uint)
    (passed bool)
    (feedback (string-utf8 300)))
  (let
    (
      (assessment-id (var-get assessment-nonce))
      (assessor tx-sender)
      (assessor-auth (unwrap! (map-get? authorized-assessors assessor) err-unauthorized))
      (professional-data (unwrap! (map-get? professionals candidate) err-not-found))
    )
    (asserts! (get authorized assessor-auth) err-unauthorized)
    (map-set skill-assessments assessment-id {
      assessment-name: assessment-name,
      skill-area: skill-area,
      candidate: candidate,
      assessor: assessor,
      date: stacks-block-height,
      score: score,
      max-score: max-score,
      passed: passed,
      feedback: feedback
    })
    (if passed
      (map-set professionals candidate
        (merge professional-data
          { assessments-passed: (+ (get assessments-passed professional-data) u1) }))
      true)
    (map-set authorized-assessors assessor
      (merge assessor-auth
        { assessments-conducted: (+ (get assessments-conducted assessor-auth) u1) }))
    (var-set assessment-nonce (+ assessment-id u1))
    (ok assessment-id)
  )
)

;; Issue certification
(define-public (issue-certification
    (cert-name (string-ascii 100))
    (skill-area (string-ascii 100))
    (recipient principal)
    (expiry-blocks uint)
    (level (string-ascii 20))
    (score uint))
  (let
    (
      (cert-id (var-get certification-nonce))
      (issuer tx-sender)
      (issuer-auth (unwrap! (map-get? authorized-assessors issuer) err-unauthorized))
      (professional-data (unwrap! (map-get? professionals recipient) err-not-found))
    )
    (asserts! (get authorized issuer-auth) err-unauthorized)
    (map-set certifications cert-id {
      cert-name: cert-name,
      skill-area: skill-area,
      recipient: recipient,
      issuer: issuer,
      issue-date: stacks-block-height,
      expiry-date: (+ stacks-block-height expiry-blocks),
      level: level,
      score: score,
      valid: true
    })
    (map-set professionals recipient
      (merge professional-data
        { certifications-earned: (+ (get certifications-earned professional-data) u1) }))
    (var-set certification-nonce (+ cert-id u1))
    (ok cert-id)
  )
)

;; Add portfolio item
(define-public (add-portfolio-item
    (title (string-ascii 100))
    (description (string-utf8 400))
    (skill-demonstrated (string-ascii 100)))
  (let
    (
      (portfolio-id (var-get portfolio-nonce))
      (owner tx-sender)
      (professional-data (unwrap! (map-get? professionals owner) err-unauthorized))
    )
    (map-set portfolio-items portfolio-id {
      title: title,
      description: description,
      owner: owner,
      skill-demonstrated: skill-demonstrated,
      created-at: stacks-block-height,
      verified: false,
      verifier: none
    })
    (map-set professionals owner
      (merge professional-data
        { portfolio-items: (+ (get portfolio-items professional-data) u1) }))
    (var-set portfolio-nonce (+ portfolio-id u1))
    (ok portfolio-id)
  )
)

;; Verify portfolio item
(define-public (verify-portfolio-item (portfolio-id uint))
  (let
    (
      (item (unwrap! (map-get? portfolio-items portfolio-id) err-not-found))
      (verifier tx-sender)
      (verifier-auth (unwrap! (map-get? authorized-assessors verifier) err-unauthorized))
    )
    (asserts! (get authorized verifier-auth) err-unauthorized)
    (ok (map-set portfolio-items portfolio-id
      (merge item { verified: true, verifier: (some verifier) })))
  )
)

;; Create skill standard
(define-public (create-skill-standard
    (skill-name (string-ascii 100))
    (industry (string-ascii 50))
    (level (string-ascii 20))
    (requirements (string-utf8 400))
    (assessment-criteria (string-utf8 300)))
  (let
    (
      (standard-id (var-get skill-standard-nonce))
    )
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (map-set skill-standards standard-id {
      skill-name: skill-name,
      industry: industry,
      level: level,
      requirements: requirements,
      assessment-criteria: assessment-criteria,
      active: true
    })
    (var-set skill-standard-nonce (+ standard-id u1))
    (ok standard-id)
  )
)

;; Establish mentorship
(define-public (establish-mentorship (mentee principal))
  (let
    (
      (mentor tx-sender)
    )
    (asserts! (is-some (map-get? professionals mentor)) err-unauthorized)
    (asserts! (is-some (map-get? professionals mentee)) err-not-found)
    (ok (map-set mentorships { mentor: mentor, mentee: mentee }
      { started-at: stacks-block-height, active: true, sessions-completed: u0 }))
  )
)

;; Update mentorship progress
(define-public (update-mentorship-progress (mentee principal))
  (let
    (
      (mentor tx-sender)
      (mentorship (unwrap! (map-get? mentorships { mentor: mentor, mentee: mentee }) err-not-found))
    )
    (ok (map-set mentorships { mentor: mentor, mentee: mentee }
      (merge mentorship
        { sessions-completed: (+ (get sessions-completed mentorship) u1) })))
  )
)

;; Revoke certification
(define-public (revoke-certification (cert-id uint))
  (let
    (
      (cert (unwrap! (map-get? certifications cert-id) err-not-found))
    )
    (asserts! (is-eq (get issuer cert) tx-sender) err-unauthorized)
    (ok (map-set certifications cert-id (merge cert { valid: false })))
  )
)

;; read only functions

(define-read-only (get-professional (professional principal))
  (map-get? professionals professional)
)

(define-read-only (get-certification (cert-id uint))
  (map-get? certifications cert-id)
)

(define-read-only (get-skill-assessment (assessment-id uint))
  (map-get? skill-assessments assessment-id)
)

(define-read-only (get-portfolio-item (portfolio-id uint))
  (map-get? portfolio-items portfolio-id)
)

(define-read-only (get-skill-standard (standard-id uint))
  (map-get? skill-standards standard-id)
)

(define-read-only (get-mentorship (mentor principal) (mentee principal))
  (map-get? mentorships { mentor: mentor, mentee: mentee })
)

(define-read-only (get-assessor-status (assessor principal))
  (map-get? authorized-assessors assessor)
)

(define-read-only (get-certification-count)
  (ok (var-get certification-nonce))
)

(define-read-only (get-assessment-count)
  (ok (var-get assessment-nonce))
)

(define-read-only (get-portfolio-count)
  (ok (var-get portfolio-nonce))
)
