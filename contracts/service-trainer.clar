(define-data-var admin principal tx-sender)

(define-map trainers
  { trainer-id: uint }
  {
    name: (string-ascii 128),
    specialization: (string-ascii 100),
    certification-level: (string-ascii 50),
    active: bool
  })

(define-map training-modules
  { module-id: uint }
  {
    title: (string-ascii 200),
    trainer-id: uint,
    difficulty: uint,
    completion-rate: uint,
    citizen-satisfaction: uint
  })

(define-map participant-progress
  { participant-id: uint, module-id: uint }
  {
    start-date: uint,
    completion-status: (string-ascii 50),
    score: uint,
    feedback: (string-ascii 300)
  })

(define-map training-outcomes
  { module-id: uint }
  {
    total-participants: uint,
    completed: uint,
    avg-satisfaction-score: uint,
    improvement-areas: (string-ascii 250)
  })

(define-data-var next-trainer-id uint u0)
(define-data-var next-module-id uint u0)
(define-data-var next-participant-id uint u0)

(define-public (register-trainer (name (string-ascii 128)) (specialization (string-ascii 100)) (certification (string-ascii 50)))
  (let ((trainer-id (var-get next-trainer-id)))
    (begin
      (map-set trainers
        { trainer-id: trainer-id }
        {
          name: name,
          specialization: specialization,
          certification-level: certification,
          active: true
        })
      (var-set next-trainer-id (+ trainer-id u1))
      (ok trainer-id))))

(define-public (create-training-module (title (string-ascii 200)) (trainer-id uint) (difficulty uint))
  (let ((module-id (var-get next-module-id)))
    (begin
      (asserts! (<= difficulty u5) (err u101))
      (asserts! (is-some (map-get? trainers { trainer-id: trainer-id })) (err u102))
      (map-set training-modules
        { module-id: module-id }
        {
          title: title,
          trainer-id: trainer-id,
          difficulty: difficulty,
          completion-rate: u0,
          citizen-satisfaction: u0
        })
      (map-set training-outcomes
        { module-id: module-id }
        {
          total-participants: u0,
          completed: u0,
          avg-satisfaction-score: u0,
          improvement-areas: ""
        })
      (var-set next-module-id (+ module-id u1))
      (ok module-id))))

(define-public (enroll-participant (participant-id uint) (module-id uint))
  (begin
    (asserts! (is-some (map-get? training-modules { module-id: module-id })) (err u103))
    (map-set participant-progress
      { participant-id: participant-id, module-id: module-id }
      {
        start-date: u0,
        completion-status: "ENROLLED",
        score: u0,
        feedback: ""
      })
    (match (map-get? training-outcomes { module-id: module-id })
      outcome (map-set training-outcomes
        { module-id: module-id }
        (merge outcome { total-participants: (+ (get total-participants outcome) u1) }))
      false)
    (ok true)))

(define-public (complete-module (participant-id uint) (module-id uint) (score uint) (satisfaction uint) (feedback (string-ascii 300)))
  (begin
    (asserts! (<= score u100) (err u104))
    (asserts! (<= satisfaction u5) (err u105))
    (match (map-get? participant-progress { participant-id: participant-id, module-id: module-id })
      progress (begin
        (map-set participant-progress
          { participant-id: participant-id, module-id: module-id }
          (merge progress { completion-status: "COMPLETED", score: score, feedback: feedback }))
        (match (map-get? training-outcomes { module-id: module-id })
          outcome (map-set training-outcomes
            { module-id: module-id }
            (merge outcome { completed: (+ (get completed outcome) u1) }))
          false)
        (ok true))
      (err u106))))

(define-public (update-trainer-status (trainer-id uint) (status bool))
  (begin
    (asserts! (is-eq tx-sender (var-get admin)) (err u107))
    (match (map-get? trainers { trainer-id: trainer-id })
      trainer (begin
        (map-set trainers
          { trainer-id: trainer-id }
          (merge trainer { active: status }))
        (ok true))
      (err u108))))

(define-read-only (get-trainer (trainer-id uint))
  (map-get? trainers { trainer-id: trainer-id }))

(define-read-only (get-module (module-id uint))
  (map-get? training-modules { module-id: module-id }))

(define-read-only (get-participant-progress (participant-id uint) (module-id uint))
  (map-get? participant-progress { participant-id: participant-id, module-id: module-id }))

(define-read-only (get-module-outcomes (module-id uint))
  (map-get? training-outcomes { module-id: module-id }))

