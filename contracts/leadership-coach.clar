(define-data-var admin principal tx-sender)

(define-map executive-coaches
  { coach-id: uint }
  {
    name: (string-ascii 128),
    expertise-areas: (string-ascii 200),
    certification-year: uint,
    active: bool,
    client-count: uint
  })

(define-map leadership-programs
  { program-id: uint }
  {
    title: (string-ascii 150),
    coach-id: uint,
    focus-area: (string-ascii 100),
    duration-weeks: uint,
    max-participants: uint,
    participant-count: uint
  })

(define-map executive-participants
  { participant-id: uint, program-id: uint }
  {
    name: (string-ascii 128),
    position-level: (string-ascii 100),
    enrollment-date: uint,
    progress-score: uint,
    completion-status: (string-ascii 50)
  })

(define-map strategic-goals
  { goal-id: uint }
  {
    executive-id: uint,
    goal-description: (string-ascii 300),
    target-completion: uint,
    progress-percentage: uint,
    status: (string-ascii 50)
  })

(define-map succession-plans
  { plan-id: uint }
  {
    current-leader: (string-ascii 128),
    successor-candidates: (string-ascii 300),
    readiness-score: uint,
    transition-timeline: uint
  })

(define-data-var next-coach-id uint u0)
(define-data-var next-program-id uint u0)
(define-data-var next-goal-id uint u0)
(define-data-var next-plan-id uint u0)

(define-public (register-executive-coach (name (string-ascii 128)) (expertise (string-ascii 200)) (cert-year uint))
  (let ((coach-id (var-get next-coach-id)))
    (begin
      (asserts! (is-eq tx-sender (var-get admin)) (err u101))
      (map-set executive-coaches
        { coach-id: coach-id }
        {
          name: name,
          expertise-areas: expertise,
          certification-year: cert-year,
          active: true,
          client-count: u0
        })
      (var-set next-coach-id (+ coach-id u1))
      (ok coach-id))))

(define-public (create-leadership-program (title (string-ascii 150)) (coach-id uint) (focus (string-ascii 100)) (weeks uint) (max-part uint))
  (let ((program-id (var-get next-program-id)))
    (begin
      (asserts! (is-eq tx-sender (var-get admin)) (err u101))
      (asserts! (is-some (map-get? executive-coaches { coach-id: coach-id })) (err u102))
      (asserts! (> weeks u0) (err u103))
      (map-set leadership-programs
        { program-id: program-id }
        {
          title: title,
          coach-id: coach-id,
          focus-area: focus,
          duration-weeks: weeks,
          max-participants: max-part,
          participant-count: u0
        })
      (var-set next-program-id (+ program-id u1))
      (ok program-id))))

(define-public (enroll-executive (participant-id uint) (program-id uint) (name (string-ascii 128)) (position (string-ascii 100)))
  (begin
    (asserts! (is-some (map-get? leadership-programs { program-id: program-id })) (err u104))
    (map-set executive-participants
      { participant-id: participant-id, program-id: program-id }
      {
        name: name,
        position-level: position,
        enrollment-date: u0,
        progress-score: u0,
        completion-status: "ENROLLED"
      })
    (ok true)))

(define-public (update-participant-progress (participant-id uint) (program-id uint) (score uint) (status (string-ascii 50)))
  (begin
    (asserts! (<= score u100) (err u105))
    (match (map-get? executive-participants { participant-id: participant-id, program-id: program-id })
      participant (begin
        (map-set executive-participants
          { participant-id: participant-id, program-id: program-id }
          (merge participant { progress-score: score, completion-status: status }))
        (ok true))
      (err u106))))

(define-public (set-strategic-goal (goal-id uint) (exec-id uint) (description (string-ascii 300)) (target uint) (progress uint))
  (let ((goal-id-new (var-get next-goal-id)))
    (begin
      (asserts! (is-eq tx-sender (var-get admin)) (err u101))
      (asserts! (<= progress u100) (err u107))
      (map-set strategic-goals
        { goal-id: goal-id-new }
        {
          executive-id: exec-id,
          goal-description: description,
          target-completion: target,
          progress-percentage: progress,
          status: "ACTIVE"
        })
      (var-set next-goal-id (+ goal-id-new u1))
      (ok goal-id-new))))

(define-public (create-succession-plan (leader (string-ascii 128)) (candidates (string-ascii 300)) (readiness uint) (timeline uint))
  (let ((plan-id (var-get next-plan-id)))
    (begin
      (asserts! (is-eq tx-sender (var-get admin)) (err u101))
      (asserts! (<= readiness u100) (err u108))
      (map-set succession-plans
        { plan-id: plan-id }
        {
          current-leader: leader,
          successor-candidates: candidates,
          readiness-score: readiness,
          transition-timeline: timeline
        })
      (var-set next-plan-id (+ plan-id u1))
      (ok plan-id))))

(define-read-only (get-executive-coach (coach-id uint))
  (map-get? executive-coaches { coach-id: coach-id }))

(define-read-only (get-leadership-program (program-id uint))
  (map-get? leadership-programs { program-id: program-id }))

(define-read-only (get-participant-progress (participant-id uint) (program-id uint))
  (map-get? executive-participants { participant-id: participant-id, program-id: program-id }))

(define-read-only (get-strategic-goal (goal-id uint))
  (map-get? strategic-goals { goal-id: goal-id }))

(define-read-only (get-succession-plan (plan-id uint))
  (map-get? succession-plans { plan-id: plan-id }))

