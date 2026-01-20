(define-map drivers
  { driver-id: uint }
  {
    driver-name: (string-ascii 100),
    tenure-years: uint,
    satisfaction-score: uint,
    employment-status: (string-ascii 20),
    registered-date: uint
  }
)

(define-map satisfaction-surveys
  { survey-id: uint }
  {
    driver-id: uint,
    survey-date: uint,
    work-life-score: uint,
    compensation-satisfaction: uint,
    management-score: uint,
    overall-satisfaction: uint
  }
)

(define-map compensation-records
  { compensation-id: uint }
  {
    driver-id: uint,
    base-salary: uint,
    bonus-performance: uint,
    benefits-value: uint,
    last-review-date: uint
  }
)

(define-map career-development
  { development-id: uint }
  {
    driver-id: uint,
    training-program: (string-ascii 100),
    certification-level: (string-ascii 50),
    promotion-eligible: bool,
    next-milestone: (string-ascii 100)
  }
)

(define-map engagement-activities
  { activity-id: uint }
  {
    driver-id: uint,
    activity-type: (string-ascii 50),
    participation-date: uint,
    engagement-points: uint,
    activity-status: (string-ascii 20)
  }
)

(define-data-var driver-counter uint u0)
(define-data-var survey-counter uint u0)
(define-data-var compensation-counter uint u0)
(define-data-var development-counter uint u0)
(define-data-var activity-counter uint u0)

(define-public (register-driver (name (string-ascii 100)) (tenure uint))
  (let ((driver-id (+ (var-get driver-counter) u1)))
    (map-insert drivers
      { driver-id: driver-id }
      {
        driver-name: name,
        tenure-years: tenure,
        satisfaction-score: u0,
        employment-status: "active",
        registered-date: u0
      }
    )
    (var-set driver-counter driver-id)
    (ok driver-id)
  )
)

(define-public (submit-satisfaction-survey (driver-id uint) (work-life uint) (compensation uint) (management uint))
  (let ((survey-id (+ (var-get survey-counter) u1)))
    (if (and (<= work-life u100) (<= compensation u100) (<= management u100))
      (match (map-get? drivers { driver-id: driver-id })
        driver (begin
          (let ((overall (/ (+ work-life (+ compensation management)) u3)))
            (map-insert satisfaction-surveys
              { survey-id: survey-id }
              {
                driver-id: driver-id,
                survey-date: u0,
                work-life-score: work-life,
                compensation-satisfaction: compensation,
                management-score: management,
                overall-satisfaction: overall
              }
            )
            (map-set drivers
              { driver-id: driver-id }
              (merge driver { satisfaction-score: overall })
            )
            (var-set survey-counter survey-id)
            (ok survey-id)
          )
        )
        (err ERR_DRIVER_NOT_FOUND)
      )
      (err ERR_INVALID_SCORE)
    )
  )
)

(define-public (update-compensation (driver-id uint) (base uint) (bonus uint) (benefits uint))
  (let ((compensation-id (+ (var-get compensation-counter) u1)))
    (match (map-get? drivers { driver-id: driver-id })
      driver (begin
        (map-insert compensation-records
          { compensation-id: compensation-id }
          {
            driver-id: driver-id,
            base-salary: base,
            bonus-performance: bonus,
            benefits-value: benefits,
            last-review-date: u0
          }
        )
        (var-set compensation-counter compensation-id)
        (ok compensation-id)
      )
      (err ERR_DRIVER_NOT_FOUND)
    )
  )
)

(define-public (create-development-plan (driver-id uint) (program (string-ascii 100)) (certification (string-ascii 50)) (milestone (string-ascii 100)))
  (let ((development-id (+ (var-get development-counter) u1)))
    (match (map-get? drivers { driver-id: driver-id })
      driver (begin
        (map-insert career-development
          { development-id: development-id }
          {
            driver-id: driver-id,
            training-program: program,
            certification-level: certification,
            promotion-eligible: false,
            next-milestone: milestone
          }
        )
        (var-set development-counter development-id)
        (ok development-id)
      )
      (err ERR_DRIVER_NOT_FOUND)
    )
  )
)

(define-public (mark-promotion-eligible (development-id uint))
  (match (map-get? career-development { development-id: development-id })
    development (begin
      (map-set career-development
        { development-id: development-id }
        (merge development { promotion-eligible: true })
      )
      (ok true)
    )
    (err ERR_DEVELOPMENT_NOT_FOUND)
  )
)

(define-public (record-engagement-activity (driver-id uint) (activity-type (string-ascii 50)) (points uint))
  (let ((activity-id (+ (var-get activity-counter) u1)))
    (match (map-get? drivers { driver-id: driver-id })
      driver (begin
        (map-insert engagement-activities
          { activity-id: activity-id }
          {
            driver-id: driver-id,
            activity-type: activity-type,
            participation-date: u0,
            engagement-points: points,
            activity-status: "completed"
          }
        )
        (var-set activity-counter activity-id)
        (ok activity-id)
      )
      (err ERR_DRIVER_NOT_FOUND)
    )
  )
)

(define-public (update-driver-status (driver-id uint) (new-status (string-ascii 20)))
  (match (map-get? drivers { driver-id: driver-id })
    driver (begin
      (map-set drivers
        { driver-id: driver-id }
        (merge driver { employment-status: new-status })
      )
      (ok true)
    )
    (err ERR_DRIVER_NOT_FOUND)
  )
)

(define-read-only (get-driver (driver-id uint))
  (map-get? drivers { driver-id: driver-id })
)

(define-read-only (get-survey (survey-id uint))
  (map-get? satisfaction-surveys { survey-id: survey-id })
)

(define-read-only (get-compensation (compensation-id uint))
  (map-get? compensation-records { compensation-id: compensation-id })
)

(define-read-only (get-development (development-id uint))
  (map-get? career-development { development-id: development-id })
)

(define-read-only (get-activity (activity-id uint))
  (map-get? engagement-activities { activity-id: activity-id })
)

(define-constant ERR_DRIVER_NOT_FOUND (err u1))
(define-constant ERR_DEVELOPMENT_NOT_FOUND (err u2))
(define-constant ERR_INVALID_SCORE (err u3))
