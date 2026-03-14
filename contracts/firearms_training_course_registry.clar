;; title: firearms_training_course_registry
;; version: 1.0.0
;; summary: Smart contract for Firearms Training Course Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-COURSE-FULL u503)

(define-constant MAX-CAPACITY u50)
(define-constant COURSE-NAME-LENGTH u100)
(define-constant INSTRUCTOR-NAME-LENGTH u80)

(define-map courses
  { course-id: uint }
  {
    name: (string-ascii 100),
    instructor: principal,
    instructor-name: (string-ascii 80),
    capacity: uint,
    enrolled: uint,
    certification-level: (string-ascii 20),
    created-at: uint,
    active: bool
  }
)

(define-map course-enrollments
  { course-id: uint, student: principal }
  {
    enrolled-at: uint,
    completed: bool,
    certificate-issued: bool
  }
)

(define-map instructors
  { instructor: principal }
  {
    name: (string-ascii 80),
    courses-taught: uint,
    registered-at: uint,
    active: bool
  }
)

(define-data-var next-course-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-public (register-instructor (name (string-ascii 80)))
  (let ((instructor tx-sender))
    (if (is-none (map-get? instructors { instructor: instructor }))
      (begin
        (map-set instructors
          { instructor: instructor }
          {
            name: name,
            courses-taught: u0,
            registered-at: burn-block-height,
            active: true
          }
        )
        (ok true)
      )
      (err ERR-ALREADY-EXISTS)
    )
  )
)

(define-public (create-course (name (string-ascii 100)) (certification-level (string-ascii 20)))
  (let ((instructor tx-sender) (course-id (var-get next-course-id)))
    (match (map-get? instructors { instructor: instructor })
      instructor-data
      (begin
        (map-set courses
          { course-id: course-id }
          {
            name: name,
            instructor: instructor,
            instructor-name: (get name instructor-data),
            capacity: MAX-CAPACITY,
            enrolled: u0,
            certification-level: certification-level,
            created-at: burn-block-height,
            active: true
          }
        )
        (var-set next-course-id (+ course-id u1))
        (ok course-id)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (enroll-student (course-id uint))
  (let ((student tx-sender))
    (match (map-get? courses { course-id: course-id })
      course-data
      (if (>= (get enrolled course-data) (get capacity course-data))
        (err ERR-COURSE-FULL)
        (if (is-some (map-get? course-enrollments { course-id: course-id, student: student }))
          (err ERR-ALREADY-EXISTS)
          (begin
            (map-set course-enrollments
              { course-id: course-id, student: student }
              {
                enrolled-at: burn-block-height,
                completed: false,
                certificate-issued: false
              }
            )
            (map-set courses
              { course-id: course-id }
              (merge course-data { enrolled: (+ (get enrolled course-data) u1) })
            )
            (ok true)
          )
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (issue-certificate (course-id uint) (student principal))
  (match (map-get? courses { course-id: course-id })
    course-data
    (if (not (is-eq (get instructor course-data) tx-sender))
      (err ERR-UNAUTHORIZED)
      (match (map-get? course-enrollments { course-id: course-id, student: student })
        enrollment-data
        (begin
          (map-set course-enrollments
            { course-id: course-id, student: student }
            (merge enrollment-data { completed: true, certificate-issued: true })
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
    )
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-course-info (course-id uint))
  (map-get? courses { course-id: course-id })
)

(define-read-only (get-student-enrollment (course-id uint) (student principal))
  (map-get? course-enrollments { course-id: course-id, student: student })
)

(define-read-only (get-instructor-info (instructor principal))
  (map-get? instructors { instructor: instructor })
)
