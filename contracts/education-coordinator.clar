;; title: education-coordinator
;; Adult Education Coordination Smart Contract
;; Manages continuing education with course scheduling, employer partnerships, 
;; skill certification, and career advancement tracking for working adults

;; Error constants
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_COURSE_NOT_FOUND (err u101))
(define-constant ERR_STUDENT_NOT_FOUND (err u102))
(define-constant ERR_EMPLOYER_NOT_FOUND (err u103))
(define-constant ERR_ALREADY_ENROLLED (err u104))
(define-constant ERR_INVALID_SCHEDULE (err u105))
(define-constant ERR_INSUFFICIENT_CREDITS (err u106))
(define-constant ERR_INVALID_SCORE (err u107))
(define-constant ERR_CERTIFICATION_EXISTS (err u108))

;; Contract owner
(define-constant CONTRACT_OWNER tx-sender)

;; Data maps for courses
(define-map courses
  { course-id: uint }
  {
    title: (string-ascii 100),
    instructor: principal,
    schedule: (string-ascii 50),
    max-students: uint,
    enrolled-count: uint,
    credits: uint,
    skill-category: (string-ascii 50),
    active: bool
  }
)

;; Data maps for student profiles
(define-map students
  { student: principal }
  {
    name: (string-ascii 50),
    employer: (optional principal),
    total-credits: uint,
    active-enrollments: uint,
    career-level: uint
  }
)

;; Data maps for course enrollments
(define-map enrollments
  { student: principal, course-id: uint }
  {
    enrollment-date: uint,
    completion-status: (string-ascii 20),
    final-score: (optional uint),
    credits-earned: uint
  }
)

;; Data maps for employer partnerships
(define-map employers
  { employer: principal }
  {
    company-name: (string-ascii 100),
    sponsored-courses: uint,
    employee-count: uint,
    partnership-level: uint
  }
)

;; Data maps for skill certifications
(define-map certifications
  { student: principal, skill: (string-ascii 50) }
  {
    certification-date: uint,
    level: uint,
    verified-by: principal,
    expires: (optional uint)
  }
)

;; Data vars for counters
(define-data-var next-course-id uint u1)
(define-data-var total-students uint u0)
(define-data-var total-courses uint u0)
(define-data-var total-employers uint u0)

;; Private functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT_OWNER)
)

(define-private (course-exists (course-id uint))
  (is-some (map-get? courses { course-id: course-id }))
)

(define-private (student-exists (student principal))
  (is-some (map-get? students { student: student }))
)

(define-private (calculate-career-level (credits uint))
  (if (>= credits u100)
    u4  ;; Senior level
    (if (>= credits u60)
      u3  ;; Advanced level
      (if (>= credits u30)
        u2  ;; Intermediate level
        u1  ;; Entry level
      )
    )
  )
)

;; Public functions for course management
(define-public (create-course 
    (title (string-ascii 100))
    (instructor principal)
    (schedule (string-ascii 50))
    (max-students uint)
    (credits uint)
    (skill-category (string-ascii 50))
  )
  (let (
    (course-id (var-get next-course-id))
  )
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (asserts! (> max-students u0) ERR_INVALID_SCHEDULE)
    (asserts! (> credits u0) ERR_INVALID_SCHEDULE)
    
    (map-set courses
      { course-id: course-id }
      {
        title: title,
        instructor: instructor,
        schedule: schedule,
        max-students: max-students,
        enrolled-count: u0,
        credits: credits,
        skill-category: skill-category,
        active: true
      }
    )
    
    (var-set next-course-id (+ course-id u1))
    (var-set total-courses (+ (var-get total-courses) u1))
    (ok course-id)
  )
)

;; Student registration and profile management
(define-public (register-student 
    (name (string-ascii 50))
    (employer (optional principal))
  )
  (let (
    (student tx-sender)
  )
    (asserts! (is-none (map-get? students { student: student })) ERR_ALREADY_ENROLLED)
    
    (map-set students
      { student: student }
      {
        name: name,
        employer: employer,
        total-credits: u0,
        active-enrollments: u0,
        career-level: u1
      }
    )
    
    (var-set total-students (+ (var-get total-students) u1))
    (ok true)
  )
)

;; Course enrollment
(define-public (enroll-in-course (course-id uint))
  (let (
    (student tx-sender)
    (course (unwrap! (map-get? courses { course-id: course-id }) ERR_COURSE_NOT_FOUND))
    (student-profile (unwrap! (map-get? students { student: student }) ERR_STUDENT_NOT_FOUND))
  )
    (asserts! (get active course) ERR_COURSE_NOT_FOUND)
    (asserts! (< (get enrolled-count course) (get max-students course)) ERR_INVALID_SCHEDULE)
    (asserts! (is-none (map-get? enrollments { student: student, course-id: course-id })) ERR_ALREADY_ENROLLED)
    
    ;; Create enrollment record
    (map-set enrollments
      { student: student, course-id: course-id }
      {
        enrollment-date: stacks-block-height,
        completion-status: "enrolled",
        final-score: none,
        credits-earned: u0
      }
    )
    
    ;; Update course enrollment count
    (map-set courses
      { course-id: course-id }
      (merge course { enrolled-count: (+ (get enrolled-count course) u1) })
    )
    
    ;; Update student active enrollments
    (map-set students
      { student: student }
      (merge student-profile { active-enrollments: (+ (get active-enrollments student-profile) u1) })
    )
    
    (ok true)
  )
)

;; Complete course and award credits
(define-public (complete-course (student principal) (course-id uint) (final-score uint))
  (let (
    (course (unwrap! (map-get? courses { course-id: course-id }) ERR_COURSE_NOT_FOUND))
    (enrollment (unwrap! (map-get? enrollments { student: student, course-id: course-id }) ERR_STUDENT_NOT_FOUND))
    (student-profile (unwrap! (map-get? students { student: student }) ERR_STUDENT_NOT_FOUND))
    (credits-to-award (if (>= final-score u70) (get credits course) u0))
  )
    (asserts! (or (is-eq tx-sender (get instructor course)) (is-contract-owner)) ERR_NOT_AUTHORIZED)
    (asserts! (<= final-score u100) ERR_INVALID_SCORE)
    
    ;; Update enrollment record
    (map-set enrollments
      { student: student, course-id: course-id }
      (merge enrollment {
        completion-status: (if (>= final-score u70) "completed" "failed"),
        final-score: (some final-score),
        credits-earned: credits-to-award
      })
    )
    
    ;; Update student profile
    (let (
      (new-total-credits (+ (get total-credits student-profile) credits-to-award))
    )
      (map-set students
        { student: student }
        (merge student-profile {
          total-credits: new-total-credits,
          active-enrollments: (- (get active-enrollments student-profile) u1),
          career-level: (calculate-career-level new-total-credits)
        })
      )
    )
    
    (ok credits-to-award)
  )
)

;; Employer partnership functions
(define-public (register-employer (company-name (string-ascii 100)))
  (let (
    (employer tx-sender)
  )
    (asserts! (is-none (map-get? employers { employer: employer })) ERR_ALREADY_ENROLLED)
    
    (map-set employers
      { employer: employer }
      {
        company-name: company-name,
        sponsored-courses: u0,
        employee-count: u0,
        partnership-level: u1
      }
    )
    
    (var-set total-employers (+ (var-get total-employers) u1))
    (ok true)
  )
)

;; Skill certification
(define-public (award-certification 
    (student principal)
    (skill (string-ascii 50))
    (level uint)
    (expires (optional uint))
  )
  (let (
    (student-profile (unwrap! (map-get? students { student: student }) ERR_STUDENT_NOT_FOUND))
  )
    (asserts! (or (is-contract-owner) (>= (get career-level student-profile) u2)) ERR_NOT_AUTHORIZED)
    (asserts! (is-none (map-get? certifications { student: student, skill: skill })) ERR_CERTIFICATION_EXISTS)
    (asserts! (and (>= level u1) (<= level u5)) ERR_INVALID_SCORE)
    
    (map-set certifications
      { student: student, skill: skill }
      {
        certification-date: stacks-block-height,
        level: level,
        verified-by: tx-sender,
        expires: expires
      }
    )
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-course (course-id uint))
  (map-get? courses { course-id: course-id })
)

(define-read-only (get-student-profile (student principal))
  (map-get? students { student: student })
)

(define-read-only (get-enrollment (student principal) (course-id uint))
  (map-get? enrollments { student: student, course-id: course-id })
)

(define-read-only (get-employer (employer principal))
  (map-get? employers { employer: employer })
)

(define-read-only (get-certification (student principal) (skill (string-ascii 50)))
  (map-get? certifications { student: student, skill: skill })
)

(define-read-only (get-contract-stats)
  {
    total-students: (var-get total-students),
    total-courses: (var-get total-courses),
    total-employers: (var-get total-employers),
    next-course-id: (var-get next-course-id)
  }
)
