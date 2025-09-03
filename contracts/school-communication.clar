
;; title: school-communication
;; version: 1.0.0
;; summary: A comprehensive parent-teacher communication system with attendance, grades, behavior tracking, and conference scheduling
;; description: Smart contract for managing school communications including student attendance, grade reporting, behavioral notes, and conference scheduling between parents and teachers

;; constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-STUDENT-NOT-FOUND (err u101))
(define-constant ERR-INVALID-DATE (err u102))
(define-constant ERR-CONFERENCE-NOT-FOUND (err u103))
(define-constant ERR-INVALID-GRADE (err u104))
(define-constant ERR-ALREADY-EXISTS (err u105))

(define-constant CONTRACT-OWNER tx-sender)

;; data vars
(define-data-var student-counter uint u0)
(define-data-var conference-counter uint u0)

;; data maps

;; Student registry: maps student-id to student info
(define-map students
  { student-id: uint }
  {
    name: (string-ascii 50),
    parent: principal,
    teacher: principal,
    grade-level: uint,
    active: bool
  }
)

;; Attendance records: maps (student-id, date) to attendance status
(define-map attendance-records
  { student-id: uint, date: uint }
  {
    present: bool,
    tardy: bool,
    excused: bool,
    notes: (string-ascii 200),
    recorded-by: principal,
    timestamp: uint
  }
)

;; Grade records: maps (student-id, subject, date) to grade info
(define-map grade-records
  { student-id: uint, subject: (string-ascii 30), assignment: (string-ascii 50) }
  {
    grade: uint,
    max-points: uint,
    percentage: uint,
    date: uint,
    teacher: principal,
    comments: (string-ascii 300)
  }
)

;; Behavioral notes: maps (student-id, note-id) to behavior info
(define-map behavioral-notes
  { student-id: uint, note-id: uint }
  {
    note-type: (string-ascii 20), ;; "positive", "concern", "incident"
    description: (string-ascii 500),
    date: uint,
    teacher: principal,
    parent-notified: bool,
    follow-up-required: bool
  }
)

;; Conference scheduling: maps conference-id to meeting info
(define-map conferences
  { conference-id: uint }
  {
    student-id: uint,
    parent: principal,
    teacher: principal,
    scheduled-date: uint,
    duration-minutes: uint,
    topic: (string-ascii 100),
    status: (string-ascii 20), ;; "scheduled", "completed", "cancelled"
    notes: (string-ascii 500)
  }
)

;; Authorization mapping: who can access what student data
(define-map authorizations
  { principal: principal, student-id: uint }
  { authorized: bool }
)

;; public functions

;; Register a new student
(define-public (register-student (name (string-ascii 50)) (parent principal) (teacher principal) (grade-level uint))
  (let ((student-id (+ (var-get student-counter) u1)))
    (asserts! (or (is-eq tx-sender CONTRACT-OWNER) (is-eq tx-sender teacher)) ERR-NOT-AUTHORIZED)
    (asserts! (<= grade-level u12) ERR-INVALID-GRADE)
    (map-set students
      { student-id: student-id }
      {
        name: name,
        parent: parent,
        teacher: teacher,
        grade-level: grade-level,
        active: true
      }
    )
    ;; Authorize parent and teacher to access this student's data
    (map-set authorizations { principal: parent, student-id: student-id } { authorized: true })
    (map-set authorizations { principal: teacher, student-id: student-id } { authorized: true })
    (var-set student-counter student-id)
    (ok student-id)
  )
)

;; Record attendance for a student
(define-public (record-attendance (student-id uint) (date uint) (present bool) (tardy bool) (excused bool) (notes (string-ascii 200)))
  (let ((student (unwrap! (map-get? students { student-id: student-id }) ERR-STUDENT-NOT-FOUND)))
    (asserts! (is-authorized-for-student tx-sender student-id) ERR-NOT-AUTHORIZED)
    (asserts! (> date u0) ERR-INVALID-DATE)
    (map-set attendance-records
      { student-id: student-id, date: date }
      {
        present: present,
        tardy: tardy,
        excused: excused,
        notes: notes,
        recorded-by: tx-sender,
        timestamp: stacks-block-height
      }
    )
    (ok true)
  )
)

;; Record a grade for a student
(define-public (record-grade (student-id uint) (subject (string-ascii 30)) (assignment (string-ascii 50)) (grade uint) (max-points uint) (comments (string-ascii 300)))
  (let 
    (
      (student (unwrap! (map-get? students { student-id: student-id }) ERR-STUDENT-NOT-FOUND))
      (percentage (if (> max-points u0) (/ (* grade u100) max-points) u0))
    )
    (asserts! (is-authorized-for-student tx-sender student-id) ERR-NOT-AUTHORIZED)
    (asserts! (<= grade max-points) ERR-INVALID-GRADE)
    (map-set grade-records
      { student-id: student-id, subject: subject, assignment: assignment }
      {
        grade: grade,
        max-points: max-points,
        percentage: percentage,
        date: stacks-block-height,
        teacher: tx-sender,
        comments: comments
      }
    )
    (ok true)
  )
)

;; Add a behavioral note
(define-public (add-behavioral-note (student-id uint) (note-type (string-ascii 20)) (description (string-ascii 500)) (follow-up-required bool))
  (let 
    (
      (student (unwrap! (map-get? students { student-id: student-id }) ERR-STUDENT-NOT-FOUND))
      (note-id stacks-block-height) ;; Use stacks block height as unique note ID
    )
    (asserts! (is-authorized-for-student tx-sender student-id) ERR-NOT-AUTHORIZED)
    (map-set behavioral-notes
      { student-id: student-id, note-id: note-id }
      {
        note-type: note-type,
        description: description,
        date: stacks-block-height,
        teacher: tx-sender,
        parent-notified: false,
        follow-up-required: follow-up-required
      }
    )
    (ok note-id)
  )
)

;; Schedule a parent-teacher conference
(define-public (schedule-conference (student-id uint) (scheduled-date uint) (duration-minutes uint) (topic (string-ascii 100)))
  (let 
    (
      (student (unwrap! (map-get? students { student-id: student-id }) ERR-STUDENT-NOT-FOUND))
      (conference-id (+ (var-get conference-counter) u1))
    )
    (asserts! (is-authorized-for-student tx-sender student-id) ERR-NOT-AUTHORIZED)
    (asserts! (> scheduled-date stacks-block-height) ERR-INVALID-DATE)
    (map-set conferences
      { conference-id: conference-id }
      {
        student-id: student-id,
        parent: (get parent student),
        teacher: (get teacher student),
        scheduled-date: scheduled-date,
        duration-minutes: duration-minutes,
        topic: topic,
        status: "scheduled",
        notes: ""
      }
    )
    (var-set conference-counter conference-id)
    (ok conference-id)
  )
)

;; Update conference status and add notes
(define-public (update-conference (conference-id uint) (status (string-ascii 20)) (notes (string-ascii 500)))
  (let ((conference (unwrap! (map-get? conferences { conference-id: conference-id }) ERR-CONFERENCE-NOT-FOUND)))
    (asserts! (or (is-eq tx-sender (get parent conference)) (is-eq tx-sender (get teacher conference))) ERR-NOT-AUTHORIZED)
    (map-set conferences
      { conference-id: conference-id }
      (merge conference { status: status, notes: notes })
    )
    (ok true)
  )
)

;; Mark behavioral note as parent-notified
(define-public (mark-parent-notified (student-id uint) (note-id uint))
  (let ((note (unwrap! (map-get? behavioral-notes { student-id: student-id, note-id: note-id }) ERR-STUDENT-NOT-FOUND)))
    (asserts! (is-authorized-for-student tx-sender student-id) ERR-NOT-AUTHORIZED)
    (map-set behavioral-notes
      { student-id: student-id, note-id: note-id }
      (merge note { parent-notified: true })
    )
    (ok true)
  )
)

;; read only functions

;; Get student information
(define-read-only (get-student (student-id uint))
  (map-get? students { student-id: student-id })
)

;; Get attendance record for a specific date
(define-read-only (get-attendance (student-id uint) (date uint))
  (map-get? attendance-records { student-id: student-id, date: date })
)

;; Get grade record for a specific assignment
(define-read-only (get-grade (student-id uint) (subject (string-ascii 30)) (assignment (string-ascii 50)))
  (map-get? grade-records { student-id: student-id, subject: subject, assignment: assignment })
)

;; Get behavioral note
(define-read-only (get-behavioral-note (student-id uint) (note-id uint))
  (map-get? behavioral-notes { student-id: student-id, note-id: note-id })
)

;; Get conference information
(define-read-only (get-conference (conference-id uint))
  (map-get? conferences { conference-id: conference-id })
)

;; Check if a principal is authorized for a student
(define-read-only (is-authorized-for-student (principal principal) (student-id uint))
  (default-to false (get authorized (map-get? authorizations { principal: principal, student-id: student-id })))
)

;; Get current student counter
(define-read-only (get-student-counter)
  (var-get student-counter)
)

;; Get current conference counter
(define-read-only (get-conference-counter)
  (var-get conference-counter)
)

