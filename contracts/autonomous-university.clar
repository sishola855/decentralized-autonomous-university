;; Autonomous University
;; Manages course creation, student enrollment, payment distribution, governance voting, and credentials

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-data (err u103))
(define-constant err-already-enrolled (err u104))

(define-data-var course-id-nonce uint u0)
(define-data-var credential-id-nonce uint u0)
(define-data-var total-revenue uint u0)

(define-map courses uint {
    instructor: principal, title: (string-ascii 100), description: (string-utf8 300),
    price: uint, duration-blocks: uint, active: bool, total-enrolled: uint
})

(define-map enrollments { student: principal, course-id: uint } {
    enrolled-at: uint, completed: bool, grade: (optional uint)
})

(define-map credentials uint {
    student: principal, course-id: uint, issued-at: uint, grade: uint
})

(define-map governance-tokens principal uint)

(define-map instructors principal {
    registered: bool, courses-taught: uint, total-earnings: uint
})

(define-public (register-instructor)
    (begin
        (map-set instructors tx-sender { registered: true, courses-taught: u0, total-earnings: u0 })
        (map-set governance-tokens tx-sender u100)
        (ok true)
    )
)

(define-public (create-course (title (string-ascii 100)) (description (string-utf8 300))
                              (price uint) (duration-blocks uint))
    (let ((new-id (+ (var-get course-id-nonce) u1))
          (instructor-data (unwrap! (map-get? instructors tx-sender) err-unauthorized)))
        (asserts! (get registered instructor-data) err-unauthorized)
        (asserts! (> price u0) err-invalid-data)
        (map-set courses new-id {
            instructor: tx-sender, title: title, description: description,
            price: price, duration-blocks: duration-blocks, active: true, total-enrolled: u0
        })
        (map-set instructors tx-sender (merge instructor-data {
            courses-taught: (+ (get courses-taught instructor-data) u1)
        }))
        (var-set course-id-nonce new-id)
        (ok new-id)
    )
)

(define-public (enroll-in-course (course-id uint))
    (let ((course (unwrap! (map-get? courses course-id) err-not-found))
          (price (get price course))
          (instructor (get instructor course))
          (instructor-data (unwrap! (map-get? instructors instructor) err-not-found))
          (instructor-share (/ (* price u80) u100)))
        (asserts! (get active course) err-invalid-data)
        (asserts! (is-none (map-get? enrollments { student: tx-sender, course-id: course-id })) err-already-enrolled)
        (try! (stx-transfer? price tx-sender (as-contract tx-sender)))
        (try! (as-contract (stx-transfer? instructor-share tx-sender instructor)))
        (map-set enrollments { student: tx-sender, course-id: course-id } {
            enrolled-at: block-height, completed: false, grade: none
        })
        (map-set courses course-id (merge course { total-enrolled: (+ (get total-enrolled course) u1) }))
        (map-set instructors instructor (merge instructor-data {
            total-earnings: (+ (get total-earnings instructor-data) instructor-share)
        }))
        (map-set governance-tokens tx-sender (+ (default-to u0 (map-get? governance-tokens tx-sender)) u10))
        (var-set total-revenue (+ (var-get total-revenue) price))
        (ok true)
    )
)

(define-public (issue-credential (student principal) (course-id uint) (grade uint))
    (let ((course (unwrap! (map-get? courses course-id) err-not-found))
          (enrollment (unwrap! (map-get? enrollments { student: student, course-id: course-id }) err-not-found))
          (new-cred-id (+ (var-get credential-id-nonce) u1)))
        (asserts! (is-eq tx-sender (get instructor course)) err-unauthorized)
        (asserts! (not (get completed enrollment)) err-invalid-data)
        (map-set credentials new-cred-id {
            student: student, course-id: course-id, issued-at: block-height, grade: grade
        })
        (map-set enrollments { student: student, course-id: course-id } (merge enrollment {
            completed: true, grade: (some grade)
        }))
        (var-set credential-id-nonce new-cred-id)
        (ok new-cred-id)
    )
)

(define-read-only (get-course (course-id uint))
    (ok (map-get? courses course-id))
)

(define-read-only (get-enrollment (student principal) (course-id uint))
    (ok (map-get? enrollments { student: student, course-id: course-id }))
)

(define-read-only (get-credential (credential-id uint))
    (ok (map-get? credentials credential-id))
)

(define-read-only (get-governance-tokens (user principal))
    (ok (default-to u0 (map-get? governance-tokens user)))
)

(define-read-only (get-total-revenue)
    (ok (var-get total-revenue))
)
