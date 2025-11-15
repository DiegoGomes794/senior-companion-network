;; Senior Companion Coordinator  
;; Manages companion matching, visit scheduling, and wellness monitoring

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-input (err u104))

;; Visit status
(define-constant status-scheduled u1)
(define-constant status-completed u2)
(define-constant status-cancelled u3)

;; Data Variables
(define-data-var next-companion-id uint u1)
(define-data-var next-senior-id uint u1)
(define-data-var next-visit-id uint u1)
(define-data-var next-wellness-id uint u1)
(define-data-var total-visits uint u0)

;; Data Maps
(define-map companions
  principal
  {
    companion-id: uint,
    name: (string-ascii 50),
    verified: bool,
    total-visits: uint,
    rating: uint,
    rating-count: uint,
    registration-block: uint,
    active: bool
  }
)

(define-map companion-ids uint principal)

(define-map seniors
  principal
  {
    senior-id: uint,
    name: (string-ascii 50),
    interests: (string-ascii 100),
    total-visits: uint,
    registration-block: uint,
    family-contact: (optional principal)
  }
)

(define-map senior-ids uint principal)

(define-map visits
  uint
  {
    visit-id: uint,
    companion: principal,
    senior: principal,
    scheduled-time: uint,
    duration: uint,
    activity: (string-ascii 100),
    status: uint,
    visit-notes: (string-ascii 200),
    scheduled-block: uint,
    completed-block: uint
  }
)

(define-map wellness-reports
  uint
  {
    report-id: uint,
    senior: principal,
    reporter: principal,
    wellness-score: uint,
    notes: (string-ascii 200),
    report-block: uint,
    alert: bool
  }
)

(define-map companion-availability
  { companion: principal, time-slot: uint }
  bool
)

(define-map senior-companion-match
  { senior: principal, companion: principal }
  {
    match-score: uint,
    active: bool,
    total-visits: uint
  }
)

;; Read-only functions
(define-read-only (get-companion (companion principal))
  (map-get? companions companion)
)

(define-read-only (get-companion-by-id (id uint))
  (match (map-get? companion-ids id)
    companion-principal (map-get? companions companion-principal)
    none
  )
)

(define-read-only (get-senior (senior principal))
  (map-get? seniors senior)
)

(define-read-only (get-senior-by-id (id uint))
  (match (map-get? senior-ids id)
    senior-principal (map-get? seniors senior-principal)
    none
  )
)

(define-read-only (get-visit (visit-id uint))
  (map-get? visits visit-id)
)

(define-read-only (get-wellness-report (report-id uint))
  (map-get? wellness-reports report-id)
)

(define-read-only (get-companion-availability (companion principal) (time-slot uint))
  (ok (default-to false (map-get? companion-availability { companion: companion, time-slot: time-slot })))
)

(define-read-only (get-match (senior principal) (companion principal))
  (map-get? senior-companion-match { senior: senior, companion: companion })
)

(define-read-only (get-total-visits)
  (ok (var-get total-visits))
)

;; Public functions

;; Register as a companion
(define-public (register-companion (name (string-ascii 50)))
  (let
    (
      (companion-id (var-get next-companion-id))
      (companion tx-sender)
    )
    (asserts! (is-none (map-get? companions companion)) err-already-exists)
    (map-set companions
      companion
      {
        companion-id: companion-id,
        name: name,
        verified: false,
        total-visits: u0,
        rating: u0,
        rating-count: u0,
        registration-block: stacks-block-height,
        active: true
      }
    )
    (map-set companion-ids companion-id companion)
    (var-set next-companion-id (+ companion-id u1))
    (ok companion-id)
  )
)

;; Verify a companion
(define-public (verify-companion (companion principal))
  (let
    (
      (companion-data (unwrap! (map-get? companions companion) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set companions
      companion
      (merge companion-data { verified: true })
    )
    (ok true)
  )
)

;; Register a senior
(define-public (register-senior (name (string-ascii 50)) (interests (string-ascii 100)) (family-contact (optional principal)))
  (let
    (
      (senior-id (var-get next-senior-id))
      (senior tx-sender)
    )
    (asserts! (is-none (map-get? seniors senior)) err-already-exists)
    (map-set seniors
      senior
      {
        senior-id: senior-id,
        name: name,
        interests: interests,
        total-visits: u0,
        registration-block: stacks-block-height,
        family-contact: family-contact
      }
    )
    (map-set senior-ids senior-id senior)
    (var-set next-senior-id (+ senior-id u1))
    (ok senior-id)
  )
)

;; Create a companion match
(define-public (create-match (senior principal) (companion principal) (match-score uint))
  (let
    (
      (senior-data (unwrap! (map-get? seniors senior) err-not-found))
      (companion-data (unwrap! (map-get? companions companion) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (get verified companion-data) err-unauthorized)
    (asserts! (<= match-score u100) err-invalid-input)
    (map-set senior-companion-match
      { senior: senior, companion: companion }
      {
        match-score: match-score,
        active: true,
        total-visits: u0
      }
    )
    (ok true)
  )
)

;; Set companion availability
(define-public (set-availability (time-slot uint) (available bool))
  (let
    (
      (companion tx-sender)
      (companion-data (unwrap! (map-get? companions companion) err-not-found))
    )
    (asserts! (get verified companion-data) err-unauthorized)
    (map-set companion-availability
      { companion: companion, time-slot: time-slot }
      available
    )
    (ok true)
  )
)

;; Schedule a visit
(define-public (schedule-visit (senior principal) (scheduled-time uint) (duration uint) (activity (string-ascii 100)))
  (let
    (
      (visit-id (var-get next-visit-id))
      (companion tx-sender)
      (companion-data (unwrap! (map-get? companions companion) err-not-found))
      (senior-data (unwrap! (map-get? seniors senior) err-not-found))
      (match-data (unwrap! (map-get? senior-companion-match { senior: senior, companion: companion }) err-not-found))
      (availability (default-to false (map-get? companion-availability { companion: companion, time-slot: scheduled-time })))
    )
    (asserts! (get verified companion-data) err-unauthorized)
    (asserts! (get active match-data) err-unauthorized)
    (asserts! availability err-invalid-input)
    (asserts! (> duration u0) err-invalid-input)
    (map-set visits
      visit-id
      {
        visit-id: visit-id,
        companion: companion,
        senior: senior,
        scheduled-time: scheduled-time,
        duration: duration,
        activity: activity,
        status: status-scheduled,
        visit-notes: "",
        scheduled-block: stacks-block-height,
        completed-block: u0
      }
    )
    (map-set companion-availability { companion: companion, time-slot: scheduled-time } false)
    (var-set next-visit-id (+ visit-id u1))
    (ok visit-id)
  )
)

;; Complete a visit
(define-public (complete-visit (visit-id uint) (visit-notes (string-ascii 200)))
  (let
    (
      (visit-data (unwrap! (map-get? visits visit-id) err-not-found))
      (companion (get companion visit-data))
      (senior (get senior visit-data))
      (companion-data (unwrap! (map-get? companions companion) err-not-found))
      (senior-data (unwrap! (map-get? seniors senior) err-not-found))
      (match-data (unwrap! (map-get? senior-companion-match { senior: senior, companion: companion }) err-not-found))
    )
    (asserts! (is-eq tx-sender companion) err-unauthorized)
    (asserts! (is-eq (get status visit-data) status-scheduled) err-invalid-input)
    (map-set visits
      visit-id
      (merge visit-data {
        status: status-completed,
        visit-notes: visit-notes,
        completed-block: stacks-block-height
      })
    )
    (map-set companions
      companion
      (merge companion-data { total-visits: (+ (get total-visits companion-data) u1) })
    )
    (map-set seniors
      senior
      (merge senior-data { total-visits: (+ (get total-visits senior-data) u1) })
    )
    (map-set senior-companion-match
      { senior: senior, companion: companion }
      (merge match-data { total-visits: (+ (get total-visits match-data) u1) })
    )
    (var-set total-visits (+ (var-get total-visits) u1))
    (ok true)
  )
)

;; Rate a companion
(define-public (rate-companion (companion principal) (rating uint))
  (let
    (
      (companion-data (unwrap! (map-get? companions companion) err-not-found))
      (current-total-rating (* (get rating companion-data) (get rating-count companion-data)))
      (new-rating-count (+ (get rating-count companion-data) u1))
      (new-average-rating (/ (+ current-total-rating rating) new-rating-count))
    )
    (asserts! (<= rating u10) err-invalid-input)
    (asserts! (> rating u0) err-invalid-input)
    (map-set companions
      companion
      (merge companion-data {
        rating: new-average-rating,
        rating-count: new-rating-count
      })
    )
    (ok true)
  )
)

;; Submit wellness report
(define-public (submit-wellness-report (senior principal) (wellness-score uint) (notes (string-ascii 200)) (alert bool))
  (let
    (
      (report-id (var-get next-wellness-id))
      (companion-data (unwrap! (map-get? companions tx-sender) err-not-found))
      (senior-data (unwrap! (map-get? seniors senior) err-not-found))
    )
    (asserts! (get verified companion-data) err-unauthorized)
    (asserts! (<= wellness-score u10) err-invalid-input)
    (map-set wellness-reports
      report-id
      {
        report-id: report-id,
        senior: senior,
        reporter: tx-sender,
        wellness-score: wellness-score,
        notes: notes,
        report-block: stacks-block-height,
        alert: alert
      }
    )
    (var-set next-wellness-id (+ report-id u1))
    (ok report-id)
  )
)

;; Cancel visit
(define-public (cancel-visit (visit-id uint))
  (let
    (
      (visit-data (unwrap! (map-get? visits visit-id) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get companion visit-data)) (is-eq tx-sender (get senior visit-data))) err-unauthorized)
    (asserts! (is-eq (get status visit-data) status-scheduled) err-invalid-input)
    (map-set visits
      visit-id
      (merge visit-data { status: status-cancelled })
    )
    (map-set companion-availability
      { companion: (get companion visit-data), time-slot: (get scheduled-time visit-data) }
      true
    )
    (ok true)
  )
)

