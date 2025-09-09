;; Community Lecture Series Smart Contract
;; Enables local experts to host lectures and distribute attendance tokens

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-lecture-not-active (err u104))
(define-constant err-already-attended (err u105))
(define-constant err-lecture-full (err u106))
(define-constant err-invalid-input (err u107))
(define-constant err-lecture-ended (err u108))
(define-constant err-not-expert (err u109))

;; Data Variables
(define-data-var next-lecture-id uint u1)
(define-data-var platform-fee uint u100) ;; 1% fee in basis points

;; Data Maps
(define-map experts principal 
  {
    name: (string-ascii 64),
    expertise: (string-ascii 128),
    reputation: uint,
    total-lectures: uint,
    is-verified: bool
  }
)

(define-map lectures uint
  {
    expert: principal,
    title: (string-ascii 128),
    description: (string-ascii 512),
    start-time: uint,
    duration: uint,
    max-attendees: uint,
    current-attendees: uint,
    token-reward: uint,
    category: (string-ascii 32),
    is-active: bool,
    is-completed: bool,
    created-at: uint
  }
)

(define-map attendance 
  { lecture-id: uint, attendee: principal }
  {
    attended: bool,
    attendance-time: uint,
    tokens-earned: uint,
    feedback-given: bool
  }
)

(define-map lecture-feedback uint
  {
    total-ratings: uint,
    rating-sum: uint,
    feedback-count: uint,
    average-rating: uint
  }
)

(define-map user-profiles principal
  {
    total-attended: uint,
    total-tokens: uint,
    preferred-categories: (list 5 (string-ascii 32)),
    joined-at: uint
  }
)

(define-map expert-applications principal
  {
    name: (string-ascii 64),
    expertise: (string-ascii 128),
    credentials: (string-ascii 256),
    application-time: uint,
    status: (string-ascii 16) ;; "pending", "approved", "rejected"
  }
)

;; Private Functions
(define-private (is-contract-owner)
  (is-eq tx-sender contract-owner)
)

(define-private (get-current-time)
  burn-block-height
)

;; Expert Management Functions
(define-public (apply-as-expert (name (string-ascii 64)) (expertise (string-ascii 128)) (credentials (string-ascii 256)))
  (let ((current-time (get-current-time)))
    (if (is-some (map-get? expert-applications tx-sender))
      err-already-exists
      (ok (map-set expert-applications tx-sender
        {
          name: name,
          expertise: expertise,
          credentials: credentials,
          application-time: current-time,
          status: "pending"
        }
      ))
    )
  )
)

(define-public (approve-expert (expert principal))
  (if (not (is-contract-owner))
    err-owner-only
    (let ((application (unwrap! (map-get? expert-applications expert) err-not-found)))
      (begin
        (map-set experts expert
          {
            name: (get name application),
            expertise: (get expertise application),
            reputation: u100,
            total-lectures: u0,
            is-verified: true
          }
        )
        (map-set expert-applications expert
          (merge application { status: "approved" })
        )
        (ok true)
      )
    )
  )
)

(define-public (reject-expert (expert principal))
  (if (not (is-contract-owner))
    err-owner-only
    (let ((application (unwrap! (map-get? expert-applications expert) err-not-found)))
      (ok (map-set expert-applications expert
        (merge application { status: "rejected" })
      ))
    )
  )
)

;; Lecture Management Functions
(define-public (create-lecture 
  (title (string-ascii 128)) 
  (description (string-ascii 512)) 
  (start-time uint) 
  (duration uint) 
  (max-attendees uint) 
  (token-reward uint)
  (category (string-ascii 32))
)
  (let 
    (
      (expert-info (unwrap! (map-get? experts tx-sender) err-not-expert))
      (lecture-id (var-get next-lecture-id))
      (current-time (get-current-time))
    )
    (if (and (> max-attendees u0) (> token-reward u0) (> start-time current-time))
      (begin
        (map-set lectures lecture-id
          {
            expert: tx-sender,
            title: title,
            description: description,
            start-time: start-time,
            duration: duration,
            max-attendees: max-attendees,
            current-attendees: u0,
            token-reward: token-reward,
            category: category,
            is-active: true,
            is-completed: false,
            created-at: current-time
          }
        )
        (map-set lecture-feedback lecture-id
          {
            total-ratings: u0,
            rating-sum: u0,
            feedback-count: u0,
            average-rating: u0
          }
        )
        (var-set next-lecture-id (+ lecture-id u1))
        (map-set experts tx-sender
          (merge expert-info { total-lectures: (+ (get total-lectures expert-info) u1) })
        )
        (ok lecture-id)
      )
      err-invalid-input
    )
  )
)

(define-public (register-for-lecture (lecture-id uint))
  (let 
    (
      (lecture (unwrap! (map-get? lectures lecture-id) err-not-found))
      (current-time (get-current-time))
      (user-profile (default-to 
        { total-attended: u0, total-tokens: u0, preferred-categories: (list), joined-at: current-time }
        (map-get? user-profiles tx-sender)
      ))
    )
    (if (and 
        (get is-active lecture)
        (< (get current-attendees lecture) (get max-attendees lecture))
        (> (get start-time lecture) current-time)
        (is-none (map-get? attendance { lecture-id: lecture-id, attendee: tx-sender }))
      )
      (begin
        (map-set attendance { lecture-id: lecture-id, attendee: tx-sender }
          {
            attended: false,
            attendance-time: u0,
            tokens-earned: u0,
            feedback-given: false
          }
        )
        (map-set lectures lecture-id
          (merge lecture { current-attendees: (+ (get current-attendees lecture) u1) })
        )
        (map-set user-profiles tx-sender user-profile)
        (ok true)
      )
      (if (>= (get current-attendees lecture) (get max-attendees lecture))
        err-lecture-full
        (if (is-some (map-get? attendance { lecture-id: lecture-id, attendee: tx-sender }))
          err-already-attended
          (if (not (get is-active lecture))
            err-lecture-not-active
            err-lecture-ended
          )
        )
      )
    )
  )
)

(define-public (mark-attendance (lecture-id uint) (attendee principal))
  (let 
    (
      (lecture (unwrap! (map-get? lectures lecture-id) err-not-found))
      (attendance-record (unwrap! (map-get? attendance { lecture-id: lecture-id, attendee: attendee }) err-not-found))
      (current-time (get-current-time))
    )
    (if (and 
        (is-eq tx-sender (get expert lecture))
        (not (get attended attendance-record))
        (>= current-time (get start-time lecture))
        (<= current-time (+ (get start-time lecture) (get duration lecture)))
      )
      (let 
        (
          (user-profile (unwrap! (map-get? user-profiles attendee) err-not-found))
          (tokens-to-award (get token-reward lecture))
        )
        (begin
          (map-set attendance { lecture-id: lecture-id, attendee: attendee }
            (merge attendance-record 
              { 
                attended: true, 
                attendance-time: current-time,
                tokens-earned: tokens-to-award
              }
            )
          )
          (map-set user-profiles attendee
            (merge user-profile 
              { 
                total-attended: (+ (get total-attended user-profile) u1),
                total-tokens: (+ (get total-tokens user-profile) tokens-to-award)
              }
            )
          )
          (ok tokens-to-award)
        )
      )
      err-unauthorized
    )
  )
)

(define-public (complete-lecture (lecture-id uint))
  (let ((lecture (unwrap! (map-get? lectures lecture-id) err-not-found)))
    (if (and 
        (is-eq tx-sender (get expert lecture))
        (get is-active lecture)
        (not (get is-completed lecture))
      )
      (begin
        (map-set lectures lecture-id
          (merge lecture { is-completed: true, is-active: false })
        )
        (ok true)
      )
      err-unauthorized
    )
  )
)

(define-public (submit-feedback (lecture-id uint) (rating uint))
  (let 
    (
      (lecture (unwrap! (map-get? lectures lecture-id) err-not-found))
      (attendance-record (unwrap! (map-get? attendance { lecture-id: lecture-id, attendee: tx-sender }) err-not-found))
      (feedback (unwrap! (map-get? lecture-feedback lecture-id) err-not-found))
    )
    (if (and 
        (get attended attendance-record)
        (not (get feedback-given attendance-record))
        (>= rating u1)
        (<= rating u5)
        (get is-completed lecture)
      )
      (let 
        (
          (new-feedback-count (+ (get feedback-count feedback) u1))
          (new-rating-sum (+ (get rating-sum feedback) rating))
          (new-average (/ new-rating-sum new-feedback-count))
        )
        (begin
          (map-set lecture-feedback lecture-id
            (merge feedback 
              {
                feedback-count: new-feedback-count,
                rating-sum: new-rating-sum,
                average-rating: new-average,
                total-ratings: (+ (get total-ratings feedback) u1)
              }
            )
          )
          (map-set attendance { lecture-id: lecture-id, attendee: tx-sender }
            (merge attendance-record { feedback-given: true })
          )
          (ok new-average)
        )
      )
      err-unauthorized
    )
  )
)

;; Read-only Functions
(define-read-only (get-lecture (lecture-id uint))
  (map-get? lectures lecture-id)
)

(define-read-only (get-expert-info (expert principal))
  (map-get? experts expert)
)

(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles user)
)

(define-read-only (get-attendance-record (lecture-id uint) (attendee principal))
  (map-get? attendance { lecture-id: lecture-id, attendee: attendee })
)

(define-read-only (get-lecture-feedback (lecture-id uint))
  (map-get? lecture-feedback lecture-id)
)

(define-read-only (get-expert-application (expert principal))
  (map-get? expert-applications expert)
)

(define-read-only (get-platform-fee)
  (var-get platform-fee)
)

;; Admin Functions
(define-public (set-platform-fee (new-fee uint))
  (if (is-contract-owner)
    (ok (var-set platform-fee new-fee))
    err-owner-only
  )
)

(define-public (emergency-pause-lecture (lecture-id uint))
  (if (is-contract-owner)
    (let ((lecture (unwrap! (map-get? lectures lecture-id) err-not-found)))
      (ok (map-set lectures lecture-id
        (merge lecture { is-active: false })
      ))
    )
    err-owner-only
  )
)