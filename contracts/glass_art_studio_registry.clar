;; title: glass_art_studio_registry
;; version: 1.0.0
;; summary: Smart contract for Glass Art Studio Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var studio-counter uint u0)

(define-map studios
  { studio-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    address: (string-ascii 200),
    specialties: (string-ascii 500),
    rating: uint,
    review-count: uint,
    created-at: uint,
    verified: bool
  }
)

(define-map studio-owners
  { owner: principal }
  { studio-ids: (list 10 uint) }
)

(define-map reviews
  { review-id: uint }
  {
    studio-id: uint,
    reviewer: principal,
    rating: uint,
    comment: (string-ascii 300),
    timestamp: uint
  }
)

(define-map review-counter
  { studio-id: uint }
  { count: uint }
)

(define-private (studio-exists (studio-id uint))
  (is-some (map-get? studios { studio-id: studio-id }))
)

(define-public (register-studio (name (string-ascii 100)) (address (string-ascii 200)) (specialties (string-ascii 500)))
  (let
    (
      (new-id (+ (var-get studio-counter) u1))
      (caller tx-sender)
    )
    (if (< (len name) u1)
      (err ERR-INVALID-INPUT)
      (begin
        (map-set studios
          { studio-id: new-id }
          {
            owner: caller,
            name: name,
            address: address,
            specialties: specialties,
            rating: u0,
            review-count: u0,
            created-at: burn-block-height,
            verified: false
          }
        )
        (var-set studio-counter new-id)
        (ok new-id)
      )
    )
  )
)

(define-public (update-studio (studio-id uint) (name (string-ascii 100)) (specialties (string-ascii 500)))
  (let
    (
      (studio (map-get? studios { studio-id: studio-id }))
    )
    (match studio
      studio-data
      (if (is-eq (get owner studio-data) tx-sender)
        (begin
          (map-set studios
            { studio-id: studio-id }
            (merge studio-data { name: name, specialties: specialties })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (submit-review (studio-id uint) (rating uint) (comment (string-ascii 300)))
  (let
    (
      (studio (map-get? studios { studio-id: studio-id }))
      (review-count-data (map-get? review-counter { studio-id: studio-id }))
      (new-review-count (match review-count-data count-obj (+ (get count count-obj) u1) u1))
    )
    (if (or (< rating u1) (> rating u5))
      (err ERR-INVALID-INPUT)
      (match studio
        studio-data
        (begin
          (map-set reviews
            { review-id: (+ studio-id new-review-count) }
            {
              studio-id: studio-id,
              reviewer: tx-sender,
              rating: rating,
              comment: comment,
              timestamp: burn-block-height
            }
          )
          (map-set review-counter
            { studio-id: studio-id }
            { count: new-review-count }
          )
          (let ((total-rating (+ (* (get rating studio-data) (get review-count studio-data)) rating)))
            (map-set studios
              { studio-id: studio-id }
              (merge studio-data {
                rating: (/ total-rating new-review-count),
                review-count: new-review-count
              })
            )
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
    )
  )
)

(define-public (verify-studio (studio-id uint))
  (let
    (
      (studio (map-get? studios { studio-id: studio-id }))
    )
    (if (is-eq tx-sender CONTRACT-OWNER)
      (match studio
        studio-data
        (begin
          (map-set studios
            { studio-id: studio-id }
            (merge studio-data { verified: true })
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-read-only (get-studio (studio-id uint))
  (map-get? studios { studio-id: studio-id })
)

(define-read-only (get-studio-rating (studio-id uint))
  (match (map-get? studios { studio-id: studio-id })
    studio-data (ok (get rating studio-data))
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-total-studios)
  (var-get studio-counter)
)
