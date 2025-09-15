;; title: peer-review-incentive-system
;; version: 1.0.0
;; summary: Coordinates expert peer review processes and manages reviewer incentives
;; description: Coordinates expert peer review processes, manages reviewer qualifications and matching,
;;              handles review quality assessment and rewards, and ensures fair compensation.

;; constants
(define-constant ERR-NOT-AUTHORIZED (err u600))
(define-constant ERR-REVIEW-NOT-FOUND (err u601))
(define-constant ERR-ALREADY-REVIEWED (err u602))
(define-constant ERR-INVALID-SCORE (err u603))

(define-constant REVIEW-REWARD u50000) ;; 0.05 STX per review
(define-constant MIN-REVIEWER-REPUTATION u500)

;; data vars
(define-data-var next-review-id uint u1)
(define-data-var total-reviews uint u0)

;; data maps
(define-map peer-reviews
    { review-id: uint }
    {
        paper-id: uint,
        reviewer: principal,
        review-date: uint,
        quality-score: uint, ;; 1-10
        recommendation: (string-ascii 16), ;; "accept", "reject", "revise"
        comments: (string-ascii 1024),
        is-verified: bool,
        reward-paid: bool
    }
)

(define-map reviewer-profiles
    { reviewer: principal }
    {
        expertise-areas: (list 10 (string-ascii 32)),
        total-reviews: uint,
        average-quality: uint,
        reputation-score: uint,
        is-qualified: bool,
        specialization: (string-ascii 64)
    }
)

;; public functions
(define-public (submit-review (paper-id uint) (quality-score uint) 
                             (recommendation (string-ascii 16)) (comments (string-ascii 1024)))
    (let 
        (
            (review-id (var-get next-review-id))
            (reviewer tx-sender)
        )
        (asserts! (and (>= quality-score u1) (<= quality-score u10)) ERR-INVALID-SCORE)
        
        (map-set peer-reviews
            { review-id: review-id }
            {
                paper-id: paper-id,
                reviewer: reviewer,
                review-date: block-height,
                quality-score: quality-score,
                recommendation: recommendation,
                comments: comments,
                is-verified: false,
                reward-paid: false
            }
        )
        
        ;; Update reviewer profile
        (match (map-get? reviewer-profiles { reviewer: reviewer })
            existing-profile
            (map-set reviewer-profiles
                { reviewer: reviewer }
                (merge existing-profile {
                    total-reviews: (+ (get total-reviews existing-profile) u1),
                    reputation-score: (+ (get reputation-score existing-profile) u10)
                })
            )
            ;; Create new reviewer profile
            (map-set reviewer-profiles
                { reviewer: reviewer }
                {
                    expertise-areas: (list),
                    total-reviews: u1,
                    average-quality: quality-score,
                    reputation-score: u510,
                    is-qualified: true,
                    specialization: ""
                }
            )
        )
        
        (var-set next-review-id (+ review-id u1))
        (var-set total-reviews (+ (var-get total-reviews) u1))
        
        (ok review-id)
    )
)

;; read only functions
(define-read-only (get-review-info (review-id uint))
    (map-get? peer-reviews { review-id: review-id })
)

(define-read-only (get-reviewer-profile (reviewer principal))
    (map-get? reviewer-profiles { reviewer: reviewer })
)
