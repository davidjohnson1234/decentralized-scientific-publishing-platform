;; title: research-publication-registry
;; version: 1.0.0
;; summary: Manages scientific paper submissions and maintains immutable publication records
;; description: Manages scientific paper submissions, maintains immutable publication records with timestamps,
;;              handles version control for research updates, and provides citation tracking with impact scoring.

;; constants
(define-constant ERR-NOT-AUTHORIZED (err u500))
(define-constant ERR-PAPER-NOT-FOUND (err u501))
(define-constant ERR-INVALID-DATA (err u502))
(define-constant ERR-ALREADY-PUBLISHED (err u503))
(define-constant ERR-CITATION-EXISTS (err u504))

(define-constant CONTRACT-OWNER tx-sender)
(define-constant PUBLICATION-FEE u100000) ;; 0.1 STX
(define-constant MIN-REVIEW-COUNT u3)

;; data vars
(define-data-var next-paper-id uint u1)
(define-data-var total-papers uint u0)
(define-data-var total-citations uint u0)

;; data maps
(define-map scientific-papers
    { paper-id: uint }
    {
        author: principal,
        title: (string-ascii 256),
        abstract: (string-ascii 1024),
        field: (string-ascii 64),
        publication-date: uint,
        doi: (string-ascii 128),
        citation-count: uint,
        impact-score: uint,
        review-count: uint,
        is-peer-reviewed: bool,
        version: uint
    }
)

(define-map paper-citations
    { citing-paper-id: uint, cited-paper-id: uint }
    { citation-date: uint }
)

(define-map author-profiles
    { author: principal }
    {
        name: (string-ascii 128),
        affiliation: (string-ascii 256),
        field-of-study: (string-ascii 64),
        h-index: uint,
        total-publications: uint,
        total-citations-received: uint,
        reputation-score: uint
    }
)

;; public functions
(define-public (publish-paper (title (string-ascii 256)) (abstract (string-ascii 1024)) 
                             (field (string-ascii 64)) (doi (string-ascii 128)))
    (let 
        (
            (paper-id (var-get next-paper-id))
            (author tx-sender)
        )
        (map-set scientific-papers
            { paper-id: paper-id }
            {
                author: author,
                title: title,
                abstract: abstract,
                field: field,
                publication-date: block-height,
                doi: doi,
                citation-count: u0,
                impact-score: u0,
                review-count: u0,
                is-peer-reviewed: false,
                version: u1
            }
        )
        
        ;; Update author profile
        (match (map-get? author-profiles { author: author })
            existing-profile
            (map-set author-profiles
                { author: author }
                (merge existing-profile {
                    total-publications: (+ (get total-publications existing-profile) u1)
                })
            )
            ;; Create new profile
            (map-set author-profiles
                { author: author }
                {
                    name: "",
                    affiliation: "",
                    field-of-study: field,
                    h-index: u0,
                    total-publications: u1,
                    total-citations-received: u0,
                    reputation-score: u100
                }
            )
        )
        
        (var-set next-paper-id (+ paper-id u1))
        (var-set total-papers (+ (var-get total-papers) u1))
        
        (ok paper-id)
    )
)

(define-public (cite-paper (citing-paper-id uint) (cited-paper-id uint))
    (let 
        (
            (citing-paper (unwrap! (map-get? scientific-papers { paper-id: citing-paper-id }) ERR-PAPER-NOT-FOUND))
            (cited-paper (unwrap! (map-get? scientific-papers { paper-id: cited-paper-id }) ERR-PAPER-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get author citing-paper)) ERR-NOT-AUTHORIZED)
        
        ;; Record citation
        (map-set paper-citations
            { citing-paper-id: citing-paper-id, cited-paper-id: cited-paper-id }
            { citation-date: block-height }
        )
        
        ;; Update cited paper stats
        (map-set scientific-papers
            { paper-id: cited-paper-id }
            (merge cited-paper {
                citation-count: (+ (get citation-count cited-paper) u1),
                impact-score: (+ (get impact-score cited-paper) u10)
            })
        )
        
        ;; Update cited author's profile
        (match (map-get? author-profiles { author: (get author cited-paper) })
            author-profile
            (map-set author-profiles
                { author: (get author cited-paper) }
                (merge author-profile {
                    total-citations-received: (+ (get total-citations-received author-profile) u1),
                    reputation-score: (+ (get reputation-score author-profile) u5)
                })
            )
            false
        )
        
        (var-set total-citations (+ (var-get total-citations) u1))
        (ok true)
    )
)

;; read only functions
(define-read-only (get-paper-info (paper-id uint))
    (map-get? scientific-papers { paper-id: paper-id })
)

(define-read-only (get-author-profile (author principal))
    (map-get? author-profiles { author: author })
)

(define-read-only (get-platform-stats)
    {
        total-papers: (var-get total-papers),
        total-citations: (var-get total-citations)
    }
)
