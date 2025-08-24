;; CreatorRoyalty System Contract
;; Automated royalty distribution for content creators across multiple platforms and media types

;; Define fungible token for royalty payments
(define-fungible-token royalty-token)

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-creator-not-found (err u101))
(define-constant err-insufficient-balance (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-invalid-royalty-rate (err u104))
(define-constant err-unauthorized (err u105))

;; Data structures
(define-map creator-profiles 
  principal 
  {
    name: (string-ascii 64),
    total-earned: uint,
    royalty-rate: uint, ;; percentage (0-10000 = 0-100%)
    platform-count: uint,
    active: bool
  })

(define-map content-registry
  uint ;; content-id
  {
    creator: principal,
    title: (string-ascii 128),
    media-type: (string-ascii 32), ;; "music", "video", "art", "writing", etc.
    total-revenue: uint,
    created-at: uint
  })

;; Data variables
(define-data-var next-content-id uint u1)
(define-data-var total-creators uint u0)
(define-data-var total-royalties-distributed uint u0)

;; Function 1: Register Creator and Content
(define-public (register-creator-content 
                (creator-name (string-ascii 64))
                (content-title (string-ascii 128)) 
                (media-type (string-ascii 32))
                (royalty-rate uint))
  (let 
    (
      (content-id (var-get next-content-id))
      (current-block stacks-block-height)
    )
    (begin
      ;; Validate inputs
      (asserts! (> (len creator-name) u0) err-invalid-amount)
      (asserts! (> (len content-title) u0) err-invalid-amount)
      (asserts! (and (>= royalty-rate u0) (<= royalty-rate u10000)) err-invalid-royalty-rate)
      
      ;; Check if creator already exists, if not create profile
      (match (map-get? creator-profiles tx-sender)
        existing-profile
        ;; Update existing creator
        (map-set creator-profiles tx-sender
          (merge existing-profile {
            platform-count: (+ (get platform-count existing-profile) u1)
          }))
        ;; Create new creator profile
        (begin
          (map-set creator-profiles tx-sender {
            name: creator-name,
            total-earned: u0,
            royalty-rate: royalty-rate,
            platform-count: u1,
            active: true
          })
          (var-set total-creators (+ (var-get total-creators) u1))
        )
      )
      
      ;; Register content
      (map-set content-registry content-id {
        creator: tx-sender,
        title: content-title,
        media-type: media-type,
        total-revenue: u0,
        created-at: current-block
      })
      
      ;; Increment content ID for next registration
      (var-set next-content-id (+ content-id u1))
      
      (ok {content-id: content-id, creator: tx-sender})
    )
  )
)

;; Function 2: Distribute Royalties
(define-public (distribute-royalties (content-id uint) (revenue-amount uint))
  (let 
    (
      (content-info (unwrap! (map-get? content-registry content-id) err-creator-not-found))
      (creator (get creator content-info))
      (creator-profile (unwrap! (map-get? creator-profiles creator) err-creator-not-found))
      (royalty-rate (get royalty-rate creator-profile))
      (royalty-amount (/ (* revenue-amount royalty-rate) u10000))
    )
    (begin
      ;; Validate inputs
      (asserts! (> revenue-amount u0) err-invalid-amount)
      (asserts! (get active creator-profile) err-unauthorized)
      
      ;; Mint royalty tokens to creator
      (try! (ft-mint? royalty-token royalty-amount creator))
      
      ;; Update content revenue tracking
      (map-set content-registry content-id
        (merge content-info {
          total-revenue: (+ (get total-revenue content-info) revenue-amount)
        }))
      
      ;; Update creator earnings
      (map-set creator-profiles creator
        (merge creator-profile {
          total-earned: (+ (get total-earned creator-profile) royalty-amount)
        }))
      
      ;; Update global statistics
      (var-set total-royalties-distributed 
        (+ (var-get total-royalties-distributed) royalty-amount))
      
      (print {
        event: "royalty-distributed",
        content-id: content-id,
        creator: creator,
        revenue-amount: revenue-amount,
        royalty-amount: royalty-amount
      })
      
      (ok {
        creator: creator,
        content-id: content-id,
        royalty-amount: royalty-amount,
        total-earned: (+ (get total-earned creator-profile) royalty-amount)
      })
    )
  )
)

;; Read-only functions for data retrieval
(define-read-only (get-creator-profile (creator principal))
  (ok (map-get? creator-profiles creator)))

(define-read-only (get-content-info (content-id uint))
  (ok (map-get? content-registry content-id)))

(define-read-only (get-total-creators)
  (ok (var-get total-creators)))

(define-read-only (get-total-royalties-distributed)
  (ok (var-get total-royalties-distributed)))

(define-read-only (get-creator-balance (creator principal))
  (ok (ft-get-balance royalty-token creator)))