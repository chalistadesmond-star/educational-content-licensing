;; Educational Content Licensing Smart Contract
;; Manages textbook and course material marketplace with usage rights, royalty distribution, and plagiarism detection

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-price (err u103))
(define-constant err-insufficient-payment (err u104))
(define-constant err-already-exists (err u105))
(define-constant err-expired-license (err u106))
(define-constant err-plagiarism-detected (err u107))

;; Data Variables
(define-data-var next-content-id uint u1)
(define-data-var next-license-id uint u1)
(define-data-var platform-fee-percentage uint u500) ;; 5%

;; Data Maps
(define-map content-registry
  { content-id: uint }
  {
    title: (string-ascii 100),
    author: principal,
    content-hash: (buff 32),
    price: uint,
    royalty-percentage: uint,
    is-active: bool,
    created-at: uint
  }
)

(define-map licenses
  { license-id: uint }
  {
    content-id: uint,
    licensee: principal,
    license-type: (string-ascii 20), ;; "individual", "institutional", "commercial"
    expiry-block: uint,
    payment-amount: uint,
    issued-at: uint
  }
)

(define-map content-plagiarism
  { content-hash: (buff 32) }
  {
    original-content-id: uint,
    similarity-score: uint, ;; 0-100
    reporter: principal,
    reported-at: uint
  }
)

(define-map royalty-earnings
  { author: principal }
  { total-earned: uint }
)

(define-map user-licenses
  { user: principal, content-id: uint }
  { license-id: uint, active: bool }
)

;; Public Functions

;; Register new educational content
(define-public (register-content 
  (title (string-ascii 100)) 
  (content-hash (buff 32)) 
  (price uint) 
  (royalty-percentage uint))
  (let 
    (
      (content-id (var-get next-content-id))
    )
    (asserts! (> price u0) err-invalid-price)
    (asserts! (<= royalty-percentage u9000) err-invalid-price) ;; Max 90%
    
    ;; Check for potential plagiarism
    (if (is-some (map-get? content-plagiarism { content-hash: content-hash }))
      err-plagiarism-detected
      (begin
        (map-set content-registry
          { content-id: content-id }
          {
            title: title,
            author: tx-sender,
            content-hash: content-hash,
            price: price,
            royalty-percentage: royalty-percentage,
            is-active: true,
            created-at: stacks-block-height
          }
        )
        (var-set next-content-id (+ content-id u1))
        (ok content-id)
      )
    )
  )
)

;; Purchase license for educational content
(define-public (purchase-license 
  (content-id uint) 
  (license-type (string-ascii 20)) 
  (duration-blocks uint))
  (let 
    (
      (content (unwrap! (map-get? content-registry { content-id: content-id }) err-not-found))
      (license-id (var-get next-license-id))
      (expiry-block (+ stacks-block-height duration-blocks))
      (base-price (get price content))
      (multiplier (get-license-multiplier license-type))
      (total-price (* base-price multiplier))
      (platform-fee (/ (* total-price (var-get platform-fee-percentage)) u10000))
      (author-payment (- total-price platform-fee))
      (royalty-amount (/ (* author-payment (get royalty-percentage content)) u10000))
    )
    (asserts! (get is-active content) err-not-found)
    (try! (stx-transfer? total-price tx-sender (as-contract tx-sender)))
    
    ;; Distribute royalties to author
    (try! (as-contract (stx-transfer? royalty-amount tx-sender (get author content))))
    
    ;; Update author's total earnings
    (map-set royalty-earnings
      { author: (get author content) }
      { total-earned: (+ (default-to u0 (get total-earned (map-get? royalty-earnings { author: (get author content) }))) royalty-amount) }
    )
    
    ;; Create license record
    (map-set licenses
      { license-id: license-id }
      {
        content-id: content-id,
        licensee: tx-sender,
        license-type: license-type,
        expiry-block: expiry-block,
        payment-amount: total-price,
        issued-at: stacks-block-height
      }
    )
    
    ;; Update user license mapping
    (map-set user-licenses
      { user: tx-sender, content-id: content-id }
      { license-id: license-id, active: true }
    )
    
    (var-set next-license-id (+ license-id u1))
    (ok license-id)
  )
)

;; Report plagiarism
(define-public (report-plagiarism 
  (suspected-content-hash (buff 32)) 
  (original-content-id uint) 
  (similarity-score uint))
  (let 
    (
      (original-content (unwrap! (map-get? content-registry { content-id: original-content-id }) err-not-found))
    )
    (asserts! (<= similarity-score u100) err-invalid-price)
    (asserts! (>= similarity-score u70) err-invalid-price) ;; Minimum 70% similarity to report
    
    (map-set content-plagiarism
      { content-hash: suspected-content-hash }
      {
        original-content-id: original-content-id,
        similarity-score: similarity-score,
        reporter: tx-sender,
        reported-at: stacks-block-height
      }
    )
    (ok true)
  )
)

;; Deactivate content (owner only)
(define-public (deactivate-content (content-id uint))
  (let 
    (
      (content (unwrap! (map-get? content-registry { content-id: content-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get author content))) err-unauthorized)
    
    (map-set content-registry
      { content-id: content-id }
      (merge content { is-active: false })
    )
    (ok true)
  )
)

;; Update platform fee (owner only)
(define-public (set-platform-fee (new-fee-percentage uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee-percentage u2000) err-invalid-price) ;; Max 20%
    (var-set platform-fee-percentage new-fee-percentage)
    (ok true)
  )
)

;; Read-only Functions

;; Get content details
(define-read-only (get-content (content-id uint))
  (map-get? content-registry { content-id: content-id })
)

;; Get license details
(define-read-only (get-license (license-id uint))
  (map-get? licenses { license-id: license-id })
)

;; Check if user has valid license for content
(define-read-only (has-valid-license (user principal) (content-id uint))
  (match (map-get? user-licenses { user: user, content-id: content-id })
    user-license 
      (match (map-get? licenses { license-id: (get license-id user-license) })
        license-data 
          (and 
            (get active user-license)
            (> (get expiry-block license-data) stacks-block-height)
          )
        false
      )
    false
  )
)

;; Get author's total earnings
(define-read-only (get-author-earnings (author principal))
  (default-to u0 (get total-earned (map-get? royalty-earnings { author: author })))
)

;; Check for plagiarism
(define-read-only (check-plagiarism (content-hash (buff 32)))
  (map-get? content-plagiarism { content-hash: content-hash })
)

;; Get platform fee percentage
(define-read-only (get-platform-fee)
  (var-get platform-fee-percentage)
)

;; Private Functions

;; Get license type multiplier
(define-private (get-license-multiplier (license-type (string-ascii 20)))
  (if (is-eq license-type "individual")
    u1
    (if (is-eq license-type "institutional")
      u5
      u10 ;; commercial
    )
  )
)
