;; Digital Rights Management - Royalty Distribution Contract
;; This contract handles automatic royalty distribution for licensed content
;; and manages payment splits between creators, distributors, and platform.

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-INSUFFICIENT-BALANCE (err u201))
(define-constant ERR-INVALID-PERCENTAGE (err u202))
(define-constant ERR-CONTENT-NOT-FOUND (err u203))
(define-constant ERR-PAYMENT-FAILED (err u204))
(define-constant ERR-ALREADY-DISTRIBUTED (err u205))
(define-constant ERR-NO-REVENUE (err u206))

;; Distribution percentages (basis points, 100 = 1%)
(define-constant PLATFORM-FEE u500) ;; 5%
(define-constant MAX-PERCENTAGE u10000) ;; 100%

;; Data variables
(define-data-var next-distribution-id uint u1)
(define-data-var platform-treasury principal tx-sender)
(define-data-var total-platform-earnings uint u0)

;; Revenue tracking per content
(define-map content-revenue
  { content-id: uint }
  {
    total-earned: uint,
    total-distributed: uint,
    pending-distribution: uint,
    last-distribution: uint
  }
)

;; Royalty stakeholders for content
(define-map royalty-splits
  { content-id: uint, stakeholder: principal }
  {
    percentage: uint,
    earned-total: uint,
    withdrawn-total: uint,
    role: (string-ascii 20)
  }
)

;; Distribution records
(define-map distributions
  { distribution-id: uint }
  {
    content-id: uint,
    total-amount: uint,
    timestamp: uint,
    triggered-by: principal
  }
)

;; Stakeholder balances
(define-map stakeholder-balances
  { stakeholder: principal }
  { available-balance: uint }
)

;; License payment tracking
(define-map license-payments
  { license-id: uint }
  {
    amount-paid: uint,
    payment-timestamp: uint,
    distributed: bool
  }
)

;; Private functions

(define-private (calculate-platform-fee (amount uint))
  (/ (* amount PLATFORM-FEE) MAX-PERCENTAGE)
)

(define-private (calculate-royalty-amount (total-amount uint) (percentage uint))
  (/ (* total-amount percentage) MAX-PERCENTAGE)
)

(define-private (update-stakeholder-balance (stakeholder principal) (amount uint))
  (let (
    (current-balance (default-to u0 (get available-balance (map-get? stakeholder-balances { stakeholder: stakeholder }))))
  )
    (map-set stakeholder-balances
      { stakeholder: stakeholder }
      { available-balance: (+ current-balance amount) }
    )
  )
)

;; Public functions

;; Setup royalty splits for content (called by content owner)
(define-public (setup-royalty-splits
    (content-id uint)
    (stakeholder principal)
    (percentage uint)
    (role (string-ascii 20))
  )
  (let (
    (caller tx-sender)
  )
    ;; Validate percentage
    (asserts! (<= percentage MAX-PERCENTAGE) ERR-INVALID-PERCENTAGE)
    
    ;; Store stakeholder split
    (map-set royalty-splits
      { content-id: content-id, stakeholder: stakeholder }
      {
        percentage: percentage,
        earned-total: u0,
        withdrawn-total: u0,
        role: role
      }
    )
    
    (ok true)
  )
)

;; Record license payment (called when license is purchased)
(define-public (record-license-payment
    (license-id uint)
    (content-id uint)
    (payment-amount uint)
  )
  (let (
    (caller tx-sender)
    (platform-fee (calculate-platform-fee payment-amount))
    (content-amount (- payment-amount platform-fee))
    (current-revenue (default-to 
      { total-earned: u0, total-distributed: u0, pending-distribution: u0, last-distribution: u0 }
      (map-get? content-revenue { content-id: content-id })))
  )
    ;; Record payment
    (map-set license-payments
      { license-id: license-id }
      {
        amount-paid: payment-amount,
        payment-timestamp: stacks-block-height,
        distributed: false
      }
    )
    
    ;; Update content revenue
    (map-set content-revenue
      { content-id: content-id }
      {
        total-earned: (+ (get total-earned current-revenue) content-amount),
        total-distributed: (get total-distributed current-revenue),
        pending-distribution: (+ (get pending-distribution current-revenue) content-amount),
        last-distribution: (get last-distribution current-revenue)
      }
    )
    
    ;; Update platform earnings
    (var-set total-platform-earnings (+ (var-get total-platform-earnings) platform-fee))
    
    (ok true)
  )
)

;; Distribute royalties for specific content
(define-public (distribute-royalties (content-id uint))
  (let (
    (caller tx-sender)
    (distribution-id (var-get next-distribution-id))
    (revenue-info (unwrap! (map-get? content-revenue { content-id: content-id }) ERR-CONTENT-NOT-FOUND))
    (pending-amount (get pending-distribution revenue-info))
  )
    ;; Check if there's revenue to distribute
    (asserts! (> pending-amount u0) ERR-NO-REVENUE)
    
    ;; Record distribution
    (map-set distributions
      { distribution-id: distribution-id }
      {
        content-id: content-id,
        total-amount: pending-amount,
        timestamp: stacks-block-height,
        triggered-by: caller
      }
    )
    
    ;; Update revenue tracking
    (map-set content-revenue
      { content-id: content-id }
      {
        total-earned: (get total-earned revenue-info),
        total-distributed: (+ (get total-distributed revenue-info) pending-amount),
        pending-distribution: u0,
        last-distribution: stacks-block-height
      }
    )
    
    (var-set next-distribution-id (+ distribution-id u1))
    (ok distribution-id)
  )
)

;; Distribute to specific stakeholder (internal function called during distribution)
(define-public (distribute-to-stakeholder
    (content-id uint)
    (stakeholder principal)
    (total-amount uint)
  )
  (let (
    (split-info (unwrap! (map-get? royalty-splits { content-id: content-id, stakeholder: stakeholder }) ERR-NOT-AUTHORIZED))
    (royalty-amount (calculate-royalty-amount total-amount (get percentage split-info)))
  )
    ;; Update stakeholder's earned total
    (map-set royalty-splits
      { content-id: content-id, stakeholder: stakeholder }
      (merge split-info { earned-total: (+ (get earned-total split-info) royalty-amount) })
    )
    
    ;; Add to stakeholder's available balance
    (update-stakeholder-balance stakeholder royalty-amount)
    
    (ok royalty-amount)
  )
)

;; Withdraw earnings (stakeholder can withdraw their available balance)
(define-public (withdraw-earnings (amount uint))
  (let (
    (caller tx-sender)
    (balance-info (unwrap! (map-get? stakeholder-balances { stakeholder: caller }) ERR-INSUFFICIENT-BALANCE))
    (available-balance (get available-balance balance-info))
  )
    ;; Check sufficient balance
    (asserts! (>= available-balance amount) ERR-INSUFFICIENT-BALANCE)
    
    ;; Update balance
    (map-set stakeholder-balances
      { stakeholder: caller }
      { available-balance: (- available-balance amount) }
    )
    
    ;; Note: In a real implementation, this would transfer STX to the caller
    ;; For this demo, we just update the balance tracking
    
    (ok true)
  )
)

;; Platform functions

(define-public (withdraw-platform-earnings (amount uint))
  (let (
    (caller tx-sender)
    (current-earnings (var-get total-platform-earnings))
  )
    ;; Only platform treasury can withdraw
    (asserts! (is-eq caller (var-get platform-treasury)) ERR-NOT-AUTHORIZED)
    
    ;; Check sufficient balance
    (asserts! (>= current-earnings amount) ERR-INSUFFICIENT-BALANCE)
    
    ;; Update platform earnings
    (var-set total-platform-earnings (- current-earnings amount))
    
    (ok true)
  )
)

(define-public (set-platform-treasury (new-treasury principal))
  (let (
    (caller tx-sender)
  )
    ;; Only current treasury can update
    (asserts! (is-eq caller (var-get platform-treasury)) ERR-NOT-AUTHORIZED)
    
    (var-set platform-treasury new-treasury)
    (ok true)
  )
)

;; Read-only functions

(define-read-only (get-content-revenue (content-id uint))
  (map-get? content-revenue { content-id: content-id })
)

(define-read-only (get-stakeholder-split (content-id uint) (stakeholder principal))
  (map-get? royalty-splits { content-id: content-id, stakeholder: stakeholder })
)

(define-read-only (get-stakeholder-balance (stakeholder principal))
  (map-get? stakeholder-balances { stakeholder: stakeholder })
)

(define-read-only (get-distribution-info (distribution-id uint))
  (map-get? distributions { distribution-id: distribution-id })
)

(define-read-only (get-license-payment (license-id uint))
  (map-get? license-payments { license-id: license-id })
)

(define-read-only (get-platform-earnings)
  (var-get total-platform-earnings)
)

(define-read-only (get-platform-treasury)
  (var-get platform-treasury)
)

(define-read-only (calculate-royalty (amount uint) (percentage uint))
  (calculate-royalty-amount amount percentage)
)
