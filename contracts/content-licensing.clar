;; Digital Rights Management - Content Licensing Contract
;; This contract manages licensing for digital content including music, video, and images
;; with usage tracking and piracy prevention mechanisms.

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-LICENSED (err u101))
(define-constant ERR-INVALID-LICENSE (err u102))
(define-constant ERR-LICENSE-EXPIRED (err u103))
(define-constant ERR-CONTENT-NOT-FOUND (err u104))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u105))
(define-constant ERR-USAGE-LIMIT-EXCEEDED (err u106))

;; License types
(define-constant LICENSE-SINGLE-USE u1)
(define-constant LICENSE-TIME-BASED u2)
(define-constant LICENSE-UNLIMITED u3)

;; Content types
(define-constant TYPE-MUSIC u1)
(define-constant TYPE-VIDEO u2)
(define-constant TYPE-IMAGE u3)

;; Data maps and variables
(define-data-var next-content-id uint u1)
(define-data-var next-license-id uint u1)

;; Content registry
(define-map content-registry
  { content-id: uint }
  {
    owner: principal,
    content-type: uint,
    title: (string-ascii 100),
    hash: (buff 32),
    price-per-license: uint,
    royalty-percentage: uint,
    created-at: uint,
    active: bool
  }
)

;; License registry
(define-map licenses
  { license-id: uint }
  {
    content-id: uint,
    licensee: principal,
    license-type: uint,
    usage-limit: uint,
    usage-count: uint,
    expires-at: uint,
    issued-at: uint,
    active: bool
  }
)

;; Usage tracking
(define-map usage-logs
  { license-id: uint, usage-index: uint }
  {
    timestamp: uint,
    user-agent: (string-ascii 100),
    ip-hash: (buff 20)
  }
)

;; Content ownership verification
(define-map content-owners
  { content-hash: (buff 32) }
  { owner: principal, registered-at: uint }
)

;; Private functions
(define-private (is-content-owner (content-id uint) (caller principal))
  (match (map-get? content-registry { content-id: content-id })
    content (is-eq (get owner content) caller)
    false
  )
)

(define-private (is-license-valid (license-id uint))
  (match (map-get? licenses { license-id: license-id })
    license (and
      (get active license)
      (or
        (is-eq (get license-type license) LICENSE-UNLIMITED)
        (and
          (is-eq (get license-type license) LICENSE-TIME-BASED)
          (> (get expires-at license) stacks-block-height)
        )
        (and
          (is-eq (get license-type license) LICENSE-SINGLE-USE)
          (< (get usage-count license) (get usage-limit license))
        )
      )
    )
    false
  )
)

;; Public functions

;; Register new content
(define-public (register-content 
    (content-type uint)
    (title (string-ascii 100))
    (content-hash (buff 32))
    (price-per-license uint)
    (royalty-percentage uint)
  )
  (let (
    (content-id (var-get next-content-id))
    (caller tx-sender)
  )
    ;; Verify content hasn't been registered by someone else
    (asserts! (is-none (map-get? content-owners { content-hash: content-hash })) ERR-ALREADY-LICENSED)
    
    ;; Store content registration
    (map-set content-registry
      { content-id: content-id }
      {
        owner: caller,
        content-type: content-type,
        title: title,
        hash: content-hash,
        price-per-license: price-per-license,
        royalty-percentage: royalty-percentage,
        created-at: stacks-block-height,
        active: true
      }
    )
    
    ;; Register ownership
    (map-set content-owners
      { content-hash: content-hash }
      { owner: caller, registered-at: stacks-block-height }
    )
    
    (var-set next-content-id (+ content-id u1))
    (ok content-id)
  )
)

;; Purchase license for content
(define-public (purchase-license
    (content-id uint)
    (license-type uint)
    (duration-blocks uint)
    (usage-limit uint)
  )
  (let (
    (license-id (var-get next-license-id))
    (caller tx-sender)
    (content-info (unwrap! (map-get? content-registry { content-id: content-id }) ERR-CONTENT-NOT-FOUND))
    (expires-at (if (is-eq license-type LICENSE-TIME-BASED)
                   (+ stacks-block-height duration-blocks)
                   u0))
  )
    ;; Verify content is active
    (asserts! (get active content-info) ERR-CONTENT-NOT-FOUND)
    
    ;; Store license
    (map-set licenses
      { license-id: license-id }
      {
        content-id: content-id,
        licensee: caller,
        license-type: license-type,
        usage-limit: (if (is-eq license-type LICENSE-SINGLE-USE) usage-limit u0),
        usage-count: u0,
        expires-at: expires-at,
        issued-at: stacks-block-height,
        active: true
      }
    )
    
    (var-set next-license-id (+ license-id u1))
    (ok license-id)
  )
)

;; Record content usage
(define-public (record-usage
    (license-id uint)
    (user-agent (string-ascii 100))
    (ip-hash (buff 20))
  )
  (let (
    (caller tx-sender)
    (license-info (unwrap! (map-get? licenses { license-id: license-id }) ERR-INVALID-LICENSE))
  )
    ;; Verify license belongs to caller
    (asserts! (is-eq (get licensee license-info) caller) ERR-NOT-AUTHORIZED)
    
    ;; Verify license is valid
    (asserts! (is-license-valid license-id) ERR-LICENSE-EXPIRED)
    
    ;; Check usage limits for single-use licenses
    (if (is-eq (get license-type license-info) LICENSE-SINGLE-USE)
      (asserts! (< (get usage-count license-info) (get usage-limit license-info)) ERR-USAGE-LIMIT-EXCEEDED)
      true
    )
    
    ;; Log usage
    (map-set usage-logs
      { license-id: license-id, usage-index: (get usage-count license-info) }
      {
        timestamp: stacks-block-height,
        user-agent: user-agent,
        ip-hash: ip-hash
      }
    )
    
    ;; Update usage count
    (map-set licenses
      { license-id: license-id }
      (merge license-info { usage-count: (+ (get usage-count license-info) u1) })
    )
    
    (ok true)
  )
)

;; Revoke license (content owner only)
(define-public (revoke-license (license-id uint))
  (let (
    (caller tx-sender)
    (license-info (unwrap! (map-get? licenses { license-id: license-id }) ERR-INVALID-LICENSE))
    (content-info (unwrap! (map-get? content-registry { content-id: (get content-id license-info) }) ERR-CONTENT-NOT-FOUND))
  )
    ;; Verify caller is content owner
    (asserts! (is-eq (get owner content-info) caller) ERR-NOT-AUTHORIZED)
    
    ;; Deactivate license
    (map-set licenses
      { license-id: license-id }
      (merge license-info { active: false })
    )
    
    (ok true)
  )
)

;; Read-only functions

(define-read-only (get-content-info (content-id uint))
  (map-get? content-registry { content-id: content-id })
)

(define-read-only (get-license-info (license-id uint))
  (map-get? licenses { license-id: license-id })
)

(define-read-only (verify-license (license-id uint))
  (is-license-valid license-id)
)

(define-read-only (get-usage-count (license-id uint))
  (match (map-get? licenses { license-id: license-id })
    license (some (get usage-count license))
    none
  )
)

(define-read-only (get-content-owner (content-hash (buff 32)))
  (map-get? content-owners { content-hash: content-hash })
)
