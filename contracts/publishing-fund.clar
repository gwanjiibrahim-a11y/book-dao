;; title: publishing-fund
;; version: 1.0.0
;; summary: Financial management contract for BookDAO publishing platform
;; description: Handles funding pools, revenue distribution, royalty calculations, and payments

;; Error constants
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-unauthorized (err u202))
(define-constant err-invalid-input (err u203))
(define-constant err-insufficient-funds (err u204))
(define-constant err-already-funded (err u205))
(define-constant err-funding-not-complete (err u206))
(define-constant err-invalid-percentage (err u207))
(define-constant err-already-claimed (err u208))
(define-constant err-no-earnings (err u209))

;; Financial constants
(define-constant dao-fee-percentage u5) ;; 5% platform fee
(define-constant author-royalty-percentage u70) ;; 70% to author
(define-constant community-pool-percentage u25) ;; 25% to community pool
(define-constant min-funding-amount u100) ;; Minimum STX for funding
(define-constant max-funding-goal u100000) ;; Maximum funding goal in STX

;; Contract owner and state
(define-data-var contract-owner principal tx-sender)
(define-data-var total-funds-raised uint u0)
(define-data-var total-books-funded uint u0)
(define-data-var community-treasury uint u0)
(define-data-var platform-earnings uint u0)

;; Funding pools for approved book projects
(define-map funding-pools uint {
  proposal-id: uint,
  target-amount: uint,
  current-amount: uint,
  author: principal,
  funding-deadline: uint,
  is-funded: bool,
  total-contributors: uint,
  funds-released: bool
})

;; Individual contributor records
(define-map contributions { pool-id: uint, contributor: principal } {
  amount: uint,
  contributed-at: uint,
  refunded: bool
})

;; Book revenue and earnings tracking
(define-map book-earnings uint {
  proposal-id: uint,
  total-revenue: uint,
  author-earned: uint,
  community-earned: uint,
  platform-earned: uint,
  last-distribution: uint
})

;; Contributor investment tracking
(define-map contributor-stats principal {
  total-contributed: uint,
  successful-investments: uint,
  total-returns: uint,
  active-investments: uint
})

;; Royalty distribution records
(define-map royalty-claims { proposal-id: uint, recipient: principal } {
  total-claimable: uint,
  total-claimed: uint,
  last-claim: uint
})

;; Funding milestone tracking
(define-map funding-milestones uint {
  proposal-id: uint,
  milestone-25: bool,
  milestone-50: bool,
  milestone-75: bool,
  milestone-100: bool
})

;; Create a funding pool for an approved proposal
(define-public (create-funding-pool (proposal-id uint) (target-amount uint) (author principal) (deadline uint))
  (let (
    (caller tx-sender)
    (current-block stacks-block-height)
  )
    ;; Only contract owner can create pools
    (asserts! (is-eq caller (var-get contract-owner)) err-owner-only)
    (asserts! (is-none (map-get? funding-pools proposal-id)) err-already-funded)
    (asserts! (and (>= target-amount min-funding-amount) (<= target-amount max-funding-goal)) err-invalid-input)
    (asserts! (> deadline current-block) err-invalid-input)
    
    ;; Create the funding pool
    (map-set funding-pools proposal-id {
      proposal-id: proposal-id,
      target-amount: target-amount,
      current-amount: u0,
      author: author,
      funding-deadline: deadline,
      is-funded: false,
      total-contributors: u0,
      funds-released: false
    })
    
    ;; Initialize milestones
    (map-set funding-milestones proposal-id {
      proposal-id: proposal-id,
      milestone-25: false,
      milestone-50: false,
      milestone-75: false,
      milestone-100: false
    })
    
    ;; Initialize earnings tracking
    (map-set book-earnings proposal-id {
      proposal-id: proposal-id,
      total-revenue: u0,
      author-earned: u0,
      community-earned: u0,
      platform-earned: u0,
      last-distribution: u0
    })
    
    (ok proposal-id)
  )
)

;; Contribute to a funding pool
(define-public (contribute-to-pool (proposal-id uint) (amount uint))
  (let (
    (caller tx-sender)
    (current-block stacks-block-height)
    (pool (unwrap! (map-get? funding-pools proposal-id) err-not-found))
    (existing-contribution (map-get? contributions { pool-id: proposal-id, contributor: caller }))
  )
    ;; Check funding conditions
    (asserts! (< current-block (get funding-deadline pool)) err-invalid-input)
    (asserts! (not (get is-funded pool)) err-already-funded)
    (asserts! (>= amount min-funding-amount) err-invalid-input)
    
    ;; Transfer STX to contract
    (try! (stx-transfer? amount caller (as-contract tx-sender)))
    
    ;; Update or create contribution record
    (match existing-contribution
      contribution (map-set contributions { pool-id: proposal-id, contributor: caller }
        (merge contribution { 
          amount: (+ (get amount contribution) amount)
        }))
      (begin
        (map-set contributions { pool-id: proposal-id, contributor: caller } {
          amount: amount,
          contributed-at: current-block,
          refunded: false
        })
        ;; Increment contributor count
        (map-set funding-pools proposal-id 
          (merge pool { total-contributors: (+ (get total-contributors pool) u1) }))
      )
    )
    
    ;; Update pool amount
    (let (
      (new-amount (+ (get current-amount pool) amount))
      (funding-complete (>= new-amount (get target-amount pool)))
    )
      (map-set funding-pools proposal-id 
        (merge pool { 
          current-amount: new-amount,
          is-funded: funding-complete
        })
      )
      
      ;; Update contributor stats
      (match (map-get? contributor-stats caller)
        stats (map-set contributor-stats caller 
          (merge stats {
            total-contributed: (+ (get total-contributed stats) amount),
            active-investments: (+ (get active-investments stats) u1)
          }))
        (map-set contributor-stats caller {
          total-contributed: amount,
          successful-investments: u0,
          total-returns: u0,
          active-investments: u1
        })
      )
      
      ;; Update global stats
      (var-set total-funds-raised (+ (var-get total-funds-raised) amount))
      
      ;; Check and update milestones
      (try! (update-funding-milestones proposal-id new-amount (get target-amount pool)))
      
      (if funding-complete
        (begin
          (var-set total-books-funded (+ (var-get total-books-funded) u1))
          (ok { funded: true, amount: new-amount })
        )
        (ok { funded: false, amount: new-amount })
      )
    )
  )
)

;; Release funds to author after successful funding
(define-public (release-funds (proposal-id uint))
  (let (
    (caller tx-sender)
    (pool (unwrap! (map-get? funding-pools proposal-id) err-not-found))
  )
    ;; Only contract owner can release funds
    (asserts! (is-eq caller (var-get contract-owner)) err-owner-only)
    (asserts! (get is-funded pool) err-funding-not-complete)
    (asserts! (not (get funds-released pool)) err-already-funded)
    
    ;; Calculate amounts
    (let (
      (total-amount (get current-amount pool))
      (platform-fee (/ (* total-amount dao-fee-percentage) u100))
      (author-amount (- total-amount platform-fee))
    )
      ;; Transfer funds to author
      (try! (as-contract (stx-transfer? author-amount tx-sender (get author pool))))
      
      ;; Update platform earnings
      (var-set platform-earnings (+ (var-get platform-earnings) platform-fee))
      
      ;; Mark funds as released
      (map-set funding-pools proposal-id 
        (merge pool { funds-released: true })
      )
      
      (ok { author-received: author-amount, platform-fee: platform-fee })
    )
  )
)

;; Record book sales revenue and distribute royalties
(define-public (record-revenue (proposal-id uint) (revenue-amount uint))
  (let (
    (caller tx-sender)
    (current-block stacks-block-height)
    (earnings (unwrap! (map-get? book-earnings proposal-id) err-not-found))
    (pool (unwrap! (map-get? funding-pools proposal-id) err-not-found))
  )
    ;; Only contract owner can record revenue
    (asserts! (is-eq caller (var-get contract-owner)) err-owner-only)
    (asserts! (> revenue-amount u0) err-invalid-input)
    
    ;; Calculate distribution
    (let (
      (author-share (/ (* revenue-amount author-royalty-percentage) u100))
      (community-share (/ (* revenue-amount community-pool-percentage) u100))
      (platform-share (- revenue-amount (+ author-share community-share)))
    )
      ;; Update earnings record
      (map-set book-earnings proposal-id {
        proposal-id: proposal-id,
        total-revenue: (+ (get total-revenue earnings) revenue-amount),
        author-earned: (+ (get author-earned earnings) author-share),
        community-earned: (+ (get community-earned earnings) community-share),
        platform-earned: (+ (get platform-earned earnings) platform-share),
        last-distribution: current-block
      })
      
      ;; Update global treasury
      (var-set community-treasury (+ (var-get community-treasury) community-share))
      (var-set platform-earnings (+ (var-get platform-earnings) platform-share))
      
      ;; Create royalty claims for author
      (match (map-get? royalty-claims { proposal-id: proposal-id, recipient: (get author pool) })
        existing-claim (map-set royalty-claims { proposal-id: proposal-id, recipient: (get author pool) }
          (merge existing-claim {
            total-claimable: (+ (get total-claimable existing-claim) author-share)
          }))
        (map-set royalty-claims { proposal-id: proposal-id, recipient: (get author pool) } {
          total-claimable: author-share,
          total-claimed: u0,
          last-claim: u0
        })
      )
      
      (ok { 
        author-share: author-share,
        community-share: community-share,
        platform-share: platform-share
      })
    )
  )
)

;; Claim royalty payments
(define-public (claim-royalties (proposal-id uint))
  (let (
    (caller tx-sender)
    (current-block stacks-block-height)
    (claim (unwrap! (map-get? royalty-claims { proposal-id: proposal-id, recipient: caller }) err-not-found))
    (claimable-amount (- (get total-claimable claim) (get total-claimed claim)))
  )
    (asserts! (> claimable-amount u0) err-no-earnings)
    
    ;; Transfer royalties to recipient
    (try! (as-contract (stx-transfer? claimable-amount tx-sender caller)))
    
    ;; Update claim record
    (map-set royalty-claims { proposal-id: proposal-id, recipient: caller }
      (merge claim {
        total-claimed: (get total-claimable claim),
        last-claim: current-block
      })
    )
    
    (ok claimable-amount)
  )
)

;; Refund contributors if funding fails
(define-public (refund-contributor (proposal-id uint) (contributor principal))
  (let (
    (caller tx-sender)
    (pool (unwrap! (map-get? funding-pools proposal-id) err-not-found))
    (contribution (unwrap! (map-get? contributions { pool-id: proposal-id, contributor: contributor }) err-not-found))
    (current-block stacks-block-height)
  )
    ;; Only refund if funding failed and deadline passed
    (asserts! (is-eq caller (var-get contract-owner)) err-owner-only)
    (asserts! (not (get is-funded pool)) err-already-funded)
    (asserts! (> current-block (get funding-deadline pool)) err-invalid-input)
    (asserts! (not (get refunded contribution)) err-already-claimed)
    
    ;; Transfer refund
    (try! (as-contract (stx-transfer? (get amount contribution) tx-sender contributor)))
    
    ;; Mark as refunded
    (map-set contributions { pool-id: proposal-id, contributor: contributor }
      (merge contribution { refunded: true })
    )
    
    (ok (get amount contribution))
  )
)

;; Private function to update funding milestones
(define-private (update-funding-milestones (proposal-id uint) (current-amount uint) (target-amount uint))
  (let (
    (milestones (unwrap! (map-get? funding-milestones proposal-id) err-not-found))
    (percentage (/ (* current-amount u100) target-amount))
  )
    (map-set funding-milestones proposal-id {
      proposal-id: proposal-id,
      milestone-25: (or (get milestone-25 milestones) (>= percentage u25)),
      milestone-50: (or (get milestone-50 milestones) (>= percentage u50)),
      milestone-75: (or (get milestone-75 milestones) (>= percentage u75)),
      milestone-100: (or (get milestone-100 milestones) (>= percentage u100))
    })
    (ok true)
  )
)

;; Read-only functions

;; Get funding pool information
(define-read-only (get-funding-pool (proposal-id uint))
  (map-get? funding-pools proposal-id)
)

;; Get contributor information
(define-read-only (get-contribution (proposal-id uint) (contributor principal))
  (map-get? contributions { pool-id: proposal-id, contributor: contributor })
)

;; Get book earnings
(define-read-only (get-book-earnings (proposal-id uint))
  (map-get? book-earnings proposal-id)
)

;; Get contributor stats
(define-read-only (get-contributor-stats (contributor principal))
  (map-get? contributor-stats contributor)
)

;; Get royalty claims
(define-read-only (get-royalty-claims (proposal-id uint) (recipient principal))
  (map-get? royalty-claims { proposal-id: proposal-id, recipient: recipient })
)

;; Get funding milestones
(define-read-only (get-funding-milestones (proposal-id uint))
  (map-get? funding-milestones proposal-id)
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-funds-raised: (var-get total-funds-raised),
    total-books-funded: (var-get total-books-funded),
    community-treasury: (var-get community-treasury),
    platform-earnings: (var-get platform-earnings)
  }
)

;; Calculate funding progress
(define-read-only (get-funding-progress (proposal-id uint))
  (match (map-get? funding-pools proposal-id)
    pool (let (
      (percentage (/ (* (get current-amount pool) u100) (get target-amount pool)))
    )
      (some {
        current: (get current-amount pool),
        target: (get target-amount pool),
        percentage: percentage,
        is-funded: (get is-funded pool)
      })
    )
    none
  )
)

;; Check if funding deadline has passed
(define-read-only (is-funding-expired (proposal-id uint))
  (match (map-get? funding-pools proposal-id)
    pool (> stacks-block-height (get funding-deadline pool))
    false
  )
)

;; Admin function to withdraw platform earnings
(define-public (withdraw-platform-earnings (amount uint))
  (let (
    (caller tx-sender)
    (available-earnings (var-get platform-earnings))
  )
    (asserts! (is-eq caller (var-get contract-owner)) err-owner-only)
    (asserts! (<= amount available-earnings) err-insufficient-funds)
    
    ;; Transfer earnings to owner
    (try! (as-contract (stx-transfer? amount tx-sender caller)))
    
    ;; Update earnings balance
    (var-set platform-earnings (- available-earnings amount))
    
    (ok amount)
  )
)
