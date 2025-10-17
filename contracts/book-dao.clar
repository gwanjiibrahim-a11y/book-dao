;; title: book-dao
;; version: 1.0.0
;; summary: DAO governance contract for community-driven indie publishing
;; description: Manages book proposals, author registration, voting mechanisms, and governance

;; Error constants
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-input (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-voting-closed (err u105))
(define-constant err-voting-open (err u106))
(define-constant err-insufficient-reputation (err u107))
(define-constant err-already-voted (err u108))
(define-constant err-proposal-not-active (err u109))

;; Status constants
(define-constant status-pending u0)
(define-constant status-active u1)
(define-constant status-approved u2)
(define-constant status-rejected u3)
(define-constant status-completed u4)

;; Voting periods and thresholds
(define-constant voting-period u1008) ;; approximately 1 week in blocks
(define-constant min-votes-threshold u10)
(define-constant approval-threshold u60) ;; 60% approval needed
(define-constant min-reputation-to-propose u100)
(define-constant reputation-per-successful-book u50)

;; Contract owner
(define-data-var contract-owner principal tx-sender)
(define-data-var next-proposal-id uint u1)
(define-data-var total-members uint u0)
(define-data-var dao-treasury uint u0)

;; Author registration data
(define-map authors principal {
  registered-at: uint,
  reputation: uint,
  books-published: uint,
  total-earnings: uint,
  verified: bool
})

;; Book proposal data
(define-map proposals uint {
  id: uint,
  author: principal,
  title: (string-ascii 100),
  description: (string-ascii 500),
  genre: (string-ascii 50),
  funding-goal: uint,
  created-at: uint,
  voting-ends-at: uint,
  status: uint,
  votes-for: uint,
  votes-against: uint,
  total-voters: uint
})

;; Voting records
(define-map votes { proposal-id: uint, voter: principal } {
  vote: bool,
  voting-power: uint,
  voted-at: uint
})

;; Member voting power based on participation and stake
(define-map member-power principal {
  voting-power: uint,
  participation-score: uint,
  stake: uint,
  joined-at: uint
})

;; DAO member registry
(define-map dao-members principal {
  joined-at: uint,
  is-active: bool,
  proposals-created: uint,
  votes-cast: uint
})

;; Register as an author in the DAO
(define-public (register-author)
  (let (
    (caller tx-sender)
    (current-block stacks-block-height)
  )
    (asserts! (is-none (map-get? authors caller)) err-already-exists)
    (map-set authors caller {
      registered-at: current-block,
      reputation: u0,
      books-published: u0,
      total-earnings: u0,
      verified: false
    })
    ;; Also register as DAO member
    (map-set dao-members caller {
      joined-at: current-block,
      is-active: true,
      proposals-created: u0,
      votes-cast: u0
    })
    ;; Set initial voting power
    (map-set member-power caller {
      voting-power: u1,
      participation-score: u0,
      stake: u0,
      joined-at: current-block
    })
    (var-set total-members (+ (var-get total-members) u1))
    (ok true)
  )
)

;; Join the DAO as a member (readers, investors)
(define-public (join-dao)
  (let (
    (caller tx-sender)
    (current-block stacks-block-height)
  )
    (asserts! (is-none (map-get? dao-members caller)) err-already-exists)
    (map-set dao-members caller {
      joined-at: current-block,
      is-active: true,
      proposals-created: u0,
      votes-cast: u0
    })
    (map-set member-power caller {
      voting-power: u1,
      participation-score: u0,
      stake: u0,
      joined-at: current-block
    })
    (var-set total-members (+ (var-get total-members) u1))
    (ok true)
  )
)

;; Submit a book proposal for community voting
(define-public (submit-proposal (title (string-ascii 100)) (description (string-ascii 500)) (genre (string-ascii 50)) (funding-goal uint))
  (let (
    (caller tx-sender)
    (proposal-id (var-get next-proposal-id))
    (current-block stacks-block-height)
    (author-data (unwrap! (map-get? authors caller) err-unauthorized))
  )
    ;; Check if author has sufficient reputation to propose
    (asserts! (>= (get reputation author-data) min-reputation-to-propose) err-insufficient-reputation)
    (asserts! (> funding-goal u0) err-invalid-input)
    (asserts! (> (len title) u0) err-invalid-input)
    
    ;; Create the proposal
    (map-set proposals proposal-id {
      id: proposal-id,
      author: caller,
      title: title,
      description: description,
      genre: genre,
      funding-goal: funding-goal,
      created-at: current-block,
      voting-ends-at: (+ current-block voting-period),
      status: status-active,
      votes-for: u0,
      votes-against: u0,
      total-voters: u0
    })
    
    ;; Update author's proposal count
    (match (map-get? dao-members caller)
      member-info (map-set dao-members caller 
        (merge member-info { proposals-created: (+ (get proposals-created member-info) u1) }))
      false
    )
    
    ;; Increment next proposal ID
    (var-set next-proposal-id (+ proposal-id u1))
    (ok proposal-id)
  )
)

;; Vote on a proposal
(define-public (vote-on-proposal (proposal-id uint) (vote bool))
  (let (
    (caller tx-sender)
    (current-block stacks-block-height)
    (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
    (voter-power (unwrap! (map-get? member-power caller) err-unauthorized))
  )
    ;; Check if proposal is active and voting is still open
    (asserts! (is-eq (get status proposal) status-active) err-proposal-not-active)
    (asserts! (<= current-block (get voting-ends-at proposal)) err-voting-closed)
    
    ;; Check if user hasn't voted yet
    (asserts! (is-none (map-get? votes { proposal-id: proposal-id, voter: caller })) err-already-voted)
    
    ;; Record the vote
    (map-set votes { proposal-id: proposal-id, voter: caller } {
      vote: vote,
      voting-power: (get voting-power voter-power),
      voted-at: current-block
    })
    
    ;; Update proposal vote counts
    (let (
      (voting-power (get voting-power voter-power))
      (new-votes-for (if vote (+ (get votes-for proposal) voting-power) (get votes-for proposal)))
      (new-votes-against (if vote (get votes-against proposal) (+ (get votes-against proposal) voting-power)))
      (new-total-voters (+ (get total-voters proposal) u1))
    )
      (map-set proposals proposal-id 
        (merge proposal {
          votes-for: new-votes-for,
          votes-against: new-votes-against,
          total-voters: new-total-voters
        })
      )
    )
    
    ;; Update member's vote count and participation
    (match (map-get? dao-members caller)
      member-info (map-set dao-members caller 
        (merge member-info { votes-cast: (+ (get votes-cast member-info) u1) }))
      false
    )
    
    ;; Increase participation score
    (map-set member-power caller 
      (merge voter-power { 
        participation-score: (+ (get participation-score voter-power) u1) 
      })
    )
    
    (ok true)
  )
)

;; Finalize voting on a proposal
(define-public (finalize-proposal (proposal-id uint))
  (let (
    (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
    (current-block stacks-block-height)
    (total-votes (+ (get votes-for proposal) (get votes-against proposal)))
    (approval-rate (if (> total-votes u0) (/ (* (get votes-for proposal) u100) total-votes) u0))
  )
    ;; Check if voting period has ended
    (asserts! (> current-block (get voting-ends-at proposal)) err-voting-open)
    (asserts! (is-eq (get status proposal) status-active) err-proposal-not-active)
    
    ;; Check if minimum votes threshold is met
    (let (
      (new-status (if (and (>= (get total-voters proposal) min-votes-threshold)
                          (>= approval-rate approval-threshold))
                     status-approved
                     status-rejected))
    )
      ;; Update proposal status
      (map-set proposals proposal-id 
        (merge proposal { status: new-status })
      )
      
      ;; If approved, update author reputation
      (if (is-eq new-status status-approved)
        (match (map-get? authors (get author proposal))
          author-data (map-set authors (get author proposal)
            (merge author-data { 
              reputation: (+ (get reputation author-data) u25) 
            }))
          false
        )
        false
      )
      
      (ok new-status)
    )
  )
)

;; Update author reputation after successful book completion
(define-public (complete-book-project (proposal-id uint) (earnings uint))
  (let (
    (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
    (caller tx-sender)
  )
    ;; Only contract owner can mark projects as complete
    (asserts! (is-eq caller (var-get contract-owner)) err-owner-only)
    (asserts! (is-eq (get status proposal) status-approved) err-proposal-not-active)
    
    ;; Update proposal status
    (map-set proposals proposal-id 
      (merge proposal { status: status-completed })
    )
    
    ;; Update author's stats
    (match (map-get? authors (get author proposal))
      author-data (map-set authors (get author proposal)
        (merge author-data { 
          reputation: (+ (get reputation author-data) reputation-per-successful-book),
          books-published: (+ (get books-published author-data) u1),
          total-earnings: (+ (get total-earnings author-data) earnings),
          verified: true
        }))
      false
    )
    
    (ok true)
  )
)

;; Read-only functions

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

;; Get author information
(define-read-only (get-author-info (author principal))
  (map-get? authors author)
)

;; Get member information
(define-read-only (get-member-info (member principal))
  (map-get? dao-members member)
)

;; Get member voting power
(define-read-only (get-voting-power (member principal))
  (map-get? member-power member)
)

;; Get vote record
(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes { proposal-id: proposal-id, voter: voter })
)

;; Get DAO statistics
(define-read-only (get-dao-stats)
  {
    total-members: (var-get total-members),
    total-proposals: (- (var-get next-proposal-id) u1),
    treasury: (var-get dao-treasury)
  }
)

;; Check if user can propose
(define-read-only (can-propose (author principal))
  (match (map-get? authors author)
    author-data (>= (get reputation author-data) min-reputation-to-propose)
    false
  )
)

;; Get active proposals (helper function)
(define-read-only (is-proposal-active (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal (and 
      (is-eq (get status proposal) status-active)
      (<= stacks-block-height (get voting-ends-at proposal))
    )
    false
  )
)

;; Admin function to verify authors
(define-public (verify-author (author principal))
  (let (
    (caller tx-sender)
  )
    (asserts! (is-eq caller (var-get contract-owner)) err-owner-only)
    (match (map-get? authors author)
      author-data (begin
        (map-set authors author (merge author-data { verified: true }))
        (ok true)
      )
      err-not-found
    )
  )
)
