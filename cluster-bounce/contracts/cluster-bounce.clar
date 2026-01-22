;; ClusterBounce DAO Governance Contract
;; A reputation-weighted DAO with cluster-based expertise and elastic consensus
;; Line endings: LF only (Unix-style)

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-param (err u104))
(define-constant err-proposal-expired (err u105))
(define-constant err-already-voted (err u106))
(define-constant err-insufficient-reputation (err u107))

;; Data Variables
(define-data-var proposal-id-nonce uint u0)
(define-data-var cluster-id-nonce uint u0)
(define-data-var min-reputation-to-propose uint u100)
(define-data-var proposal-duration uint u1440) ;; ~10 days in blocks

;; Data Maps

;; Member reputation across different clusters
(define-map member-reputation 
  { member: principal, cluster-id: uint }
  { reputation: uint, last-updated: uint }
)

;; Cluster definitions
(define-map clusters
  { cluster-id: uint }
  { 
    name: (string-ascii 50),
    description: (string-ascii 200),
    member-count: uint,
    created-at: uint
  }
)

;; Member cluster membership
(define-map cluster-members
  { member: principal, cluster-id: uint }
  { joined-at: uint, is-active: bool }
)

;; Proposals
(define-map proposals
  { proposal-id: uint }
  {
    proposer: principal,
    cluster-id: uint,
    title: (string-ascii 100),
    description: (string-ascii 500),
    votes-for: uint,
    votes-against: uint,
    created-at: uint,
    expires-at: uint,
    executed: bool,
    status: (string-ascii 20)
  }
)

;; Voting records
(define-map votes
  { proposal-id: uint, voter: principal }
  { 
    vote-power: uint,
    vote-for: bool,
    voted-at: uint
  }
)

;; Delegation tracking
(define-map delegations
  { delegator: principal, cluster-id: uint }
  { 
    delegate: principal,
    delegated-at: uint,
    is-active: bool
  }
)

;; Read-only functions

(define-read-only (get-member-reputation (member principal) (cluster-id uint))
  (default-to 
    { reputation: u0, last-updated: u0 }
    (map-get? member-reputation { member: member, cluster-id: cluster-id })
  )
)

(define-read-only (get-cluster (cluster-id uint))
  (map-get? clusters { cluster-id: cluster-id })
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (calculate-voting-power (member principal) (cluster-id uint))
  (let (
    (rep (get reputation (get-member-reputation member cluster-id)))
  )
    ;; Quadratic voting: square root of reputation
    ;; Simplified as linear for Clarity (would use sqrt in production)
    (/ rep u10)
  )
)

(define-read-only (is-proposal-active (proposal-id uint))
  (match (get-proposal proposal-id)
    proposal (and 
      (< block-height (get expires-at proposal))
      (not (get executed proposal))
    )
    false
  )
)

;; Public functions

(define-public (create-cluster (name (string-ascii 50)) (description (string-ascii 200)))
  (let (
    (new-cluster-id (+ (var-get cluster-id-nonce) u1))
  )
    (asserts! (> (len name) u0) err-invalid-param)
    (map-set clusters
      { cluster-id: new-cluster-id }
      {
        name: name,
        description: description,
        member-count: u0,
        created-at: block-height
      }
    )
    (var-set cluster-id-nonce new-cluster-id)
    (ok new-cluster-id)
  )
)

(define-public (join-cluster (cluster-id uint))
  (let (
    (cluster (unwrap! (get-cluster cluster-id) err-not-found))
    (current-membership (map-get? cluster-members { member: tx-sender, cluster-id: cluster-id }))
  )
    (asserts! (is-none current-membership) err-already-exists)
    
    ;; Add member to cluster
    (map-set cluster-members
      { member: tx-sender, cluster-id: cluster-id }
      { joined-at: block-height, is-active: true }
    )
    
    ;; Initialize reputation
    (map-set member-reputation
      { member: tx-sender, cluster-id: cluster-id }
      { reputation: u50, last-updated: block-height }
    )
    
    ;; Update cluster member count
    (map-set clusters
      { cluster-id: cluster-id }
      (merge cluster { member-count: (+ (get member-count cluster) u1) })
    )
    
    (ok true)
  )
)

(define-public (create-proposal 
  (cluster-id uint) 
  (title (string-ascii 100)) 
  (description (string-ascii 500))
)
  (let (
    (new-proposal-id (+ (var-get proposal-id-nonce) u1))
    (proposer-rep (get reputation (get-member-reputation tx-sender cluster-id)))
  )
    (asserts! (>= proposer-rep (var-get min-reputation-to-propose)) err-insufficient-reputation)
    (asserts! (> (len title) u0) err-invalid-param)
    
    (map-set proposals
      { proposal-id: new-proposal-id }
      {
        proposer: tx-sender,
        cluster-id: cluster-id,
        title: title,
        description: description,
        votes-for: u0,
        votes-against: u0,
        created-at: block-height,
        expires-at: (+ block-height (var-get proposal-duration)),
        executed: false,
        status: "active"
      }
    )
    
    (var-set proposal-id-nonce new-proposal-id)
    (ok new-proposal-id)
  )
)

(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
  (let (
    (proposal (unwrap! (get-proposal proposal-id) err-not-found))
    (cluster-id (get cluster-id proposal))
    (voting-power (calculate-voting-power tx-sender cluster-id))
    (existing-vote (map-get? votes { proposal-id: proposal-id, voter: tx-sender }))
  )
    (asserts! (is-none existing-vote) err-already-voted)
    (asserts! (is-proposal-active proposal-id) err-proposal-expired)
    (asserts! (> voting-power u0) err-insufficient-reputation)
    
    ;; Record vote
    (map-set votes
      { proposal-id: proposal-id, voter: tx-sender }
      {
        vote-power: voting-power,
        vote-for: vote-for,
        voted-at: block-height
      }
    )
    
    ;; Update proposal vote counts
    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal {
        votes-for: (if vote-for (+ (get votes-for proposal) voting-power) (get votes-for proposal)),
        votes-against: (if vote-for (get votes-against proposal) (+ (get votes-against proposal) voting-power))
      })
    )
    
    ;; Increase voter reputation slightly for participation
    (unwrap-panic (increase-reputation tx-sender cluster-id u5))
    
    (ok true)
  )
)

(define-public (delegate-vote (cluster-id uint) (delegate principal))
  (begin
    (asserts! (not (is-eq tx-sender delegate)) err-invalid-param)
    
    (map-set delegations
      { delegator: tx-sender, cluster-id: cluster-id }
      {
        delegate: delegate,
        delegated-at: block-height,
        is-active: true
      }
    )
    
    (ok true)
  )
)

(define-public (revoke-delegation (cluster-id uint))
  (let (
    (delegation (unwrap! (map-get? delegations { delegator: tx-sender, cluster-id: cluster-id }) err-not-found))
  )
    (map-set delegations
      { delegator: tx-sender, cluster-id: cluster-id }
      (merge delegation { is-active: false })
    )
    
    (ok true)
  )
)

(define-public (execute-proposal (proposal-id uint))
  (let (
    (proposal (unwrap! (get-proposal proposal-id) err-not-found))
  )
    (asserts! (>= block-height (get expires-at proposal)) err-invalid-param)
    (asserts! (not (get executed proposal)) err-already-exists)
    (asserts! (> (get votes-for proposal) (get votes-against proposal)) err-unauthorized)
    
    ;; Mark as executed
    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal { 
        executed: true,
        status: "executed"
      })
    )
    
    ;; Reward proposer with reputation
    (unwrap-panic (increase-reputation (get proposer proposal) (get cluster-id proposal) u20))
    
    (ok true)
  )
)

;; Private functions

(define-private (increase-reputation (member principal) (cluster-id uint) (amount uint))
  (let (
    (current-rep (get-member-reputation member cluster-id))
  )
    (map-set member-reputation
      { member: member, cluster-id: cluster-id }
      {
        reputation: (+ (get reputation current-rep) amount),
        last-updated: block-height
      }
    )
    (ok true)
  )
)

;; Admin functions

(define-public (set-min-reputation (new-min uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set min-reputation-to-propose new-min)
    (ok true)
  )
)

(define-public (set-proposal-duration (new-duration uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set proposal-duration new-duration)
    (ok true)
  )
)