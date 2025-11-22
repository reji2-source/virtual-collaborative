;; VirtualCollaborative - Blockchain-Powered Creative Collaboration Platform
;; A revolutionary system for tracking artistic contributions with Creative DNA markers and fair compensation

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u300))
(define-constant err-not-found (err u301))
(define-constant err-already-exists (err u302))
(define-constant err-unauthorized (err u303))
(define-constant err-invalid-contribution (err u304))
(define-constant err-insufficient-stake (err u305))
(define-constant err-invalid-weight (err u306))
(define-constant err-pool-closed (err u307))
(define-constant err-already-validated (err u308))

;; Minimum reputation stake for validation
(define-constant min-reputation-stake u100)

;; Maximum contribution weight (100%)
(define-constant max-contribution-weight u10000)

;; Data Variables
(define-data-var next-project-id uint u1)
(define-data-var next-contribution-id uint u1)
(define-data-var next-pool-id uint u1)
(define-data-var platform-royalty-percentage uint u200) ;; 2% platform fee

;; Data Maps

;; Artist profiles with portable reputation scores
(define-map artist-profiles
  principal
  {
    reputation-score: uint,
    total-contributions: uint,
    total-collaborations: uint,
    total-earnings: uint,
    reputation-staked: uint,
    validation-accuracy: uint, ;; Percentage of successful validations
    joined-at: uint,
    is-active: bool
  }
)

;; Collaborative projects with Creative DNA tracking
(define-map collaborative-projects
  uint ;; project-id
  {
    project-name: (string-utf8 256),
    lead-artist: principal,
    ipfs-hash: (string-ascii 128), ;; IPFS storage for creation process
    metadata-uri: (string-ascii 256),
    total-contributions: uint,
    creation-timestamp: uint,
    is-finalized: bool,
    total-royalties-earned: uint
  }
)

;; Individual contributions with genetic markers
(define-map contributions
  uint ;; contribution-id
  {
    project-id: uint,
    contributor: principal,
    contribution-type: (string-ascii 64), ;; color, composition, technique, concept, etc.
    creative-dna: (buff 32), ;; Unique genetic marker for contribution
    ipfs-contribution-hash: (string-ascii 128),
    timestamp: uint,
    contribution-weight: uint, ;; Basis points (100 = 1%)
    validation-count: uint,
    is-validated: bool
  }
)

;; Contribution validation by peer artists
(define-map contribution-validations
  { contribution-id: uint, validator: principal }
  {
    is-approved: bool,
    suggested-weight: uint,
    validation-timestamp: uint,
    reputation-staked: uint
  }
)

;; Creative Pools for collaborative enhancement
(define-map creative-pools
  uint ;; pool-id
  {
    pool-name: (string-utf8 256),
    creator: principal,
    base-work-ipfs: (string-ascii 128),
    enhancement-types: (string-ascii 256), ;; Comma-separated allowed enhancements
    pool-status: (string-ascii 20), ;; open, closed, finalized
    min-contribution-stake: uint,
    total-contributors: uint,
    created-at: uint,
    deadline: uint
  }
)

;; Pool contributions tracking
(define-map pool-contributions
  { pool-id: uint, contributor: principal }
  {
    contribution-id: uint,
    enhancement-ipfs: (string-ascii 128),
    contribution-weight: uint,
    peer-votes: uint,
    earnings-share: uint,
    submitted-at: uint
  }
)

;; Royalty distribution records
(define-map royalty-distributions
  { project-id: uint, contributor: principal }
  {
    total-weight: uint,
    total-earned: uint,
    last-distribution: uint,
    pending-withdrawal: uint
  }
)

;; IP protection and arbitration records
(define-map ip-protection-records
  uint ;; project-id
  {
    copyright-hash: (buff 32),
    registration-timestamp: uint,
    arbitration-active: bool,
    dispute-count: uint
  }
)

;; Arbitration cases for IP disputes
(define-map arbitration-cases
  uint ;; case-id (using contribution-id as case-id)
  {
    project-id: uint,
    claimant: principal,
    respondent: principal,
    case-status: (string-ascii 20), ;; pending, resolved, dismissed
    arbitrator: (optional principal),
    resolution-timestamp: (optional uint)
  }
)

;; Read-only functions

(define-read-only (get-artist-profile (artist principal))
  (map-get? artist-profiles artist)
)

(define-read-only (get-project (project-id uint))
  (map-get? collaborative-projects project-id)
)

(define-read-only (get-contribution (contribution-id uint))
  (map-get? contributions contribution-id)
)

(define-read-only (get-contribution-validation (contribution-id uint) (validator principal))
  (map-get? contribution-validations { contribution-id: contribution-id, validator: validator })
)

(define-read-only (get-creative-pool (pool-id uint))
  (map-get? creative-pools pool-id)
)

(define-read-only (get-pool-contribution (pool-id uint) (contributor principal))
  (map-get? pool-contributions { pool-id: pool-id, contributor: contributor })
)

(define-read-only (get-royalty-distribution (project-id uint) (contributor principal))
  (map-get? royalty-distributions { project-id: project-id, contributor: contributor })
)

(define-read-only (get-ip-protection (project-id uint))
  (map-get? ip-protection-records project-id)
)

(define-read-only (calculate-royalty-share (total-amount uint) (weight uint))
  (/ (* total-amount weight) max-contribution-weight)
)

;; Public functions

;; Register artist profile
(define-public (register-artist-profile)
  (let
    (
      (caller tx-sender)
      (existing-profile (map-get? artist-profiles caller))
    )
    (asserts! (is-none existing-profile) err-already-exists)
    
    (ok (map-set artist-profiles caller {
      reputation-score: u100, ;; Starting reputation
      total-contributions: u0,
      total-collaborations: u0,
      total-earnings: u0,
      reputation-staked: u0,
      validation-accuracy: u100,
      joined-at: block-height,
      is-active: true
    }))
  )
)

;; Create new collaborative project
(define-public (create-collaborative-project
    (project-name (string-utf8 256))
    (ipfs-hash (string-ascii 128))
    (metadata-uri (string-ascii 256)))
  (let
    (
      (project-id (var-get next-project-id))
      (caller tx-sender)
      (profile (unwrap! (map-get? artist-profiles caller) err-not-found))
    )
    ;; Create project
    (map-set collaborative-projects project-id {
      project-name: project-name,
      lead-artist: caller,
      ipfs-hash: ipfs-hash,
      metadata-uri: metadata-uri,
      total-contributions: u0,
      creation-timestamp: block-height,
      is-finalized: false,
      total-royalties-earned: u0
    })
    
    ;; Register IP protection
    (map-set ip-protection-records project-id {
      copyright-hash: (sha256 (concat (unwrap-panic (to-consensus-buff? project-id)) (unwrap-panic (to-consensus-buff? caller)))),
      registration-timestamp: block-height,
      arbitration-active: false,
      dispute-count: u0
    })
    
    ;; Update artist profile
    (map-set artist-profiles caller
      (merge profile {
        total-collaborations: (+ (get total-collaborations profile) u1)
      })
    )
    
    (var-set next-project-id (+ project-id u1))
    
    (ok project-id)
  )
)

;; Submit contribution with Creative DNA marker
(define-public (submit-contribution
    (project-id uint)
    (contribution-type (string-ascii 64))
    (creative-dna (buff 32))
    (ipfs-contribution-hash (string-ascii 128)))
  (let
    (
      (contribution-id (var-get next-contribution-id))
      (caller tx-sender)
      (project (unwrap! (map-get? collaborative-projects project-id) err-not-found))
      (profile (unwrap! (map-get? artist-profiles caller) err-not-found))
    )
    (asserts! (not (get is-finalized project)) err-pool-closed)
    
    ;; Create contribution record
    (map-set contributions contribution-id {
      project-id: project-id,
      contributor: caller,
      contribution-type: contribution-type,
      creative-dna: creative-dna,
      ipfs-contribution-hash: ipfs-contribution-hash,
      timestamp: block-height,
      contribution-weight: u0, ;; Will be set after validation
      validation-count: u0,
      is-validated: false
    })
    
    ;; Update project
    (map-set collaborative-projects project-id
      (merge project {
        total-contributions: (+ (get total-contributions project) u1)
      })
    )
    
    ;; Update artist profile
    (map-set artist-profiles caller
      (merge profile {
        total-contributions: (+ (get total-contributions profile) u1)
      })
    )
    
    (var-set next-contribution-id (+ contribution-id u1))
    
    (ok contribution-id)
  )
)

;; Validate contribution with reputation staking
(define-public (validate-contribution
    (contribution-id uint)
    (is-approved bool)
    (suggested-weight uint)
    (stake-amount uint))
  (let
    (
      (caller tx-sender)
      (contribution (unwrap! (map-get? contributions contribution-id) err-not-found))
      (profile (unwrap! (map-get? artist-profiles caller) err-not-found))
      (existing-validation (map-get? contribution-validations 
        { contribution-id: contribution-id, validator: caller }))
    )
    (asserts! (is-none existing-validation) err-already-validated)
    (asserts! (>= stake-amount min-reputation-stake) err-insufficient-stake)
    (asserts! (<= suggested-weight max-contribution-weight) err-invalid-weight)
    (asserts! (not (is-eq caller (get contributor contribution))) err-unauthorized)
    
    ;; Record validation
    (map-set contribution-validations
      { contribution-id: contribution-id, validator: caller }
      {
        is-approved: is-approved,
        suggested-weight: suggested-weight,
        validation-timestamp: block-height,
        reputation-staked: stake-amount
      }
    )
    
    ;; Update contribution validation count
    (map-set contributions contribution-id
      (merge contribution {
        validation-count: (+ (get validation-count contribution) u1)
      })
    )
    
    ;; Update validator's staked reputation
    (map-set artist-profiles caller
      (merge profile {
        reputation-staked: (+ (get reputation-staked profile) stake-amount)
      })
    )
    
    (ok true)
  )
)

;; Finalize contribution weight based on peer validation
(define-public (finalize-contribution-weight
    (contribution-id uint)
    (final-weight uint))
  (let
    (
      (contribution (unwrap! (map-get? contributions contribution-id) err-not-found))
      (project (unwrap! (map-get? collaborative-projects (get project-id contribution)) err-not-found))
      (caller tx-sender)
    )
    (asserts! (is-eq caller (get lead-artist project)) err-unauthorized)
    (asserts! (<= final-weight max-contribution-weight) err-invalid-weight)
    (asserts! (>= (get validation-count contribution) u3) err-invalid-contribution) ;; Minimum 3 validations
    
    ;; Update contribution with final weight
    (map-set contributions contribution-id
      (merge contribution {
        contribution-weight: final-weight,
        is-validated: true
      })
    )
    
    ;; Initialize royalty distribution record
    (map-set royalty-distributions
      { project-id: (get project-id contribution), contributor: (get contributor contribution) }
      {
        total-weight: final-weight,
        total-earned: u0,
        last-distribution: block-height,
        pending-withdrawal: u0
      }
    )
    
    (ok true)
  )
)

;; Create Creative Pool for collaborative enhancement
(define-public (create-creative-pool
    (pool-name (string-utf8 256))
    (base-work-ipfs (string-ascii 128))
    (enhancement-types (string-ascii 256))
    (min-contribution-stake uint)
    (deadline uint))
  (let
    (
      (pool-id (var-get next-pool-id))
      (caller tx-sender)
      (profile (unwrap! (map-get? artist-profiles caller) err-not-found))
    )
    (map-set creative-pools pool-id {
      pool-name: pool-name,
      creator: caller,
      base-work-ipfs: base-work-ipfs,
      enhancement-types: enhancement-types,
      pool-status: "open",
      min-contribution-stake: min-contribution-stake,
      total-contributors: u0,
      created-at: block-height,
      deadline: deadline
    })
    
    (var-set next-pool-id (+ pool-id u1))
    
    (ok pool-id)
  )
)

;; Submit enhancement to Creative Pool
(define-public (submit-pool-enhancement
    (pool-id uint)
    (contribution-id uint)
    (enhancement-ipfs (string-ascii 128))
    (stake-amount uint))
  (let
    (
      (caller tx-sender)
      (pool (unwrap! (map-get? creative-pools pool-id) err-not-found))
      (profile (unwrap! (map-get? artist-profiles caller) err-not-found))
      (existing-contribution (map-get? pool-contributions { pool-id: pool-id, contributor: caller }))
    )
    (asserts! (is-eq (get pool-status pool) "open") err-pool-closed)
    (asserts! (>= stake-amount (get min-contribution-stake pool)) err-insufficient-stake)
    (asserts! (is-none existing-contribution) err-already-exists)
    
    (map-set pool-contributions
      { pool-id: pool-id, contributor: caller }
      {
        contribution-id: contribution-id,
        enhancement-ipfs: enhancement-ipfs,
        contribution-weight: u0, ;; Set after peer voting
        peer-votes: u0,
        earnings-share: u0,
        submitted-at: block-height
      }
    )
    
    ;; Update pool
    (map-set creative-pools pool-id
      (merge pool {
        total-contributors: (+ (get total-contributors pool) u1)
      })
    )
    
    (ok true)
  )
)

;; Vote on pool contribution quality
(define-public (vote-pool-contribution
    (pool-id uint)
    (contributor principal)
    (vote-weight uint))
  (let
    (
      (caller tx-sender)
      (pool-contribution (unwrap! (map-get? pool-contributions 
        { pool-id: pool-id, contributor: contributor }) err-not-found))
      (voter-profile (unwrap! (map-get? artist-profiles caller) err-not-found))
    )
    (asserts! (not (is-eq caller contributor)) err-unauthorized)
    (asserts! (<= vote-weight u100) err-invalid-weight)
    
    ;; Update contribution with weighted vote
    (map-set pool-contributions
      { pool-id: pool-id, contributor: contributor }
      (merge pool-contribution {
        peer-votes: (+ (get peer-votes pool-contribution) 
          (* vote-weight (get reputation-score voter-profile)))
      })
    )
    
    (ok true)
  )
)

;; Distribute royalties to contributors
(define-public (distribute-royalties
    (project-id uint)
    (total-royalty-amount uint))
  (let
    (
      (caller tx-sender)
      (project (unwrap! (map-get? collaborative-projects project-id) err-not-found))
    )
    (asserts! (is-eq caller (get lead-artist project)) err-unauthorized)
    (asserts! (get is-finalized project) err-pool-closed)
    
    ;; Update project total royalties
    (map-set collaborative-projects project-id
      (merge project {
        total-royalties-earned: (+ (get total-royalties-earned project) total-royalty-amount)
      })
    )
    
    (ok true)
  )
)

;; Claim royalty share
(define-public (claim-royalty-share
    (project-id uint))
  (let
    (
      (caller tx-sender)
      (distribution (unwrap! (map-get? royalty-distributions 
        { project-id: project-id, contributor: caller }) err-not-found))
      (pending-amount (get pending-withdrawal distribution))
      (profile (unwrap! (map-get? artist-profiles caller) err-not-found))
    )
    (asserts! (> pending-amount u0) err-invalid-contribution)
    
    ;; Transfer royalty payment
    (try! (as-contract (stx-transfer? pending-amount tx-sender caller)))
    
    ;; Update distribution record
    (map-set royalty-distributions
      { project-id: project-id, contributor: caller }
      (merge distribution {
        total-earned: (+ (get total-earned distribution) pending-amount),
        pending-withdrawal: u0,
        last-distribution: block-height
      })
    )
    
    ;; Update artist earnings
    (map-set artist-profiles caller
      (merge profile {
        total-earnings: (+ (get total-earnings profile) pending-amount)
      })
    )
    
    (ok pending-amount)
  )
)

;; Update contribution weight in royalty distribution
(define-public (update-royalty-weight
    (project-id uint)
    (contributor principal)
    (new-weight uint)
    (pending-amount uint))
  (let
    (
      (caller tx-sender)
      (project (unwrap! (map-get? collaborative-projects project-id) err-not-found))
      (distribution (unwrap! (map-get? royalty-distributions 
        { project-id: project-id, contributor: contributor }) err-not-found))
    )
    (asserts! (is-eq caller (get lead-artist project)) err-unauthorized)
    (asserts! (<= new-weight max-contribution-weight) err-invalid-weight)
    
    (ok (map-set royalty-distributions
      { project-id: project-id, contributor: contributor }
      (merge distribution {
        total-weight: new-weight,
        pending-withdrawal: (+ (get pending-withdrawal distribution) pending-amount)
      })
    ))
  )
)

;; Finalize project (lock contributions)
(define-public (finalize-project (project-id uint))
  (let
    (
      (caller tx-sender)
      (project (unwrap! (map-get? collaborative-projects project-id) err-not-found))
    )
    (asserts! (is-eq caller (get lead-artist project)) err-unauthorized)
    (asserts! (not (get is-finalized project)) err-pool-closed)
    
    (ok (map-set collaborative-projects project-id
      (merge project { is-finalized: true })
    ))
  )
)

;; File IP arbitration case
(define-public (file-arbitration-case
    (project-id uint)
    (respondent principal))
  (let
    (
      (caller tx-sender)
      (project (unwrap! (map-get? collaborative-projects project-id) err-not-found))
      (ip-record (unwrap! (map-get? ip-protection-records project-id) err-not-found))
      (contribution-id (var-get next-contribution-id)) ;; Reuse as case-id
    )
    (map-set arbitration-cases contribution-id {
      project-id: project-id,
      claimant: caller,
      respondent: respondent,
      case-status: "pending",
      arbitrator: none,
      resolution-timestamp: none
    })
    
    ;; Update IP record
    (map-set ip-protection-records project-id
      (merge ip-record {
        arbitration-active: true,
        dispute-count: (+ (get dispute-count ip-record) u1)
      })
    )
    
    (ok contribution-id)
  )
)

;; Update artist reputation based on validation accuracy
(define-public (update-reputation-score
    (artist principal)
    (reputation-delta int))
  (let
    (
      (caller tx-sender)
      (profile (unwrap! (map-get? artist-profiles artist) err-not-found))
      (current-reputation (get reputation-score profile))
      (new-reputation (if (> reputation-delta 0)
        (+ current-reputation (to-uint reputation-delta))
        (if (> current-reputation (to-uint (* reputation-delta -1)))
          (- current-reputation (to-uint (* reputation-delta -1)))
          u0)))
    )
    (asserts! (is-eq caller contract-owner) err-owner-only)
    
    (ok (map-set artist-profiles artist
      (merge profile { reputation-score: new-reputation })
    ))
  )
)

;; Admin functions

(define-public (update-platform-royalty (new-percentage uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-percentage u1000) err-invalid-weight) ;; Max 10%
    (ok (var-set platform-royalty-percentage new-percentage))
  )
)

;; Initialize contract
(begin
  (print "VirtualCollaborative contract initialized")
)