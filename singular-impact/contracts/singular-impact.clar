;; Singular Impact - Decentralized Impact Marketplace

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-milestone-not-ready (err u105))
(define-constant err-insufficient-funds (err u106))

;; Data Variables
(define-data-var project-nonce uint u0)
(define-data-var milestone-nonce uint u0)

;; Data Maps
(define-map projects
  { project-id: uint }
  {
    creator: principal,
    title: (string-ascii 100),
    total-funding: uint,
    raised-amount: uint,
    impact-category: (string-ascii 50),
    active: bool,
    completion-status: uint ;; 0-100 percentage
  }
)

(define-map milestones
  { milestone-id: uint }
  {
    project-id: uint,
    description: (string-ascii 200),
    funding-amount: uint,
    verified: bool,
    verifier: (optional principal),
    completion-timestamp: (optional uint)
  }
)

(define-map project-funders
  { project-id: uint, funder: principal }
  { amount: uint }
)

(define-map reputation-scores
  { user: principal }
  { 
    score: uint,
    verifications-completed: uint,
    projects-created: uint
  }
)

(define-map impact-validators
  { validator: principal }
  { 
    is-active: bool,
    stake-amount: uint
  }
)

;; Read-only functions
(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-milestone (milestone-id uint))
  (map-get? milestones { milestone-id: milestone-id })
)

(define-read-only (get-funder-contribution (project-id uint) (funder principal))
  (default-to 
    { amount: u0 }
    (map-get? project-funders { project-id: project-id, funder: funder })
  )
)

(define-read-only (get-reputation (user principal))
  (default-to 
    { score: u0, verifications-completed: u0, projects-created: u0 }
    (map-get? reputation-scores { user: user })
  )
)

(define-read-only (get-validator-status (validator principal))
  (map-get? impact-validators { validator: validator })
)

(define-read-only (get-current-project-nonce)
  (var-get project-nonce)
)

;; Public functions

;; Create a new impact project
(define-public (create-project 
  (title (string-ascii 100))
  (total-funding uint)
  (impact-category (string-ascii 50)))
  (let
    (
      (new-project-id (+ (var-get project-nonce) u1))
      (creator-rep (get-reputation tx-sender))
    )
    (asserts! (> total-funding u0) err-invalid-amount)
    
    (map-set projects
      { project-id: new-project-id }
      {
        creator: tx-sender,
        title: title,
        total-funding: total-funding,
        raised-amount: u0,
        impact-category: impact-category,
        active: true,
        completion-status: u0
      }
    )
    
    ;; Update creator reputation
    (map-set reputation-scores
      { user: tx-sender }
      {
        score: (+ (get score creator-rep) u10),
        verifications-completed: (get verifications-completed creator-rep),
        projects-created: (+ (get projects-created creator-rep) u1)
      }
    )
    
    (var-set project-nonce new-project-id)
    (ok new-project-id)
  )
)

;; Fund a project
(define-public (fund-project (project-id uint) (amount uint))
  (let
    (
      (project (unwrap! (get-project project-id) err-not-found))
      (current-contribution (get-funder-contribution project-id tx-sender))
    )
    (asserts! (get active project) err-unauthorized)
    (asserts! (> amount u0) err-invalid-amount)
    
    ;; Transfer STX from funder to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update project funding
    (map-set projects
      { project-id: project-id }
      (merge project { raised-amount: (+ (get raised-amount project) amount) })
    )
    
    ;; Update funder contribution
    (map-set project-funders
      { project-id: project-id, funder: tx-sender }
      { amount: (+ (get amount current-contribution) amount) }
    )
    
    (ok true)
  )
)

;; Create milestone for project
(define-public (create-milestone 
  (project-id uint)
  (description (string-ascii 200))
  (funding-amount uint))
  (let
    (
      (project (unwrap! (get-project project-id) err-not-found))
      (new-milestone-id (+ (var-get milestone-nonce) u1))
    )
    (asserts! (is-eq tx-sender (get creator project)) err-unauthorized)
    (asserts! (> funding-amount u0) err-invalid-amount)
    
    (map-set milestones
      { milestone-id: new-milestone-id }
      {
        project-id: project-id,
        description: description,
        funding-amount: funding-amount,
        verified: false,
        verifier: none,
        completion-timestamp: none
      }
    )
    
    (var-set milestone-nonce new-milestone-id)
    (ok new-milestone-id)
  )
)

;; Verify milestone completion (validator only)
(define-public (verify-milestone (milestone-id uint))
  (let
    (
      (milestone (unwrap! (get-milestone milestone-id) err-not-found))
      (project (unwrap! (get-project (get project-id milestone)) err-not-found))
      (validator-status (unwrap! (get-validator-status tx-sender) err-unauthorized))
      (validator-rep (get-reputation tx-sender))
    )
    (asserts! (get is-active validator-status) err-unauthorized)
    (asserts! (not (get verified milestone)) err-already-exists)
    
    ;; Mark milestone as verified
    (map-set milestones
      { milestone-id: milestone-id }
      (merge milestone {
        verified: true,
        verifier: (some tx-sender),
        completion-timestamp: (some block-height)
      })
    )
    
    ;; Release funds to project creator
    (try! (as-contract (stx-transfer? 
      (get funding-amount milestone)
      tx-sender
      (get creator project)
    )))
    
    ;; Update validator reputation
    (map-set reputation-scores
      { user: tx-sender }
      {
        score: (+ (get score validator-rep) u5),
        verifications-completed: (+ (get verifications-completed validator-rep) u1),
        projects-created: (get projects-created validator-rep)
      }
    )
    
    (ok true)
  )
)

;; Register as impact validator (requires stake)
(define-public (register-validator (stake-amount uint))
  (begin
    (asserts! (>= stake-amount u1000) err-invalid-amount)
    
    ;; Transfer stake to contract
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    (map-set impact-validators
      { validator: tx-sender }
      {
        is-active: true,
        stake-amount: stake-amount
      }
    )
    
    (ok true)
  )
)

;; Update project completion status
(define-public (update-project-status (project-id uint) (status uint))
  (let
    (
      (project (unwrap! (get-project project-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get creator project)) err-unauthorized)
    (asserts! (<= status u100) err-invalid-amount)
    
    (map-set projects
      { project-id: project-id }
      (merge project { completion-status: status })
    )
    
    (ok true)
  )
)
