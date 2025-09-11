;; Fintech Partnership and Collaboration Smart Contract
;; Facilitates strategic partnerships between banks and fintech companies

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u600))
(define-constant ERR_PARTNERSHIP_NOT_FOUND (err u601))
(define-constant ERR_INVALID_TERMS (err u602))
(define-constant ERR_ALREADY_PARTNERED (err u603))
(define-constant ERR_INSUFFICIENT_RESOURCES (err u604))

;; Data Variables
(define-data-var contract-admin principal CONTRACT_OWNER)
(define-data-var total-partnerships uint u0)
(define-data-var system-enabled bool true)

;; Data Maps
(define-map partnerships
  uint
  {
    bank: principal,
    fintech: principal,
    partnership-type: (string-ascii 30),
    status: (string-ascii 20),
    start-date: uint,
    duration: uint,
    revenue-split: uint,
    created-at: uint
  }
)

(define-map collaboration-projects
  {partnership-id: uint, project-id: uint}
  {
    project-name: (string-ascii 100),
    description: (string-ascii 500),
    budget: uint,
    allocated-resources: uint,
    completion-status: uint,
    milestones: (list 5 {name: (string-ascii 50), completed: bool, date: uint})
  }
)

(define-map institution-profiles
  principal
  {
    name: (string-ascii 100),
    institution-type: (string-ascii 20),
    total-partnerships: uint,
    reputation-score: uint,
    compliance-status: (string-ascii 20),
    verified: bool
  }
)

(define-map resource-sharing
  {partnership-id: uint, resource-type: (string-ascii 30)}
  {
    provider: principal,
    consumer: principal,
    resource-amount: uint,
    cost: uint,
    access-level: (string-ascii 20),
    active: bool
  }
)

;; Public Functions

;; Register institution
(define-public (register-institution
  (name (string-ascii 100))
  (institution-type (string-ascii 20)))
  (let (
    (caller tx-sender)
  )
    (map-set institution-profiles caller {
      name: name,
      institution-type: institution-type,
      total-partnerships: u0,
      reputation-score: u100,
      compliance-status: "PENDING",
      verified: false
    })
    (ok true)
  )
)

;; Create partnership proposal
(define-public (propose-partnership
  (partner principal)
  (partnership-type (string-ascii 30))
  (duration uint)
  (revenue-split uint))
  (let (
    (proposer tx-sender)
    (partnership-id (+ (var-get total-partnerships) u1))
  )
    (map-set partnerships partnership-id {
      bank: (if (is-bank proposer) proposer partner),
      fintech: (if (is-bank proposer) partner proposer),
      partnership-type: partnership-type,
      status: "PROPOSED",
      start-date: block-height,
      duration: duration,
      revenue-split: revenue-split,
      created-at: block-height
    })
    
    (var-set total-partnerships partnership-id)
    (ok partnership-id)
  )
)

;; Accept partnership
(define-public (accept-partnership (partnership-id uint))
  (let (
    (accepter tx-sender)
    (partnership (unwrap! (map-get? partnerships partnership-id) ERR_PARTNERSHIP_NOT_FOUND))
  )
    (asserts! (or 
      (is-eq accepter (get bank partnership))
      (is-eq accepter (get fintech partnership))
    ) ERR_UNAUTHORIZED)
    
    (map-set partnerships partnership-id (merge partnership {
      status: "ACTIVE"
    }))
    
    (update-partnership-counts (get bank partnership))
    (update-partnership-counts (get fintech partnership))
    
    (ok true)
  )
)

;; Create collaboration project
(define-public (create-project
  (partnership-id uint)
  (project-name (string-ascii 100))
  (description (string-ascii 500))
  (budget uint))
  (let (
    (creator tx-sender)
    (partnership (unwrap! (map-get? partnerships partnership-id) ERR_PARTNERSHIP_NOT_FOUND))
    (project-id u1)
  )
    (asserts! (or 
      (is-eq creator (get bank partnership))
      (is-eq creator (get fintech partnership))
    ) ERR_UNAUTHORIZED)
    
    (map-set collaboration-projects {partnership-id: partnership-id, project-id: project-id} {
      project-name: project-name,
      description: description,
      budget: budget,
      allocated-resources: u0,
      completion-status: u0,
      milestones: (list)
    })
    
    (ok project-id)
  )
)

;; Share resources
(define-public (share-resource
  (partnership-id uint)
  (resource-type (string-ascii 30))
  (consumer principal)
  (resource-amount uint)
  (cost uint))
  (let (
    (provider tx-sender)
    (partnership (unwrap! (map-get? partnerships partnership-id) ERR_PARTNERSHIP_NOT_FOUND))
  )
    (asserts! (or 
      (is-eq provider (get bank partnership))
      (is-eq provider (get fintech partnership))
    ) ERR_UNAUTHORIZED)
    
    (map-set resource-sharing {partnership-id: partnership-id, resource-type: resource-type} {
      provider: provider,
      consumer: consumer,
      resource-amount: resource-amount,
      cost: cost,
      access-level: "FULL",
      active: true
    })
    
    (ok true)
  )
)

;; Update project progress
(define-public (update-project-progress
  (partnership-id uint)
  (project-id uint)
  (completion-percentage uint))
  (let (
    (updater tx-sender)
    (partnership (unwrap! (map-get? partnerships partnership-id) ERR_PARTNERSHIP_NOT_FOUND))
    (project-key {partnership-id: partnership-id, project-id: project-id})
    (project (unwrap! (map-get? collaboration-projects project-key) ERR_PARTNERSHIP_NOT_FOUND))
  )
    (asserts! (or 
      (is-eq updater (get bank partnership))
      (is-eq updater (get fintech partnership))
    ) ERR_UNAUTHORIZED)
    
    (map-set collaboration-projects project-key (merge project {
      completion-status: completion-percentage
    }))
    
    (ok true)
  )
)

;; Private Functions

;; Check if institution is a bank
(define-private (is-bank (institution principal))
  (match (map-get? institution-profiles institution)
    profile (is-eq (get institution-type profile) "BANK")
    false
  )
)

;; Update partnership counts
(define-private (update-partnership-counts (institution principal))
  (let (
    (profile (unwrap-panic (map-get? institution-profiles institution)))
  )
    (map-set institution-profiles institution (merge profile {
      total-partnerships: (+ (get total-partnerships profile) u1)
    }))
  )
)

;; Read Only Functions

;; Get partnership details
(define-read-only (get-partnership (partnership-id uint))
  (map-get? partnerships partnership-id)
)

;; Get institution profile
(define-read-only (get-institution-profile (institution principal))
  (map-get? institution-profiles institution)
)

;; Get project details
(define-read-only (get-project-details 
  (partnership-id uint)
  (project-id uint))
  (map-get? collaboration-projects {partnership-id: partnership-id, project-id: project-id})
)

;; Get total partnerships
(define-read-only (get-total-partnerships)
  (var-get total-partnerships)
)

;; Get contract version
(define-read-only (get-contract-version)
  "1.0.0"
)
