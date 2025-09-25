;; conservation-funding
;; Conservation Project Funding and Management Contract

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-insufficient-funds (err u202))
(define-constant err-project-complete (err u203))
(define-constant err-invalid-milestone (err u204))
(define-constant err-unauthorized (err u205))
(define-constant err-already-exists (err u206))
(define-constant err-invalid-percentage (err u207))

;; Data Variables
(define-data-var total-funds-raised uint u0)
(define-data-var total-funds-distributed uint u0)
(define-data-var active-projects uint u0)
(define-data-var funding-fee-percentage uint u5) ;; 5% platform fee

;; Data Maps
(define-map conservation-organizations
  { org-id: uint }
  {
    name: (string-ascii 100),
    contact-address: principal,
    verification-status: (string-ascii 20),
    total-projects: uint,
    funds-received: uint,
    reputation-score: uint
  }
)

(define-map funding-projects
  { project-id: uint }
  {
    organization-id: uint,
    project-name: (string-ascii 100),
    target-species: (string-ascii 100),
    project-type: (string-ascii 50),
    funding-goal: uint,
    current-funding: uint,
    min-funding-threshold: uint,
    deadline: uint,
    project-status: (string-ascii 20),
    description: (string-ascii 500),
    location: (string-ascii 100),
    created-at: uint
  }
)

(define-map project-milestones
  { project-id: uint, milestone-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 300),
    funding-percentage: uint,
    target-date: uint,
    completion-status: (string-ascii 20),
    evidence-uri: (string-ascii 200),
    verified-by: (optional principal)
  }
)

(define-map project-donations
  { project-id: uint, donor: principal }
  {
    total-donated: uint,
    donation-count: uint,
    first-donation: uint,
    latest-donation: uint
  }
)

(define-map donor-profiles
  { donor: principal }
  {
    total-donated: uint,
    projects-supported: uint,
    conservation-level: (string-ascii 20),
    impact-score: uint
  }
)

(define-map funding-history
  { transaction-id: uint }
  {
    project-id: uint,
    donor: principal,
    amount: uint,
    timestamp: uint,
    funding-type: (string-ascii 20)
  }
)

;; Organization Management
(define-public (register-organization
    (org-id uint)
    (name (string-ascii 100))
    (contact-address principal)
  )
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-none (map-get? conservation-organizations { org-id: org-id })) err-already-exists)
    
    (map-set conservation-organizations
      { org-id: org-id }
      {
        name: name,
        contact-address: contact-address,
        verification-status: "pending",
        total-projects: u0,
        funds-received: u0,
        reputation-score: u0
      }
    )
    
    (print { event: "organization-registered", org-id: org-id, name: name })
    (ok true)
  )
)

(define-public (verify-organization (org-id uint))
  (let ((org (unwrap! (map-get? conservation-organizations { org-id: org-id }) err-not-found)))
    (begin
      (asserts! (is-eq tx-sender contract-owner) err-owner-only)
      
      (map-set conservation-organizations
        { org-id: org-id }
        (merge org { verification-status: "verified" })
      )
      
      (print { event: "organization-verified", org-id: org-id })
      (ok true)
    )
  )
)

;; Project Management
(define-public (create-funding-project
    (project-id uint)
    (organization-id uint)
    (project-name (string-ascii 100))
    (target-species (string-ascii 100))
    (project-type (string-ascii 50))
    (funding-goal uint)
    (min-funding-threshold uint)
    (deadline uint)
    (description (string-ascii 500))
    (location (string-ascii 100))
  )
  (let ((org (unwrap! (map-get? conservation-organizations { org-id: organization-id }) err-not-found)))
    (begin
      (asserts! (is-eq tx-sender (get contact-address org)) err-unauthorized)
      (asserts! (is-eq (get verification-status org) "verified") err-unauthorized)
      (asserts! (is-none (map-get? funding-projects { project-id: project-id })) err-already-exists)
      (asserts! (> deadline stacks-block-height) err-invalid-milestone)
      
      (map-set funding-projects
        { project-id: project-id }
        {
          organization-id: organization-id,
          project-name: project-name,
          target-species: target-species,
          project-type: project-type,
          funding-goal: funding-goal,
          current-funding: u0,
          min-funding-threshold: min-funding-threshold,
          deadline: deadline,
          project-status: "active",
          description: description,
          location: location,
          created-at: stacks-block-height
        }
      )
      
      ;; Update organization stats
      (map-set conservation-organizations
        { org-id: organization-id }
        (merge org { total-projects: (+ (get total-projects org) u1) })
      )
      
      (var-set active-projects (+ (var-get active-projects) u1))
      
      (print { 
        event: "project-created", 
        project-id: project-id, 
        species: target-species,
        goal: funding-goal
      })
      (ok true)
    )
  )
)

;; Milestone Management
(define-public (add-project-milestone
    (project-id uint)
    (milestone-id uint)
    (title (string-ascii 100))
    (description (string-ascii 300))
    (funding-percentage uint)
    (target-date uint)
  )
  (let ((project (unwrap! (map-get? funding-projects { project-id: project-id }) err-not-found))
        (org (unwrap! (map-get? conservation-organizations { org-id: (get organization-id project) }) err-not-found)))
    (begin
      (asserts! (is-eq tx-sender (get contact-address org)) err-unauthorized)
      (asserts! (<= funding-percentage u100) err-invalid-percentage)
      (asserts! (is-none (map-get? project-milestones { project-id: project-id, milestone-id: milestone-id })) err-already-exists)
      
      (map-set project-milestones
        { project-id: project-id, milestone-id: milestone-id }
        {
          title: title,
          description: description,
          funding-percentage: funding-percentage,
          target-date: target-date,
          completion-status: "pending",
          evidence-uri: "",
          verified-by: none
        }
      )
      
      (print { event: "milestone-added", project-id: project-id, milestone-id: milestone-id })
      (ok true)
    )
  )
)

;; Funding Functions
(define-public (donate-to-project (project-id uint) (amount uint))
  (let (
    (project (unwrap! (map-get? funding-projects { project-id: project-id }) err-not-found))
    (platform-fee (/ (* amount (var-get funding-fee-percentage)) u100))
    (net-donation (- amount platform-fee))
  )
    (begin
      (asserts! (is-eq (get project-status project) "active") err-project-complete)
      (asserts! (<= stacks-block-height (get deadline project)) err-project-complete)
      (asserts! (> amount u0) err-insufficient-funds)
      
      ;; Transfer funds to contract
      (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
      
      ;; Update project funding
      (map-set funding-projects
        { project-id: project-id }
        (merge project { current-funding: (+ (get current-funding project) net-donation) })
      )
      
      ;; Update donation tracking
      (update-donation-records project-id tx-sender net-donation)
      
      ;; Update donor profile
      (update-donor-profile tx-sender net-donation)
      
      ;; Update global stats
      (var-set total-funds-raised (+ (var-get total-funds-raised) net-donation))
      
      (print { 
        event: "donation-received", 
        project-id: project-id, 
        donor: tx-sender, 
        amount: net-donation,
        platform-fee: platform-fee
      })
      (ok true)
    )
  )
)

(define-public (withdraw-project-funds (project-id uint) (amount uint))
  (let (
    (project (unwrap! (map-get? funding-projects { project-id: project-id }) err-not-found))
    (org (unwrap! (map-get? conservation-organizations { org-id: (get organization-id project) }) err-not-found))
  )
    (begin
      (asserts! (is-eq tx-sender (get contact-address org)) err-unauthorized)
      (asserts! (>= (get current-funding project) amount) err-insufficient-funds)
      (asserts! (>= (get current-funding project) (get min-funding-threshold project)) err-insufficient-funds)
      
      ;; Transfer funds to organization
      (try! (as-contract (stx-transfer? amount tx-sender (get contact-address org))))
      
      ;; Update project funding
      (map-set funding-projects
        { project-id: project-id }
        (merge project { current-funding: (- (get current-funding project) amount) })
      )
      
      ;; Update organization stats
      (map-set conservation-organizations
        { org-id: (get organization-id project) }
        (merge org { funds-received: (+ (get funds-received org) amount) })
      )
      
      (var-set total-funds-distributed (+ (var-get total-funds-distributed) amount))
      
      (print { 
        event: "funds-withdrawn", 
        project-id: project-id, 
        organization: (get organization-id project),
        amount: amount
      })
      (ok true)
    )
  )
)

;; Helper Functions
(define-private (update-donation-records (project-id uint) (donor principal) (amount uint))
  (let ((current-donations (default-to 
                            { total-donated: u0, donation-count: u0, first-donation: stacks-block-height, latest-donation: u0 }
                            (map-get? project-donations { project-id: project-id, donor: donor }))))
    (map-set project-donations
      { project-id: project-id, donor: donor }
      {
        total-donated: (+ (get total-donated current-donations) amount),
        donation-count: (+ (get donation-count current-donations) u1),
        first-donation: (get first-donation current-donations),
        latest-donation: stacks-block-height
      }
    )
  )
)

(define-private (update-donor-profile (donor principal) (amount uint))
  (let ((profile (default-to 
                  { total-donated: u0, projects-supported: u0, conservation-level: "bronze", impact-score: u0 }
                  (map-get? donor-profiles { donor: donor }))))
    (map-set donor-profiles
      { donor: donor }
      {
        total-donated: (+ (get total-donated profile) amount),
        projects-supported: (+ (get projects-supported profile) u1),
        conservation-level: (calculate-conservation-level (+ (get total-donated profile) amount)),
        impact-score: (+ (get impact-score profile) u1)
      }
    )
  )
)

(define-private (calculate-conservation-level (total-donated uint))
  (if (>= total-donated u10000000) ;; 10 STX
    "platinum"
    (if (>= total-donated u5000000) ;; 5 STX
      "gold"
      (if (>= total-donated u1000000) ;; 1 STX
        "silver"
        "bronze"
      )
    )
  )
)

;; Administrative Functions
(define-public (update-funding-fee (new-percentage uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-percentage u20) err-invalid-percentage) ;; Max 20%
    (var-set funding-fee-percentage new-percentage)
    (print { event: "fee-updated", new-percentage: new-percentage })
    (ok true)
  )
)

(define-public (update-project-status (project-id uint) (new-status (string-ascii 20)))
  (let ((project (unwrap! (map-get? funding-projects { project-id: project-id }) err-not-found)))
    (begin
      (asserts! (is-eq tx-sender contract-owner) err-owner-only)
      
      ;; Update active projects counter
      (if (and (is-eq (get project-status project) "active") (not (is-eq new-status "active")))
        (var-set active-projects (- (var-get active-projects) u1))
        (if (and (not (is-eq (get project-status project) "active")) (is-eq new-status "active"))
          (var-set active-projects (+ (var-get active-projects) u1))
          false
        )
      )
      
      (map-set funding-projects
        { project-id: project-id }
        (merge project { project-status: new-status })
      )
      
      (print { event: "project-status-updated", project-id: project-id, status: new-status })
      (ok true)
    )
  )
)

;; Read-only Functions
(define-read-only (get-organization (org-id uint))
  (map-get? conservation-organizations { org-id: org-id })
)

(define-read-only (get-project (project-id uint))
  (map-get? funding-projects { project-id: project-id })
)

(define-read-only (get-project-milestone (project-id uint) (milestone-id uint))
  (map-get? project-milestones { project-id: project-id, milestone-id: milestone-id })
)

(define-read-only (get-donation-record (project-id uint) (donor principal))
  (map-get? project-donations { project-id: project-id, donor: donor })
)

(define-read-only (get-donor-profile (donor principal))
  (map-get? donor-profiles { donor: donor })
)

(define-read-only (get-platform-stats)
  {
    total-funds-raised: (var-get total-funds-raised),
    total-funds-distributed: (var-get total-funds-distributed),
    active-projects: (var-get active-projects),
    funding-fee-percentage: (var-get funding-fee-percentage)
  }
)

(define-read-only (get-project-funding-progress (project-id uint))
  (let ((project (map-get? funding-projects { project-id: project-id })))
    (match project
      project-data 
        {
          current-funding: (get current-funding project-data),
          funding-goal: (get funding-goal project-data),
          percentage-funded: (/ (* (get current-funding project-data) u100) (get funding-goal project-data)),
          days-remaining: (if (> (get deadline project-data) stacks-block-height)
                            (- (get deadline project-data) stacks-block-height)
                            u0)
        }
      { current-funding: u0, funding-goal: u0, percentage-funded: u0, days-remaining: u0 }
    )
  )
)

