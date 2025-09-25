;; wildlife-nft
;; Wildlife Protection NFT Contract for Conservation Funding

;; SIP-009 compliant NFT implementation

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-not-found (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-invalid-species (err u105))
(define-constant err-insufficient-funds (err u106))

;; Data Variables
(define-data-var last-token-id uint u0)
(define-data-var total-minted uint u0)
(define-data-var mint-price uint u1000000) ;; 1 STX in microSTX
(define-data-var conservation-fund uint u0)

;; NFT Definition
(define-non-fungible-token wildlife-nft uint)

;; Data Maps
(define-map token-metadata
  { token-id: uint }
  {
    species-name: (string-ascii 100),
    common-name: (string-ascii 100),
    habitat: (string-ascii 100),
    conservation-status: (string-ascii 50),
    rarity-level: uint,
    project-id: uint,
    image-uri: (string-ascii 200),
    description: (string-ascii 300),
    minted-at: uint
  }
)

(define-map species-info
  { species-name: (string-ascii 100) }
  {
    population-estimate: uint,
    threat-level: uint,
    protection-priority: uint,
    total-nfts-minted: uint,
    funds-raised: uint
  }
)

(define-map conservation-projects
  { project-id: uint }
  {
    project-name: (string-ascii 100),
    organization: (string-ascii 100),
    target-species: (string-ascii 100),
    funding-goal: uint,
    current-funding: uint,
    project-status: (string-ascii 20),
    description: (string-ascii 300)
  }
)

(define-map owner-collections
  { owner: principal }
  {
    total-owned: uint,
    species-count: uint,
    conservation-contribution: uint
  }
)

;; SIP-009 Implementation
(define-read-only (get-last-token-id)
  (ok (var-get last-token-id))
)

(define-read-only (get-token-uri (token-id uint))
  (ok (some (get image-uri (default-to 
    { species-name: "", common-name: "", habitat: "", conservation-status: "", 
      rarity-level: u0, project-id: u0, image-uri: "", description: "", minted-at: u0 }
    (map-get? token-metadata { token-id: token-id })))))
)

(define-read-only (get-owner (token-id uint))
  (ok (nft-get-owner? wildlife-nft token-id))
)

(define-public (transfer (token-id uint) (sender principal) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender sender) err-not-token-owner)
    (asserts! (is-some (nft-get-owner? wildlife-nft token-id)) err-not-found)
    (nft-transfer? wildlife-nft token-id sender recipient)
  )
)

;; Conservation Project Management
(define-public (register-conservation-project
    (project-id uint)
    (project-name (string-ascii 100))
    (organization (string-ascii 100))
    (target-species (string-ascii 100))
    (funding-goal uint)
    (description (string-ascii 300))
  )
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-none (map-get? conservation-projects { project-id: project-id })) err-already-exists)
    
    (map-set conservation-projects
      { project-id: project-id }
      {
        project-name: project-name,
        organization: organization,
        target-species: target-species,
        funding-goal: funding-goal,
        current-funding: u0,
        project-status: "active",
        description: description
      }
    )
    
    (print { event: "project-registered", project-id: project-id, species: target-species })
    (ok true)
  )
)

;; Species Registration
(define-public (register-species
    (species-name (string-ascii 100))
    (population-estimate uint)
    (threat-level uint)
    (protection-priority uint)
  )
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-none (map-get? species-info { species-name: species-name })) err-already-exists)
    
    (map-set species-info
      { species-name: species-name }
      {
        population-estimate: population-estimate,
        threat-level: threat-level,
        protection-priority: protection-priority,
        total-nfts-minted: u0,
        funds-raised: u0
      }
    )
    
    (print { event: "species-registered", species: species-name, threat-level: threat-level })
    (ok true)
  )
)

;; NFT Minting
(define-public (mint-wildlife-nft
    (species-name (string-ascii 100))
    (common-name (string-ascii 100))
    (habitat (string-ascii 100))
    (conservation-status (string-ascii 50))
    (rarity-level uint)
    (project-id uint)
    (image-uri (string-ascii 200))
    (description (string-ascii 300))
    (recipient principal)
  )
  (let (
    (token-id (+ (var-get last-token-id) u1))
    (mint-cost (var-get mint-price))
    (species-data (map-get? species-info { species-name: species-name }))
    (project-data (map-get? conservation-projects { project-id: project-id }))
  )
    (begin
      ;; Validation checks
      (asserts! (is-eq tx-sender contract-owner) err-owner-only)
      (asserts! (is-some species-data) err-invalid-species)
      (asserts! (is-some project-data) err-not-found)
      
      ;; Mint the NFT
      (try! (nft-mint? wildlife-nft token-id recipient))
      
      ;; Store metadata
      (map-set token-metadata
        { token-id: token-id }
        {
          species-name: species-name,
          common-name: common-name,
          habitat: habitat,
          conservation-status: conservation-status,
          rarity-level: rarity-level,
          project-id: project-id,
          image-uri: image-uri,
          description: description,
          minted-at: stacks-block-height
        }
      )
      
      ;; Update counters
      (var-set last-token-id token-id)
      (var-set total-minted (+ (var-get total-minted) u1))
      
      ;; Update species statistics
      (update-species-stats species-name u1 mint-cost)
      
      ;; Update owner collection
      (update-owner-collection recipient species-name mint-cost)
      
      (print { 
        event: "nft-minted", 
        token-id: token-id, 
        species: species-name, 
        recipient: recipient,
        project-id: project-id
      })
      (ok token-id)
    )
  )
)

;; Public Minting with Payment
(define-public (purchase-wildlife-nft (token-id uint))
  (let (
    (token-info (unwrap! (map-get? token-metadata { token-id: token-id }) err-not-found))
    (mint-cost (var-get mint-price))
  )
    (begin
      ;; Transfer payment to conservation fund
      (try! (stx-transfer? mint-cost tx-sender (as-contract tx-sender)))
      
      ;; Update conservation fund
      (var-set conservation-fund (+ (var-get conservation-fund) mint-cost))
      
      ;; Transfer NFT to buyer
      (try! (nft-transfer? wildlife-nft token-id (as-contract tx-sender) tx-sender))
      
      ;; Update project funding
      (update-project-funding (get project-id token-info) mint-cost)
      
      (print { event: "nft-purchased", token-id: token-id, buyer: tx-sender, amount: mint-cost })
      (ok true)
    )
  )
)

;; Helper Functions
(define-private (update-species-stats (species-name (string-ascii 100)) (nft-increment uint) (funding uint))
  (let ((current-data (unwrap-panic (map-get? species-info { species-name: species-name }))))
    (map-set species-info
      { species-name: species-name }
      {
        population-estimate: (get population-estimate current-data),
        threat-level: (get threat-level current-data),
        protection-priority: (get protection-priority current-data),
        total-nfts-minted: (+ (get total-nfts-minted current-data) nft-increment),
        funds-raised: (+ (get funds-raised current-data) funding)
      }
    )
  )
)

(define-private (update-owner-collection (owner principal) (species-name (string-ascii 100)) (contribution uint))
  (let ((current-collection (default-to { total-owned: u0, species-count: u0, conservation-contribution: u0 }
                                        (map-get? owner-collections { owner: owner }))))
    (map-set owner-collections
      { owner: owner }
      {
        total-owned: (+ (get total-owned current-collection) u1),
        species-count: (+ (get species-count current-collection) u1),
        conservation-contribution: (+ (get conservation-contribution current-collection) contribution)
      }
    )
  )
)

(define-private (update-project-funding (project-id uint) (amount uint))
  (let ((project (unwrap-panic (map-get? conservation-projects { project-id: project-id }))))
    (map-set conservation-projects
      { project-id: project-id }
      (merge project { current-funding: (+ (get current-funding project) amount) })
    )
  )
)

;; Administrative Functions
(define-public (set-mint-price (new-price uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set mint-price new-price)
    (print { event: "mint-price-updated", new-price: new-price })
    (ok true)
  )
)

(define-public (update-project-status (project-id uint) (new-status (string-ascii 20)))
  (let ((project (unwrap! (map-get? conservation-projects { project-id: project-id }) err-not-found)))
    (begin
      (asserts! (is-eq tx-sender contract-owner) err-owner-only)
      (map-set conservation-projects
        { project-id: project-id }
        (merge project { project-status: new-status })
      )
      (print { event: "project-status-updated", project-id: project-id, status: new-status })
      (ok true)
    )
  )
)

;; Read-only Functions
(define-read-only (get-token-metadata (token-id uint))
  (map-get? token-metadata { token-id: token-id })
)

(define-read-only (get-species-info (species-name (string-ascii 100)))
  (map-get? species-info { species-name: species-name })
)

(define-read-only (get-conservation-project (project-id uint))
  (map-get? conservation-projects { project-id: project-id })
)

(define-read-only (get-owner-collection (owner principal))
  (map-get? owner-collections { owner: owner })
)

(define-read-only (get-total-minted)
  (var-get total-minted)
)

(define-read-only (get-mint-price)
  (var-get mint-price)
)

(define-read-only (get-conservation-fund)
  (var-get conservation-fund)
)

