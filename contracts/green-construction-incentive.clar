;; Tokenized Green Construction Incentive Contract
;; Rewards builders who meet environmental performance standards

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-insufficient-score (err u105))
(define-constant err-not-auditor (err u106))
(define-constant err-already-auditor (err u107))
(define-constant err-already-claimed (err u108))
(define-constant err-not-verified (err u109))
(define-constant err-invalid-tier (err u110))
(define-constant err-auditor-inactive (err u111))
(define-constant err-project-not-completed (err u112))

;; Performance tiers
(define-constant tier-bronze u1)
(define-constant tier-silver u2)
(define-constant tier-gold u3)
(define-constant tier-platinum u4)

;; Project status codes
(define-constant status-registered u1)
(define-constant status-in-progress u2)
(define-constant status-audit-requested u3)
(define-constant status-verified u4)
(define-constant status-rejected u5)
(define-constant status-completed u6)

;; Reward multipliers (in basis points, 10000 = 1x)
(define-constant bronze-multiplier u10000)
(define-constant silver-multiplier u15000)
(define-constant gold-multiplier u20000)
(define-constant platinum-multiplier u30000)

;; Score thresholds for each tier
(define-constant bronze-threshold u6000)
(define-constant silver-threshold u7500)
(define-constant gold-threshold u8500)
(define-constant platinum-threshold u9500)

;; Data Variables
(define-data-var project-counter uint u0)
(define-data-var auditor-counter uint u0)
(define-data-var total-tokens-distributed uint u0)
(define-data-var base-reward-amount uint u1000000)

;; Data Maps

;; Project registry with comprehensive environmental metrics
(define-map projects
  { project-id: uint }
  {
    builder: principal,
    project-name: (string-ascii 100),
    location: (string-ascii 100),
    energy-score: uint,
    water-score: uint,
    materials-score: uint,
    waste-score: uint,
    air-quality-score: uint,
    innovation-score: uint,
    total-score: uint,
    performance-tier: uint,
    status: uint,
    registration-block: uint,
    completion-block: uint,
    verified-by: (optional principal),
    reward-amount: uint,
    reward-claimed: bool
  }
)

;; Auditor registry with reputation tracking
(define-map auditors
  { auditor: principal }
  {
    auditor-id: uint,
    certified-by: principal,
    certification-block: uint,
    total-audits: uint,
    successful-audits: uint,
    active: bool,
    specialization: (string-ascii 50)
  }
)

;; Builder token balances
(define-map token-balances
  { builder: principal }
  { balance: uint }
)

;; Project verification records
(define-map verification-records
  { project-id: uint, auditor: principal }
  {
    verification-block: uint,
    audit-notes: (string-ascii 200),
    approved: bool
  }
)

;; Builder project history
(define-map builder-projects
  { builder: principal, index: uint }
  { project-id: uint }
)

(define-map builder-project-count
  { builder: principal }
  { count: uint }
)

;; Read-only functions

(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-auditor (auditor principal))
  (map-get? auditors { auditor: auditor })
)

(define-read-only (get-token-balance (builder principal))
  (default-to { balance: u0 } (map-get? token-balances { builder: builder }))
)

(define-read-only (get-verification-record (project-id uint) (auditor principal))
  (map-get? verification-records { project-id: project-id, auditor: auditor })
)

(define-read-only (get-project-counter)
  (var-get project-counter)
)

(define-read-only (get-auditor-counter)
  (var-get auditor-counter)
)

(define-read-only (get-total-tokens-distributed)
  (var-get total-tokens-distributed)
)

(define-read-only (get-base-reward-amount)
  (var-get base-reward-amount)
)

(define-read-only (calculate-total-score 
  (energy uint) 
  (water uint) 
  (materials uint) 
  (waste uint) 
  (air-quality uint) 
  (innovation uint))
  (/ (+ energy water materials waste air-quality innovation) u6)
)

(define-read-only (determine-performance-tier (total-score uint))
  (if (>= total-score platinum-threshold)
    tier-platinum
    (if (>= total-score gold-threshold)
      tier-gold
      (if (>= total-score silver-threshold)
        tier-silver
        (if (>= total-score bronze-threshold)
          tier-bronze
          u0
        )
      )
    )
  )
)

(define-read-only (calculate-reward (total-score uint) (tier uint))
  (let
    (
      (base (var-get base-reward-amount))
      (multiplier (if (is-eq tier tier-platinum)
                    platinum-multiplier
                    (if (is-eq tier tier-gold)
                      gold-multiplier
                      (if (is-eq tier tier-silver)
                        silver-multiplier
                        bronze-multiplier
                      )
                    )
                  ))
    )
    (/ (* base multiplier) u10000)
  )
)

(define-read-only (get-builder-project-count (builder principal))
  (default-to { count: u0 } (map-get? builder-project-count { builder: builder }))
)

(define-read-only (get-builder-project (builder principal) (index uint))
  (map-get? builder-projects { builder: builder, index: index })
)

;; Public functions

;; Register a new construction project with environmental metrics
(define-public (register-project
  (project-name (string-ascii 100))
  (location (string-ascii 100))
  (energy-score uint)
  (water-score uint)
  (materials-score uint)
  (waste-score uint)
  (air-quality-score uint)
  (innovation-score uint))
  (let
    (
      (new-project-id (+ (var-get project-counter) u1))
      (total-score (calculate-total-score energy-score water-score materials-score waste-score air-quality-score innovation-score))
      (tier (determine-performance-tier total-score))
      (builder-count (get count (get-builder-project-count tx-sender)))
    )
    (asserts! (>= total-score bronze-threshold) err-insufficient-score)
    (asserts! (> tier u0) err-invalid-tier)
    
    (map-set projects
      { project-id: new-project-id }
      {
        builder: tx-sender,
        project-name: project-name,
        location: location,
        energy-score: energy-score,
        water-score: water-score,
        materials-score: materials-score,
        waste-score: waste-score,
        air-quality-score: air-quality-score,
        innovation-score: innovation-score,
        total-score: total-score,
        performance-tier: tier,
        status: status-registered,
        registration-block: stacks-block-height,
        completion-block: u0,
        verified-by: none,
        reward-amount: u0,
        reward-claimed: false
      }
    )
    
    (map-set builder-projects
      { builder: tx-sender, index: builder-count }
      { project-id: new-project-id }
    )
    
    (map-set builder-project-count
      { builder: tx-sender }
      { count: (+ builder-count u1) }
    )
    
    (var-set project-counter new-project-id)
    (ok new-project-id)
  )
)

;; Update project status throughout construction lifecycle
(define-public (update-project-status (project-id uint) (new-status uint))
  (let
    (
      (project (unwrap! (get-project project-id) err-not-found))
    )
    (asserts! (is-eq (get builder project) tx-sender) err-unauthorized)
    (asserts! (<= new-status status-completed) err-invalid-status)
    
    (map-set projects
      { project-id: project-id }
      (merge project { status: new-status })
    )
    (ok true)
  )
)

;; Request audit when project reaches completion milestone
(define-public (request-audit (project-id uint))
  (let
    (
      (project (unwrap! (get-project project-id) err-not-found))
    )
    (asserts! (is-eq (get builder project) tx-sender) err-unauthorized)
    (asserts! (or (is-eq (get status project) status-registered) 
                  (is-eq (get status project) status-in-progress)) err-invalid-status)
    
    (map-set projects
      { project-id: project-id }
      (merge project { 
        status: status-audit-requested,
        completion-block: stacks-block-height
      })
    )
    (ok true)
  )
)

;; Auditor verifies project environmental performance
(define-public (verify-project 
  (project-id uint) 
  (approved bool)
  (audit-notes (string-ascii 200)))
  (let
    (
      (project (unwrap! (get-project project-id) err-not-found))
      (auditor-info (unwrap! (get-auditor tx-sender) err-not-auditor))
      (reward (calculate-reward (get total-score project) (get performance-tier project)))
    )
    (asserts! (get active auditor-info) err-auditor-inactive)
    (asserts! (is-eq (get status project) status-audit-requested) err-invalid-status)
    
    (map-set verification-records
      { project-id: project-id, auditor: tx-sender }
      {
        verification-block: stacks-block-height,
        audit-notes: audit-notes,
        approved: approved
      }
    )
    
    (map-set projects
      { project-id: project-id }
      (merge project {
        status: (if approved status-verified status-rejected),
        verified-by: (some tx-sender),
        reward-amount: (if approved reward u0)
      })
    )
    
    (map-set auditors
      { auditor: tx-sender }
      (merge auditor-info {
        total-audits: (+ (get total-audits auditor-info) u1),
        successful-audits: (if approved 
                             (+ (get successful-audits auditor-info) u1)
                             (get successful-audits auditor-info))
      })
    )
    
    (ok approved)
  )
)

;; Builder claims reward tokens after successful verification
(define-public (claim-reward (project-id uint))
  (let
    (
      (project (unwrap! (get-project project-id) err-not-found))
      (current-balance (get balance (get-token-balance (get builder project))))
      (reward (get reward-amount project))
    )
    (asserts! (is-eq (get builder project) tx-sender) err-unauthorized)
    (asserts! (is-eq (get status project) status-verified) err-not-verified)
    (asserts! (not (get reward-claimed project)) err-already-claimed)
    
    (map-set token-balances
      { builder: tx-sender }
      { balance: (+ current-balance reward) }
    )
    
    (map-set projects
      { project-id: project-id }
      (merge project { 
        reward-claimed: true,
        status: status-completed
      })
    )
    
    (var-set total-tokens-distributed (+ (var-get total-tokens-distributed) reward))
    (ok reward)
  )
)

;; Administrative functions

;; Certify a new environmental auditor
(define-public (certify-auditor (auditor principal) (specialization (string-ascii 50)))
  (let
    (
      (new-auditor-id (+ (var-get auditor-counter) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-none (get-auditor auditor)) err-already-auditor)
    
    (map-set auditors
      { auditor: auditor }
      {
        auditor-id: new-auditor-id,
        certified-by: tx-sender,
        certification-block: stacks-block-height,
        total-audits: u0,
        successful-audits: u0,
        active: true,
        specialization: specialization
      }
    )
    
    (var-set auditor-counter new-auditor-id)
    (ok new-auditor-id)
  )
)

;; Deactivate an auditor
(define-public (deactivate-auditor (auditor principal))
  (let
    (
      (auditor-info (unwrap! (get-auditor auditor) err-not-auditor))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set auditors
      { auditor: auditor }
      (merge auditor-info { active: false })
    )
    (ok true)
  )
)

;; Reactivate an auditor
(define-public (reactivate-auditor (auditor principal))
  (let
    (
      (auditor-info (unwrap! (get-auditor auditor) err-not-auditor))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set auditors
      { auditor: auditor }
      (merge auditor-info { active: true })
    )
    (ok true)
  )
)

;; Adjust base reward amount to adapt to market conditions
(define-public (set-base-reward-amount (new-amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set base-reward-amount new-amount)
    (ok true)
  )
)

;; title: green-construction-incentive
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

