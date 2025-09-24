;; Ozone Protection Rewards Contract
;; Manages token incentive distribution for CFC reduction, ozone-friendly technology adoption, and atmospheric research

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u400))
(define-constant err-invalid-data (err u401))
(define-constant err-insufficient-balance (err u402))
(define-constant err-participant-not-found (err u403))
(define-constant err-already-claimed (err u404))
(define-constant err-reward-expired (err u405))
(define-constant err-invalid-verification (err u406))

;; Reward multipliers (basis points, 10000 = 1x)
(define-constant cfc-reduction-multiplier u15000) ;; 1.5x
(define-constant tech-adoption-multiplier u12000) ;; 1.2x
(define-constant research-funding-multiplier u10000) ;; 1.0x
(define-constant monitoring-operation-multiplier u8000) ;; 0.8x

;; Token amounts (micro-tokens, 1000000 = 1 token)
(define-constant base-reward-amount u1000000)
(define-constant max-individual-reward u10000000) ;; 10 tokens max per reward
(define-constant total-reward-pool u1000000000000) ;; 1 million tokens total

;; Data Variables
(define-data-var next-participant-id uint u1)
(define-data-var next-reward-id uint u1)
(define-data-var reward-pool-balance uint total-reward-pool)
(define-data-var reward-validity-period uint u4320) ;; ~30 days in blocks
(define-data-var min-verification-score uint u700) ;; 70% minimum verification

;; Data Maps
(define-map participants
  { participant-id: uint }
  {
    wallet: principal,
    organization: (string-ascii 64),
    participant-type: (string-ascii 32), ;; "individual", "organization", "researcher", "operator"
    registration-date: uint,
    total-earned: uint,
    reputation-score: uint, ;; 0-1000 scale
    active: bool,
    verification-level: uint ;; 0-1000 scale (higher = more verified)
  }
)

(define-map reward-claims
  { reward-id: uint }
  {
    participant-id: uint,
    reward-type: (string-ascii 32), ;; "cfc-reduction", "tech-adoption", "research", "monitoring"
    base-amount: uint,
    multiplier: uint,
    final-amount: uint,
    verification-score: uint,
    issue-date: uint,
    expiry-date: uint,
    claimed: bool,
    claim-date: uint,
    verifier: principal
  }
)

(define-map wallet-participants
  { wallet: principal }
  { participant-id: uint }
)

(define-map cfc-reduction-records
  { record-id: uint }
  {
    participant-id: uint,
    cfc-type: (string-ascii 32),
    reduction-amount: uint, ;; kg of CFC equivalent
    verification-method: (string-ascii 64),
    certification-body: (string-ascii 64),
    submission-date: uint,
    verified: bool
  }
)

(define-map technology-adoptions
  { adoption-id: uint }
  {
    participant-id: uint,
    technology-type: (string-ascii 64),
    implementation-scale: (string-ascii 32), ;; "small", "medium", "large", "industrial"
    environmental-impact: uint, ;; estimated ozone protection benefit
    cost-savings: uint, ;; economic benefit in micro-tokens
    adoption-date: uint,
    verified: bool
  }
)

(define-map research-contributions
  { contribution-id: uint }
  {
    participant-id: uint,
    research-type: (string-ascii 64),
    publication-reference: (string-ascii 128),
    impact-factor: uint, ;; research impact score
    peer-reviewed: bool,
    submission-date: uint,
    verified: bool
  }
)

;; Authorization Functions
(define-read-only (is-contract-owner (user principal))
  (is-eq user contract-owner)
)

(define-read-only (is-verified-participant (participant-id uint))
  (match (map-get? participants { participant-id: participant-id })
    participant (>= (get verification-level participant) (var-get min-verification-score))
    false
  )
)

;; Participant Management Functions
(define-public (register-participant
  (wallet principal)
  (organization (string-ascii 64))
  (participant-type (string-ascii 32))
  (verification-level uint)
)
  (let (
    (participant-id (var-get next-participant-id))
  )
    (asserts! (is-contract-owner tx-sender) err-owner-only)
    (asserts! (<= verification-level u1000) err-invalid-data)
    
    ;; Check if wallet already has a participant
    (asserts! (is-none (map-get? wallet-participants { wallet: wallet })) err-invalid-data)
    
    (map-set participants
      { participant-id: participant-id }
      {
        wallet: wallet,
        organization: organization,
        participant-type: participant-type,
        registration-date: stacks-block-height,
        total-earned: u0,
        reputation-score: u500, ;; Start with neutral reputation
        active: true,
        verification-level: verification-level
      }
    )
    
    (map-set wallet-participants
      { wallet: wallet }
      { participant-id: participant-id }
    )
    
    (var-set next-participant-id (+ participant-id u1))
    (ok participant-id)
  )
)

;; Reward Distribution Functions
(define-public (create-reward-claim
  (participant-id uint)
  (reward-type (string-ascii 32))
  (base-amount uint)
  (verification-score uint)
  (verifier principal)
)
  (let (
    (reward-id (var-get next-reward-id))
    (participant (unwrap! (map-get? participants { participant-id: participant-id }) err-participant-not-found))
    (multiplier (get-reward-multiplier reward-type))
    (final-amount (calculate-final-reward base-amount multiplier verification-score))
    (expiry-date (+ stacks-block-height (var-get reward-validity-period)))
  )
    (asserts! (is-contract-owner tx-sender) err-owner-only)
    (asserts! (get active participant) err-invalid-data)
    (asserts! (<= base-amount max-individual-reward) err-invalid-data)
    (asserts! (>= verification-score (var-get min-verification-score)) err-invalid-verification)
    (asserts! (>= (var-get reward-pool-balance) final-amount) err-insufficient-balance)
    
    (map-set reward-claims
      { reward-id: reward-id }
      {
        participant-id: participant-id,
        reward-type: reward-type,
        base-amount: base-amount,
        multiplier: multiplier,
        final-amount: final-amount,
        verification-score: verification-score,
        issue-date: stacks-block-height,
        expiry-date: expiry-date,
        claimed: false,
        claim-date: u0,
        verifier: verifier
      }
    )
    
    (var-set next-reward-id (+ reward-id u1))
    (ok reward-id)
  )
)

(define-public (claim-reward (reward-id uint))
  (let (
    (reward (unwrap! (map-get? reward-claims { reward-id: reward-id }) err-invalid-data))
    (participant (unwrap! (map-get? participants { participant-id: (get participant-id reward) }) err-participant-not-found))
  )
    (asserts! (is-eq tx-sender (get wallet participant)) err-invalid-data)
    (asserts! (not (get claimed reward)) err-already-claimed)
    (asserts! (<= stacks-block-height (get expiry-date reward)) err-reward-expired)
    (asserts! (>= (var-get reward-pool-balance) (get final-amount reward)) err-insufficient-balance)
    
    ;; Mark reward as claimed
    (map-set reward-claims
      { reward-id: reward-id }
      (merge reward {
        claimed: true,
        claim-date: stacks-block-height
      })
    )
    
    ;; Update participant totals
    (map-set participants
      { participant-id: (get participant-id reward) }
      (merge participant {
        total-earned: (+ (get total-earned participant) (get final-amount reward)),
        reputation-score: (if (> (+ (get reputation-score participant) u10) u1000) u1000 (+ (get reputation-score participant) u10))
      })
    )
    
    ;; Update reward pool balance
    (var-set reward-pool-balance (- (var-get reward-pool-balance) (get final-amount reward)))
    
    (ok (get final-amount reward))
  )
)

;; CFC Reduction Tracking
(define-public (submit-cfc-reduction
  (participant-id uint)
  (cfc-type (string-ascii 32))
  (reduction-amount uint)
  (verification-method (string-ascii 64))
  (certification-body (string-ascii 64))
)
  (let (
    (record-id (var-get next-reward-id)) ;; Reuse counter for simplicity
    (participant (unwrap! (map-get? participants { participant-id: participant-id }) err-participant-not-found))
  )
    (asserts! (is-eq tx-sender (get wallet participant)) err-invalid-data)
    (asserts! (> reduction-amount u0) err-invalid-data)
    
    (map-set cfc-reduction-records
      { record-id: record-id }
      {
        participant-id: participant-id,
        cfc-type: cfc-type,
        reduction-amount: reduction-amount,
        verification-method: verification-method,
        certification-body: certification-body,
        submission-date: stacks-block-height,
        verified: false
      }
    )
    
    (ok record-id)
  )
)

;; Technology Adoption Tracking
(define-public (submit-technology-adoption
  (participant-id uint)
  (technology-type (string-ascii 64))
  (implementation-scale (string-ascii 32))
  (environmental-impact uint)
  (cost-savings uint)
)
  (let (
    (adoption-id (var-get next-reward-id))
    (participant (unwrap! (map-get? participants { participant-id: participant-id }) err-participant-not-found))
  )
    (asserts! (is-eq tx-sender (get wallet participant)) err-invalid-data)
    (asserts! (> environmental-impact u0) err-invalid-data)
    
    (map-set technology-adoptions
      { adoption-id: adoption-id }
      {
        participant-id: participant-id,
        technology-type: technology-type,
        implementation-scale: implementation-scale,
        environmental-impact: environmental-impact,
        cost-savings: cost-savings,
        adoption-date: stacks-block-height,
        verified: false
      }
    )
    
    (ok adoption-id)
  )
)

;; Research Contribution Tracking
(define-public (submit-research-contribution
  (participant-id uint)
  (research-type (string-ascii 64))
  (publication-reference (string-ascii 128))
  (impact-factor uint)
  (peer-reviewed bool)
)
  (let (
    (contribution-id (var-get next-reward-id))
    (participant (unwrap! (map-get? participants { participant-id: participant-id }) err-participant-not-found))
  )
    (asserts! (is-eq tx-sender (get wallet participant)) err-invalid-data)
    (asserts! (> impact-factor u0) err-invalid-data)
    
    (map-set research-contributions
      { contribution-id: contribution-id }
      {
        participant-id: participant-id,
        research-type: research-type,
        publication-reference: publication-reference,
        impact-factor: impact-factor,
        peer-reviewed: peer-reviewed,
        submission-date: stacks-block-height,
        verified: false
      }
    )
    
    (ok contribution-id)
  )
)

;; Helper Functions
(define-private (get-reward-multiplier (reward-type (string-ascii 32)))
  (if (is-eq reward-type "cfc-reduction") cfc-reduction-multiplier
    (if (is-eq reward-type "tech-adoption") tech-adoption-multiplier
      (if (is-eq reward-type "research") research-funding-multiplier
        (if (is-eq reward-type "monitoring") monitoring-operation-multiplier
          u10000 ;; Default 1.0x
        )
      )
    )
  )
)

(define-private (calculate-final-reward (base-amount uint) (multiplier uint) (verification-score uint))
  (let (
    (multiplied-amount (/ (* base-amount multiplier) u10000))
    (verification-bonus (/ (* multiplied-amount verification-score) u1000))
  )
    (+ multiplied-amount verification-bonus)
  )
)

;; Read-only Functions
(define-read-only (get-participant-info (participant-id uint))
  (map-get? participants { participant-id: participant-id })
)

(define-read-only (get-participant-by-wallet (wallet principal))
  (match (map-get? wallet-participants { wallet: wallet })
    entry (map-get? participants { participant-id: (get participant-id entry) })
    none
  )
)

(define-read-only (get-reward-info (reward-id uint))
  (map-get? reward-claims { reward-id: reward-id })
)

(define-read-only (get-cfc-reduction-record (record-id uint))
  (map-get? cfc-reduction-records { record-id: record-id })
)

(define-read-only (get-technology-adoption (adoption-id uint))
  (map-get? technology-adoptions { adoption-id: adoption-id })
)

(define-read-only (get-research-contribution (contribution-id uint))
  (map-get? research-contributions { contribution-id: contribution-id })
)

(define-read-only (get-contract-stats)
  {
    total-participants: (- (var-get next-participant-id) u1),
    total-rewards: (- (var-get next-reward-id) u1),
    reward-pool-balance: (var-get reward-pool-balance),
    reward-validity-period: (var-get reward-validity-period),
    min-verification-score: (var-get min-verification-score)
  }
)

(define-read-only (calculate-potential-reward (base-amount uint) (reward-type (string-ascii 32)) (verification-score uint))
  (let (
    (multiplier (get-reward-multiplier reward-type))
  )
    (calculate-final-reward base-amount multiplier verification-score)
  )
)

;; Admin Functions
(define-public (update-verification-level (participant-id uint) (new-level uint))
  (let (
    (participant (unwrap! (map-get? participants { participant-id: participant-id }) err-participant-not-found))
  )
    (asserts! (is-contract-owner tx-sender) err-owner-only)
    (asserts! (<= new-level u1000) err-invalid-data)
    
    (map-set participants
      { participant-id: participant-id }
      (merge participant { verification-level: new-level })
    )
    (ok true)
  )
)

(define-public (add-to-reward-pool (amount uint))
  (begin
    (asserts! (is-contract-owner tx-sender) err-owner-only)
    (asserts! (> amount u0) err-invalid-data)
    
    (var-set reward-pool-balance (+ (var-get reward-pool-balance) amount))
    (ok true)
  )
)

(define-public (set-min-verification-score (score uint))
  (begin
    (asserts! (is-contract-owner tx-sender) err-owner-only)
    (asserts! (<= score u1000) err-invalid-data)
    
    (var-set min-verification-score score)
    (ok true)
  )
)

;; title: ozone-protection-rewards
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

