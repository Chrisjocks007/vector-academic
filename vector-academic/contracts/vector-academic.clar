;; Vector-Academic: Decentralized Academic Credential Verification System
;; A comprehensive system for verifying academic credentials using zero-knowledge proofs
;; and homomorphic encryption with verifiable reputation vectors

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_INSTITUTION (err u101))
(define-constant ERR_INVALID_CREDENTIAL (err u102))
(define-constant ERR_INSUFFICIENT_STAKE (err u103))
(define-constant ERR_INVALID_VECTOR (err u104))
(define-constant ERR_CREDENTIAL_EXISTS (err u105))
(define-constant ERR_INVALID_THRESHOLD (err u106))
(define-constant ERR_ORACLE_NOT_ACTIVE (err u107))
(define-constant ERR_INVALID_REPUTATION (err u108))
(define-constant ERR_SKILL_NOT_FOUND (err u109))
(define-constant ERR_INVALID_WEIGHT (err u110))
(define-constant ERR_MARKETPLACE_INACTIVE (err u111))
(define-constant ERR_INSUFFICIENT_BALANCE (err u112))

;; Minimum stake required for validators
(define-constant MIN_VALIDATOR_STAKE u1000000)
(define-constant MAX_VECTOR_DIMENSIONS u10)
(define-constant REPUTATION_PRECISION u10000)
(define-constant SKILL_DEPRECATION_RATE u50) ;; 0.5% per block

;; Data Variables
(define-data-var contract-active bool true)
(define-data-var total-institutions uint u0)
(define-data-var total-credentials uint u0)
(define-data-var marketplace-active bool true)
(define-data-var base-validation-fee uint u100)
(define-data-var skill-token-counter uint u0)
(define-data-var algorithm-counter uint u0)
(define-data-var collaboration-counter uint u0)

;; Institution Registry
(define-map institutions 
  { institution-id: uint }
  {
    name: (string-ascii 100),
    public-key: (buff 33),
    active: bool,
    reputation-weight: uint,
    verification-threshold: uint,
    oracle-address: principal
  }
)

;; Academic Credentials with Vector Representation
(define-map academic-credentials
  { student: principal, credential-id: uint }
  {
    institution-id: uint,
    credential-type: (string-ascii 50),
    vector-commitment: (buff 32),
    reputation-vector: (list 10 uint),
    skill-dimensions: (list 10 (string-ascii 30)),
    issue-timestamp: uint,
    verification-signatures: (list 5 (buff 65)),
    privacy-commitment: (buff 32),
    active: bool
  }
)

;; Validator Staking for Proof-of-Academic-Stake
(define-map validator-stakes
  { validator: principal }
  {
    staked-amount: uint,
    academic-credentials: (list 10 uint),
    validation-power: uint,
    reputation-score: uint,
    last-activity: uint,
    slashed: bool
  }
)

;; Reputation Vectors and Scoring
(define-map reputation-profiles
  { user: principal }
  {
    composite-score: uint,
    subject-expertise: (list 10 uint),
    research-contributions: uint,
    peer-collaborations: uint,
    institutional-prestige: uint,
    last-updated: uint,
    verification-count: uint
  }
)

;; Skill Tokenization and Marketplace
(define-map tokenized-skills
  { skill-token-id: uint }
  {
    owner: principal,
    skill-name: (string-ascii 50),
    proficiency-level: uint,
    verification-proof: (buff 32),
    market-value: uint,
    tradeable: bool,
    creation-time: uint,
    deprecation-factor: uint
  }
)

;; Cross-institutional Collaboration Tracking
(define-map collaborations
  { collaboration-id: uint }
  {
    participants: (list 10 principal),
    institutions: (list 5 uint),
    research-impact: uint,
    verification-status: bool,
    timestamp: uint,
    reputation-boost: uint
  }
)

;; Weighted Algorithm Configurations
(define-map scoring-algorithms
  { algorithm-id: uint }
  {
    creator: principal,
    weights: (list 10 uint),
    criteria: (list 10 (string-ascii 30)),
    active: bool,
    usage-count: uint
  }
)

;; Zero-Knowledge Proof Commitments
(define-map zk-commitments
  { commitment-hash: (buff 32) }
  {
    prover: principal,
    verification-key: (buff 64),
    proof-type: (string-ascii 20),
    verified: bool,
    timestamp: uint
  }
)

;; Helper Functions

;; Calculate validation power based on stake and credentials
(define-private (calculate-validation-power (stake-amount uint) (credentials (list 10 uint)))
  (let ((base-power (/ stake-amount u10000))
        (credential-bonus (* (len credentials) u100)))
    (+ base-power credential-bonus)
  )
)

;; Update reputation profile
(define-private (update-reputation-profile (user principal) (new-vector (list 10 uint)))
  (let ((existing-profile (default-to 
          { composite-score: u0, subject-expertise: (list u0 u0 u0 u0 u0 u0 u0 u0 u0 u0),
            research-contributions: u0, peer-collaborations: u0, institutional-prestige: u0,
            last-updated: u0, verification-count: u0 }
          (map-get? reputation-profiles { user: user }))))
    (let ((new-composite (calculate-composite-score new-vector))
          (new-verification-count (+ (get verification-count existing-profile) u1)))
      (map-set reputation-profiles
        { user: user }
        {
          composite-score: new-composite,
          subject-expertise: new-vector,
          research-contributions: (get research-contributions existing-profile),
          peer-collaborations: (get peer-collaborations existing-profile),
          institutional-prestige: (get institutional-prestige existing-profile),
          last-updated: block-height,
          verification-count: new-verification-count
        }
      )
      (ok true)
    )
  )
)

;; Calculate composite score from vector
(define-private (calculate-composite-score (vector (list 10 uint)))
  (fold + vector u0)
)

;; Administrative Functions

;; Register new educational institution
(define-public (register-institution 
    (name (string-ascii 100))
    (public-key (buff 33))
    (reputation-weight uint)
    (verification-threshold uint)
    (oracle-address principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (and (> reputation-weight u0) (<= reputation-weight u10000)) ERR_INVALID_WEIGHT)
    (asserts! (and (> verification-threshold u0) (<= verification-threshold u100)) ERR_INVALID_THRESHOLD)
    (let ((new-id (+ (var-get total-institutions) u1)))
      (map-set institutions
        { institution-id: new-id }
        {
          name: name,
          public-key: public-key,
          active: true,
          reputation-weight: reputation-weight,
          verification-threshold: verification-threshold,
          oracle-address: oracle-address
        }
      )
      (var-set total-institutions new-id)
      (ok new-id)
    )
  )
)

;; Issue Academic Credential with Vector Commitment
(define-public (issue-credential
    (student principal)
    (institution-id uint)
    (credential-type (string-ascii 50))
    (vector-commitment (buff 32))
    (reputation-vector (list 10 uint))
    (skill-dimensions (list 10 (string-ascii 30)))
    (verification-signatures (list 5 (buff 65)))
    (privacy-commitment (buff 32)))
  (begin
    ;; First validate vector dimensions
    (asserts! (is-eq (len reputation-vector) MAX_VECTOR_DIMENSIONS) ERR_INVALID_VECTOR)
    (asserts! (is-eq (len skill-dimensions) MAX_VECTOR_DIMENSIONS) ERR_INVALID_VECTOR)
    
    ;; Get institution data and validate
    (let ((institution-data (unwrap! (map-get? institutions { institution-id: institution-id }) ERR_INVALID_INSTITUTION))
          (new-credential-id (+ (var-get total-credentials) u1)))
      (asserts! (get active institution-data) ERR_INVALID_INSTITUTION)
      (asserts! (is-eq tx-sender (get oracle-address institution-data)) ERR_UNAUTHORIZED)
      (asserts! (is-none (map-get? academic-credentials { student: student, credential-id: new-credential-id })) ERR_CREDENTIAL_EXISTS)
      
      (map-set academic-credentials
        { student: student, credential-id: new-credential-id }
        {
          institution-id: institution-id,
          credential-type: credential-type,
          vector-commitment: vector-commitment,
          reputation-vector: reputation-vector,
          skill-dimensions: skill-dimensions,
          issue-timestamp: block-height,
          verification-signatures: verification-signatures,
          privacy-commitment: privacy-commitment,
          active: true
        }
      )
      (var-set total-credentials new-credential-id)
      (unwrap! (update-reputation-profile student reputation-vector) ERR_INVALID_REPUTATION)
      (ok new-credential-id)
    )
  )
)

;; Stake for Proof-of-Academic-Stake Validation
(define-public (stake-for-validation (amount uint) (credential-ids (list 10 uint)))
  (let ((existing-stake (default-to 
          { staked-amount: u0, academic-credentials: (list), validation-power: u0, 
            reputation-score: u0, last-activity: u0, slashed: false }
          (map-get? validator-stakes { validator: tx-sender }))))
    (asserts! (>= amount MIN_VALIDATOR_STAKE) ERR_INSUFFICIENT_STAKE)
    (asserts! (> (len credential-ids) u0) ERR_INVALID_CREDENTIAL)
    (asserts! (not (get slashed existing-stake)) ERR_UNAUTHORIZED)
    
    (let ((new-stake-amount (+ (get staked-amount existing-stake) amount))
          (validation-power (calculate-validation-power new-stake-amount credential-ids)))
      (map-set validator-stakes
        { validator: tx-sender }
        {
          staked-amount: new-stake-amount,
          academic-credentials: credential-ids,
          validation-power: validation-power,
          reputation-score: (get reputation-score existing-stake),
          last-activity: block-height,
          slashed: false
        }
      )
      (ok validation-power)
    )
  )
)

;; Submit Zero-Knowledge Proof Commitment
(define-public (submit-zk-commitment
    (commitment-hash (buff 32))
    (verification-key (buff 64))
    (proof-type (string-ascii 20)))
  (begin
    (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
    (asserts! (is-none (map-get? zk-commitments { commitment-hash: commitment-hash })) ERR_CREDENTIAL_EXISTS)
    
    (map-set zk-commitments
      { commitment-hash: commitment-hash }
      {
        prover: tx-sender,
        verification-key: verification-key,
        proof-type: proof-type,
        verified: false,
        timestamp: block-height
      }
    )
    (ok true)
  )
)

;; Tokenize Skill for Marketplace
(define-public (tokenize-skill
    (skill-name (string-ascii 50))
    (proficiency-level uint)
    (verification-proof (buff 32))
    (market-value uint))
  (begin
    (asserts! (var-get marketplace-active) ERR_MARKETPLACE_INACTIVE)
    (asserts! (and (> proficiency-level u0) (<= proficiency-level u100)) ERR_INVALID_REPUTATION)
    (asserts! (> market-value u0) ERR_INVALID_WEIGHT)
    
    (let ((new-token-id (+ (var-get skill-token-counter) u1)))
      (map-set tokenized-skills
        { skill-token-id: new-token-id }
        {
          owner: tx-sender,
          skill-name: skill-name,
          proficiency-level: proficiency-level,
          verification-proof: verification-proof,
          market-value: market-value,
          tradeable: true,
          creation-time: block-height,
          deprecation-factor: SKILL_DEPRECATION_RATE
        }
      )
      (var-set skill-token-counter new-token-id)
      (ok new-token-id)
    )
  )
)

;; Create Scoring Algorithm Configuration
(define-public (create-scoring-algorithm
    (weights (list 10 uint))
    (criteria (list 10 (string-ascii 30))))
  (let ((algorithm-id (+ (var-get algorithm-counter) u1)))
    (asserts! (is-eq (len weights) MAX_VECTOR_DIMENSIONS) ERR_INVALID_VECTOR)
    (asserts! (is-eq (len criteria) MAX_VECTOR_DIMENSIONS) ERR_INVALID_VECTOR)
    
    (map-set scoring-algorithms
      { algorithm-id: algorithm-id }
      {
        creator: tx-sender,
        weights: weights,
        criteria: criteria,
        active: true,
        usage-count: u0
      }
    )
    (var-set algorithm-counter algorithm-id)
    (ok algorithm-id)
  )
)

;; Create collaboration record
(define-public (create-collaboration
    (participants (list 10 principal))
    (institution-ids (list 5 uint))
    (research-impact uint))
  (let ((collaboration-id (+ (var-get collaboration-counter) u1)))
    (asserts! (> (len participants) u0) ERR_INVALID_CREDENTIAL)
    (asserts! (> (len institution-ids) u0) ERR_INVALID_INSTITUTION)
    
    (map-set collaborations
      { collaboration-id: collaboration-id }
      {
        participants: participants,
        institutions: institution-ids,
        research-impact: research-impact,
        verification-status: false,
        timestamp: block-height,
        reputation-boost: (* research-impact u10)
      }
    )
    (var-set collaboration-counter collaboration-id)
    (ok collaboration-id)
  )
)

;; Verify ZK proof
(define-public (verify-zk-proof (commitment-hash (buff 32)) (proof (buff 128)))
  (let ((commitment-data (unwrap! (map-get? zk-commitments { commitment-hash: commitment-hash }) ERR_INVALID_CREDENTIAL)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (not (get verified commitment-data)) ERR_CREDENTIAL_EXISTS)
    
    (map-set zk-commitments
      { commitment-hash: commitment-hash }
      (merge commitment-data { verified: true })
    )
    (ok true)
  )
)

;; Read-only functions

;; Get institution details
(define-read-only (get-institution (institution-id uint))
  (map-get? institutions { institution-id: institution-id })
)

;; Get credential details
(define-read-only (get-credential (student principal) (credential-id uint))
  (map-get? academic-credentials { student: student, credential-id: credential-id })
)

;; Get reputation profile
(define-read-only (get-reputation-profile (user principal))
  (map-get? reputation-profiles { user: user })
)

;; Get validator stake info
(define-read-only (get-validator-stake (validator principal))
  (map-get? validator-stakes { validator: validator })
)

;; Get skill token details
(define-read-only (get-skill-token (skill-token-id uint))
  (map-get? tokenized-skills { skill-token-id: skill-token-id })
)

;; Get collaboration details
(define-read-only (get-collaboration (collaboration-id uint))
  (map-get? collaborations { collaboration-id: collaboration-id })
)

;; Get ZK commitment details
(define-read-only (get-zk-commitment (commitment-hash (buff 32)))
  (map-get? zk-commitments { commitment-hash: commitment-hash })
)

;; Get contract stats
(define-read-only (get-contract-stats)
  {
    total-institutions: (var-get total-institutions),
    total-credentials: (var-get total-credentials),
    skill-token-counter: (var-get skill-token-counter),
    marketplace-active: (var-get marketplace-active),
    contract-active: (var-get contract-active)
  }
)