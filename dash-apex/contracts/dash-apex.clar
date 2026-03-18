;; DashApex Governance Contract
;; Clarity Version 2 | Epoch 2.1
;; Dynamic Reputation Staking (DRS) with Multi-Dimensional Competency Mapping

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)

;; Error codes
(define-constant ERR-NOT-AUTHORIZED         (err u100))
(define-constant ERR-ALREADY-REGISTERED     (err u101))
(define-constant ERR-NOT-REGISTERED         (err u102))
(define-constant ERR-PROPOSAL-NOT-FOUND     (err u103))
(define-constant ERR-PROPOSAL-CLOSED        (err u104))
(define-constant ERR-PROPOSAL-ACTIVE        (err u105))
(define-constant ERR-ALREADY-VOTED          (err u106))
(define-constant ERR-INSUFFICIENT-REP       (err u107))
(define-constant ERR-INVALID-STAKE          (err u108))
(define-constant ERR-QUORUM-NOT-MET         (err u109))
(define-constant ERR-INVALID-DOMAIN         (err u110))
(define-constant ERR-ZERO-STAKE             (err u111))

;; Governance parameters
(define-constant BASE-QUORUM-PCT            u30)   ;; 30% base quorum
(define-constant COMPLEX-QUORUM-PCT         u51)   ;; 51% for complex proposals
(define-constant CRITICAL-QUORUM-PCT        u67)   ;; 67% for critical proposals
(define-constant REP-DECAY-INTERVAL         u144)  ;; ~1 day in blocks
(define-constant DECAY-RATE-BPS             u50)   ;; 0.5% decay per interval (basis points)
(define-constant DISSENT-REWARD-BPS         u200)  ;; 2% bonus for winning dissent
(define-constant MAX-STAKE-PCT              u50)   ;; max 50% of rep staked per proposal
(define-constant VOTING-PERIOD              u1008) ;; ~1 week in blocks
(define-constant INITIAL-REP               u100)  ;; rep granted on registration
(define-constant MIN-STAKE                  u1)

;; Domain IDs (competency areas)
(define-constant DOMAIN-PROTOCOL   u1)
(define-constant DOMAIN-FINANCE    u2)
(define-constant DOMAIN-COMMUNITY  u3)
(define-constant DOMAIN-TECHNICAL  u4)
(define-constant DOMAIN-LEGAL      u5)

;; Proposal complexity levels
(define-constant COMPLEXITY-LOW      u1)
(define-constant COMPLEXITY-MEDIUM   u2)
(define-constant COMPLEXITY-CRITICAL u3)

;; ============================================================
;; DATA MAPS AND VARS
;; ============================================================

;; Global counters
(define-data-var proposal-nonce uint u0)
(define-data-var total-members  uint u0)

;; Member registry
;; Stores base reputation, last activity block, and staked amount
(define-map members
  { address: principal }
  {
    reputation:       uint,
    staked:           uint,
    last-active:      uint,
    registered-block: uint
  }
)

;; Per-domain competency scores for each member
(define-map competency-scores
  { address: principal, domain: uint }
  { score: uint }
)

;; Proposal storage
(define-map proposals
  { id: uint }
  {
    proposer:        principal,
    title:           (string-ascii 128),
    domain:          uint,
    complexity:      uint,
    yes-stake:       uint,
    no-stake:        uint,
    start-block:     uint,
    end-block:       uint,
    executed:        bool,
    passed:          bool
  }
)

;; Vote records - one vote per member per proposal
(define-map votes
  { proposal-id: uint, voter: principal }
  {
    in-favor: bool,
    stake:    uint
  }
)

;; ============================================================
;; PRIVATE HELPERS
;; ============================================================

;; Check whether a domain ID is valid
(define-private (valid-domain (domain uint))
  (or
    (is-eq domain DOMAIN-PROTOCOL)
    (is-eq domain DOMAIN-FINANCE)
    (is-eq domain DOMAIN-COMMUNITY)
    (is-eq domain DOMAIN-TECHNICAL)
    (is-eq domain DOMAIN-LEGAL)
  )
)

;; Return the quorum threshold (in basis points x10 = percentage) for a given complexity
(define-private (quorum-for-complexity (complexity uint))
  (if (is-eq complexity COMPLEXITY-CRITICAL)
    CRITICAL-QUORUM-PCT
    (if (is-eq complexity COMPLEXITY-MEDIUM)
      COMPLEX-QUORUM-PCT
      BASE-QUORUM-PCT
    )
  )
)

;; Apply reputation decay: returns decayed reputation value
;; decay = rep * DECAY-RATE-BPS * intervals / 10000
(define-private (decayed-reputation (rep uint) (last-active uint))
  (let (
    (intervals (/ (- block-height last-active) REP-DECAY-INTERVAL))
    (decay     (/ (* rep (* DECAY-RATE-BPS intervals)) u10000))
  )
    (if (> decay rep) u0 (- rep decay))
  )
)

;; Get effective (post-decay) reputation for an address
(define-private (effective-rep (address principal))
  (match (map-get? members { address: address })
    member (decayed-reputation (get reputation member) (get last-active member))
    u0
  )
)

;; Compute domain competency multiplier (100 = 1x, 150 = 1.5x)
;; Members with higher competency in the proposal domain get a boost
(define-private (competency-multiplier (address principal) (domain uint))
  (match (map-get? competency-scores { address: address, domain: domain })
    cs (let ((score (get score cs)))
         (if (>= score u80) u150
         (if (>= score u50) u125
         u100)))
    u100
  )
)

;; Weighted stake = raw-stake * competency-multiplier / 100
(define-private (weighted-stake (raw-stake uint) (address principal) (domain uint))
  (/ (* raw-stake (competency-multiplier address domain)) u100)
)

;; ============================================================
;; PUBLIC FUNCTIONS
;; ============================================================

;; --- Member Registration ---

;; Register as a governance member and receive initial reputation
(define-public (register-member)
  (begin
    (asserts! (is-none (map-get? members { address: tx-sender })) ERR-ALREADY-REGISTERED)
    (map-set members
      { address: tx-sender }
      {
        reputation:       INITIAL-REP,
        staked:           u0,
        last-active:      block-height,
        registered-block: block-height
      }
    )
    (var-set total-members (+ (var-get total-members) u1))
    (ok true)
  )
)

;; --- Proposal Lifecycle ---

;; Create a new governance proposal
(define-public (create-proposal
    (title      (string-ascii 128))
    (domain     uint)
    (complexity uint))
  (let (
    (member  (unwrap! (map-get? members { address: tx-sender }) ERR-NOT-REGISTERED))
    (eff-rep (effective-rep tx-sender))
    (pid     (+ (var-get proposal-nonce) u1))
  )
    (asserts! (valid-domain domain) ERR-INVALID-DOMAIN)
    (asserts! (or (is-eq complexity COMPLEXITY-LOW)
                  (is-eq complexity COMPLEXITY-MEDIUM)
                  (is-eq complexity COMPLEXITY-CRITICAL)) ERR-INVALID-DOMAIN)
    (asserts! (>= eff-rep u10) ERR-INSUFFICIENT-REP)

    (var-set proposal-nonce pid)
    (map-set proposals
      { id: pid }
      {
        proposer:    tx-sender,
        title:       title,
        domain:      domain,
        complexity:  complexity,
        yes-stake:   u0,
        no-stake:    u0,
        start-block: block-height,
        end-block:   (+ block-height VOTING-PERIOD),
        executed:    false,
        passed:      false
      }
    )
    ;; Update last-active
    (map-set members { address: tx-sender }
      (merge member { last-active: block-height })
    )
    (ok pid)
  )
)

;; --- Voting ---

;; Cast a vote by staking reputation on a proposal
;; in-favor: true = YES, false = NO (dissent)
(define-public (cast-vote
    (proposal-id uint)
    (in-favor    bool)
    (stake-amount uint))
  (let (
    (proposal  (unwrap! (map-get? proposals { id: proposal-id }) ERR-PROPOSAL-NOT-FOUND))
    (member    (unwrap! (map-get? members { address: tx-sender }) ERR-NOT-REGISTERED))
    (eff-rep   (effective-rep tx-sender))
    (max-stake (/ (* eff-rep MAX-STAKE-PCT) u100))
    (w-stake   (weighted-stake stake-amount tx-sender (get domain proposal)))
  )
    ;; Voting window must be open
    (asserts! (<= block-height (get end-block proposal)) ERR-PROPOSAL-CLOSED)
    (asserts! (>= block-height (get start-block proposal)) ERR-PROPOSAL-CLOSED)
    ;; No double voting
    (asserts! (is-none (map-get? votes { proposal-id: proposal-id, voter: tx-sender })) ERR-ALREADY-VOTED)
    ;; Stake validation
    (asserts! (>= stake-amount MIN-STAKE) ERR-ZERO-STAKE)
    (asserts! (<= stake-amount max-stake) ERR-INSUFFICIENT-REP)
    (asserts! (<= (+ (get staked member) stake-amount) eff-rep) ERR-INSUFFICIENT-REP)

    ;; Record vote
    (map-set votes
      { proposal-id: proposal-id, voter: tx-sender }
      { in-favor: in-favor, stake: stake-amount }
    )

    ;; Update proposal stake totals using weighted stake
    (if in-favor
      (map-set proposals { id: proposal-id }
        (merge proposal { yes-stake: (+ (get yes-stake proposal) w-stake) })
      )
      (map-set proposals { id: proposal-id }
        (merge proposal { no-stake: (+ (get no-stake proposal) w-stake) })
      )
    )

    ;; Lock staked rep for voter
    (map-set members { address: tx-sender }
      (merge member {
        staked:      (+ (get staked member) stake-amount),
        last-active: block-height
      })
    )
    (ok true)
  )
)

;; --- Proposal Finalization ---

;; Finalize a proposal after its voting period ends
;; Evaluates quorum and majority; resolves reputation rewards/penalties
(define-public (finalize-proposal (proposal-id uint))
  (let (
    (proposal    (unwrap! (map-get? proposals { id: proposal-id }) ERR-PROPOSAL-NOT-FOUND))
    (total-stake (+ (get yes-stake proposal) (get no-stake proposal)))
    (quorum-pct  (quorum-for-complexity (get complexity proposal)))
    ;; Total rep at time of creation used as denominator approximation (total-members * INITIAL-REP)
    (total-rep   (* (var-get total-members) INITIAL-REP))
    (quorum-met  (>= (* total-stake u100) (* total-rep quorum-pct)))
    (passed      (and quorum-met (> (get yes-stake proposal) (get no-stake proposal))))
  )
    (asserts! (> block-height (get end-block proposal)) ERR-PROPOSAL-ACTIVE)
    (asserts! (not (get executed proposal)) ERR-PROPOSAL-CLOSED)

    ;; Mark proposal as finalized
    (map-set proposals { id: proposal-id }
      (merge proposal { executed: true, passed: passed })
    )
    (ok passed)
  )
)

;; --- Reputation Settlement ---

;; Claim reputation outcome after a proposal is finalized
;; Winners recover stake + bonus; losers forfeit a portion of stake
(define-public (claim-reputation (proposal-id uint))
  (let (
    (proposal (unwrap! (map-get? proposals { id: proposal-id }) ERR-PROPOSAL-NOT-FOUND))
    (vote     (unwrap! (map-get? votes { proposal-id: proposal-id, voter: tx-sender }) ERR-NOT-REGISTERED))
    (member   (unwrap! (map-get? members { address: tx-sender }) ERR-NOT-REGISTERED))
    (stake    (get stake vote))
    (won      (is-eq (get in-favor vote) (get passed proposal)))
    (dissent  (and (not (get in-favor vote)) (get passed proposal))) ;; minority correct dissent
  )
    (asserts! (get executed proposal) ERR-PROPOSAL-ACTIVE)

    (let (
      ;; Dissent protection: if voter said NO but proposal passed (correct dissent prediction),
      ;; they receive a bonus. Otherwise, standard win/loss logic applies.
      (rep-delta
        (if dissent
          ;; Dissent reward: recover stake + bonus
          (+ stake (/ (* stake DISSENT-REWARD-BPS) u10000))
          (if won
            ;; Normal win: recover stake only
            stake
            ;; Loss: forfeit 50% of stake (burned/redistributed via on-chain treasury in production)
            (/ stake u2)
          )
        )
      )
      (new-rep
        (if won
          ;; Return staked rep on win
          (+ (get reputation member) u0) ;; stake already locked, net neutral
          ;; Reduce rep on loss by forfeited half
          (let ((forfeited (- stake (/ stake u2))))
            (if (> forfeited (get reputation member))
              u0
              (- (get reputation member) forfeited)
            )
          )
        )
      )
      (new-staked (if (>= (get staked member) stake) (- (get staked member) stake) u0))
    )
      ;; Apply updated reputation and unlock stake
      (map-set members { address: tx-sender }
        (merge member {
          reputation:  (if won (+ new-rep (if dissent (/ (* stake DISSENT-REWARD-BPS) u10000) u0)) new-rep),
          staked:      new-staked,
          last-active: block-height
        })
      )
      ;; Remove vote record (prevent double-claim)
      (map-delete votes { proposal-id: proposal-id, voter: tx-sender })
      (ok rep-delta)
    )
  )
)

;; --- Competency Management ---

;; Owner grants or updates a competency score for a member
;; score: 0-100
(define-public (set-competency
    (address principal)
    (domain  uint)
    (score   uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (valid-domain domain) ERR-INVALID-DOMAIN)
    (asserts! (<= score u100) ERR-INVALID-STAKE)
    (asserts! (is-some (map-get? members { address: address })) ERR-NOT-REGISTERED)
    (map-set competency-scores { address: address, domain: domain } { score: score })
    (ok true)
  )
)

;; --- Reputation Grant (owner only) ---

;; Reputation oracle: owner can award additional rep for off-chain contributions
(define-public (award-reputation (address principal) (amount uint))
  (let ((member (unwrap! (map-get? members { address: address }) ERR-NOT-REGISTERED)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (map-set members { address: address }
      (merge member {
        reputation:  (+ (get reputation member) amount),
        last-active: block-height
      })
    )
    (ok true)
  )
)

;; ============================================================
;; READ-ONLY FUNCTIONS
;; ============================================================

;; Get effective (decay-adjusted) reputation for an address
(define-read-only (get-effective-rep (address principal))
  (ok (effective-rep address))
)

;; Get full member record
(define-read-only (get-member (address principal))
  (ok (map-get? members { address: address }))
)

;; Get proposal details
(define-read-only (get-proposal (id uint))
  (ok (map-get? proposals { id: id }))
)

;; Get vote record for a member on a proposal
(define-read-only (get-vote (proposal-id uint) (voter principal))
  (ok (map-get? votes { proposal-id: proposal-id, voter: voter }))
)

;; Get competency score for member in a domain
(define-read-only (get-competency (address principal) (domain uint))
  (ok (map-get? competency-scores { address: address, domain: domain }))
)

;; Get total registered member count
(define-read-only (get-total-members)
  (ok (var-get total-members))
)

;; Get latest proposal ID
(define-read-only (get-latest-proposal-id)
  (ok (var-get proposal-nonce))
)
