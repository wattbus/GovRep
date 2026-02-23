;; GovRep - DAO Participation Metrics Contract
;; Tracks voting rates, proposal quality, and quadratic impact scoring
;; for DAO governance reputation on the Stacks blockchain

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)

(define-constant ERR-NOT-AUTHORIZED         (err u100))
(define-constant ERR-ALREADY-REGISTERED    (err u101))
(define-constant ERR-NOT-REGISTERED        (err u102))
(define-constant ERR-PROPOSAL-NOT-FOUND    (err u103))
(define-constant ERR-ALREADY-VOTED         (err u104))
(define-constant ERR-PROPOSAL-CLOSED       (err u105))
(define-constant ERR-PROPOSAL-STILL-OPEN   (err u106))
(define-constant ERR-INVALID-SCORE         (err u107))
(define-constant ERR-SELF-REVIEW           (err u108))
(define-constant ERR-ALREADY-REVIEWED      (err u109))
(define-constant ERR-INVALID-PARAM         (err u110))
(define-constant ERR-COOLDOWN-ACTIVE       (err u111))

;; Scoring weights (in basis points, 10000 = 100%)
(define-constant WEIGHT-VOTING-RATE        u4000)  ;; 40%
(define-constant WEIGHT-PROPOSAL-QUALITY   u3500)  ;; 35%
(define-constant WEIGHT-QUADRATIC-IMPACT   u2500)  ;; 25%

;; Proposal quality thresholds
(define-constant MIN-PEER-REVIEWS          u3)
(define-constant MAX-QUALITY-SCORE         u100)
(define-constant PROPOSAL-DURATION-BLOCKS  u1440)  ;; ~10 days at 10 min/block

;; Quadratic scoring cap (prevents whale dominance)
(define-constant MAX-QUADRATIC-VOTES       u10000)

;; Reputation decay - applied every ~30 days if inactive
(define-constant DECAY-PERIOD-BLOCKS       u4320)
(define-constant DECAY-RATE-BPS            u500)   ;; 5% decay per period

;; Cooldown between proposals per member (blocks)
(define-constant PROPOSAL-COOLDOWN-BLOCKS  u144)   ;; ~1 day

;; ============================================================
;; DATA MAPS & VARS
;; ============================================================

;; Global counters
(define-data-var total-members      uint u0)
(define-data-var total-proposals    uint u0)
(define-data-var total-votes-cast   uint u0)

;; Member registry
(define-map members
  { member: principal }
  {
    registered-at:        uint,   ;; block height
    display-name:         (string-ascii 64),
    active:               bool,
    last-activity-block:  uint,
    last-proposal-block:  uint
  }
)

;; Voting statistics per member
(define-map voting-stats
  { member: principal }
  {
    eligible-votes:   uint,  ;; proposals they were eligible to vote on
    votes-cast:       uint,  ;; actual votes cast
    votes-for:        uint,
    votes-against:    uint,
    votes-abstain:    uint
  }
)

;; Proposal registry
(define-map proposals
  { proposal-id: uint }
  {
    proposer:         principal,
    title:            (string-ascii 128),
    description:      (string-ascii 512),
    created-at:       uint,    ;; block height
    closes-at:        uint,    ;; block height
    finalized:        bool,
    votes-for:        uint,
    votes-against:    uint,
    votes-abstain:    uint,
    total-voters:     uint,
    quality-score:    uint,    ;; 0-100, set after peer review
    review-count:     uint,
    passed:           bool
  }
)

;; Track which members voted on which proposals
(define-map proposal-votes
  { proposal-id: uint, voter: principal }
  { vote: (string-ascii 8), weight: uint }  ;; "for" | "against" | "abstain"
)

;; Peer quality reviews of proposals
(define-map proposal-reviews
  { proposal-id: uint, reviewer: principal }
  { score: uint, feedback: (string-ascii 256) }
)

;; Quadratic voting credits per member (refreshed periodically)
(define-map voting-credits
  { member: principal }
  { credits: uint, last-refresh-block: uint }
)

;; Quadratic impact - cumulative square-root-weighted vote influence
(define-map quadratic-impact
  { member: principal }
  { total-impact: uint, proposals-influenced: uint }
)

;; Computed reputation scores (cached, must call update-reputation to refresh)
(define-map reputation-scores
  { member: principal }
  {
    voting-rate-score:      uint,  ;; 0-10000
    proposal-quality-score: uint,  ;; 0-10000
    quadratic-impact-score: uint,  ;; 0-10000
    composite-score:        uint,  ;; 0-10000
    last-updated:           uint   ;; block height
  }
)

;; Admin-designated oracles that can finalize proposals
(define-map oracles
  { oracle: principal }
  { active: bool }
)

;; ============================================================
;; PRIVATE HELPERS
;; ============================================================

;; Integer square root (Babylonian method approximation for Clarity)
(define-private (isqrt (n uint))
  (if (is-eq n u0)
    u0
    (let
      (
        (x0 (+ (/ n u2) u1))
        (x1 (/ (+ x0 (/ n x0)) u2))
        (x2 (/ (+ x1 (/ n x1)) u2))
        (x3 (/ (+ x2 (/ n x2)) u2))
        (x4 (/ (+ x3 (/ n x3)) u2))
        (x5 (/ (+ x4 (/ n x4)) u2))
        (x6 (/ (+ x5 (/ n x5)) u2))
        (x7 (/ (+ x6 (/ n x6)) u2))
      )
      (if (<= x7 x6) x7 x6)
    )
  )
)

;; Clamp a value to [0, max]
(define-private (clamp (val uint) (max-val uint))
  (if (> val max-val) max-val val)
)

;; Compute voting rate score (0-10000 basis points)
(define-private (compute-voting-rate-score (member principal))
  (match (map-get? voting-stats { member: member })
    stats
    (let ((eligible (get eligible-votes stats))
          (cast     (get votes-cast stats)))
      (if (is-eq eligible u0)
        u0
        (clamp (/ (* cast u10000) eligible) u10000)
      )
    )
    u0
  )
)

;; Compute quadratic impact score (0-10000)
(define-private (compute-quadratic-impact-score (member principal))
  (match (map-get? quadratic-impact { member: member })
    qi
    (let ((raw (clamp (get total-impact qi) MAX-QUADRATIC-VOTES)))
      ;; Scale raw impact to 0-10000
      (clamp (/ (* raw u10000) MAX-QUADRATIC-VOTES) u10000)
    )
    u0
  )
)

;; Weighted composite score
(define-private (compute-composite
    (vr-score uint) (pq-score uint) (qi-score uint))
  (let
    (
      (vr-contrib (/ (* vr-score WEIGHT-VOTING-RATE)      u10000))
      (pq-contrib (/ (* pq-score WEIGHT-PROPOSAL-QUALITY) u10000))
      (qi-contrib (/ (* qi-score WEIGHT-QUADRATIC-IMPACT) u10000))
    )
    (clamp (+ vr-contrib pq-contrib qi-contrib) u10000)
  )
)

;; Check if caller is a registered active member
(define-private (is-active-member (who principal))
  (match (map-get? members { member: who })
    m (get active m)
    false
  )
)

;; Check if caller is the contract owner or an active oracle
(define-private (is-authorized-admin (who principal))
  (or
    (is-eq who CONTRACT-OWNER)
    (match (map-get? oracles { oracle: who })
      o (get active o)
      false
    )
  )
)

;; Update vote tallies and quadratic impact for a voter
(define-private (record-vote-internal
    (proposal-id uint)
    (voter principal)
    (vote-type (string-ascii 8))
    (credit-weight uint))
  (let
    (
      (stats (default-to
        { eligible-votes: u0, votes-cast: u0, votes-for: u0,
          votes-against: u0, votes-abstain: u0 }
        (map-get? voting-stats { member: voter })))
      (new-cast    (+ (get votes-cast stats) u1))
      (new-for     (if (is-eq vote-type "for")
                     (+ (get votes-for stats) u1) (get votes-for stats)))
      (new-against (if (is-eq vote-type "against")
                     (+ (get votes-against stats) u1) (get votes-against stats)))
      (new-abstain (if (is-eq vote-type "abstain")
                     (+ (get votes-abstain stats) u1) (get votes-abstain stats)))
    )
    (map-set voting-stats { member: voter }
      (merge stats {
        votes-cast:    new-cast,
        votes-for:     new-for,
        votes-against: new-against,
        votes-abstain: new-abstain
      })
    )
    ;; Add quadratic impact: influence = sqrt(credits-spent)
    (let
      (
        (qi (default-to
          { total-impact: u0, proposals-influenced: u0 }
          (map-get? quadratic-impact { member: voter })))
        (sqrt-weight (isqrt credit-weight))
      )
      (map-set quadratic-impact { member: voter }
        {
          total-impact:         (+ (get total-impact qi) sqrt-weight),
          proposals-influenced: (+ (get proposals-influenced qi) u1)
        }
      )
    )
    true
  )
)

;; ============================================================
;; MEMBER MANAGEMENT
;; ============================================================

(define-public (register-member (display-name (string-ascii 64)))
  (let ((caller tx-sender))
    (asserts! (is-none (map-get? members { member: caller })) ERR-ALREADY-REGISTERED)
    (asserts! (> (len display-name) u0) ERR-INVALID-PARAM)
    (map-set members { member: caller }
      {
        registered-at:       stacks-block-height,
        display-name:        display-name,
        active:              true,
        last-activity-block: stacks-block-height,
        last-proposal-block: u0
      }
    )
    (map-set voting-stats { member: caller }
      { eligible-votes: u0, votes-cast: u0, votes-for: u0,
        votes-against: u0, votes-abstain: u0 }
    )
    (map-set voting-credits { member: caller }
      { credits: u100, last-refresh-block: stacks-block-height }
    )
    (map-set quadratic-impact { member: caller }
      { total-impact: u0, proposals-influenced: u0 }
    )
    (map-set reputation-scores { member: caller }
      { voting-rate-score: u0, proposal-quality-score: u0,
        quadratic-impact-score: u0, composite-score: u0,
        last-updated: stacks-block-height }
    )
    (var-set total-members (+ (var-get total-members) u1))
    (ok true)
  )
)

(define-public (deactivate-member (target principal))
  (let ((caller tx-sender))
    (asserts! (or (is-eq caller CONTRACT-OWNER) (is-eq caller target)) ERR-NOT-AUTHORIZED)
    (match (map-get? members { member: target })
      m
      (begin
        (map-set members { member: target } (merge m { active: false }))
        (ok true)
      )
      ERR-NOT-REGISTERED
    )
  )
)

(define-public (reactivate-member (target principal))
  (begin
    (asserts! (is-authorized-admin tx-sender) ERR-NOT-AUTHORIZED)
    (match (map-get? members { member: target })
      m
      (begin
        (map-set members { member: target } (merge m { active: true }))
        (ok true)
      )
      ERR-NOT-REGISTERED
    )
  )
)

;; Refresh voting credits - callable once per DECAY-PERIOD-BLOCKS
(define-public (refresh-voting-credits (target principal))
  (begin
    (asserts! (is-active-member target) ERR-NOT-REGISTERED)
    (let
      (
        (creds (default-to
          { credits: u100, last-refresh-block: u0 }
          (map-get? voting-credits { member: target })))
        (blocks-since (- stacks-block-height (get last-refresh-block creds)))
      )
      (asserts! (>= blocks-since DECAY-PERIOD-BLOCKS) ERR-COOLDOWN-ACTIVE)
      (map-set voting-credits { member: target }
        { credits: u100, last-refresh-block: stacks-block-height }
      )
      (ok true)
    )
  )
)

;; ============================================================
;; ORACLE MANAGEMENT
;; ============================================================

(define-public (add-oracle (oracle principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (map-set oracles { oracle: oracle } { active: true })
    (ok true)
  )
)

(define-public (remove-oracle (oracle principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (map-set oracles { oracle: oracle } { active: false })
    (ok true)
  )
)

;; ============================================================
;; PROPOSAL LIFECYCLE
;; ============================================================

(define-public (create-proposal
    (title (string-ascii 128))
    (description (string-ascii 512)))
  (let
    (
      (caller      tx-sender)
      (proposal-id (+ (var-get total-proposals) u1))
    )
    (asserts! (is-active-member caller) ERR-NOT-REGISTERED)
    (asserts! (> (len title) u0) ERR-INVALID-PARAM)
    (let
      (
        (m (unwrap! (map-get? members { member: caller }) ERR-NOT-REGISTERED))
        (last-prop-block (get last-proposal-block m))
      )
      ;; Enforce per-member proposal cooldown
      (asserts!
        (or
          (is-eq last-prop-block u0)
          (>= stacks-block-height (+ last-prop-block PROPOSAL-COOLDOWN-BLOCKS))
        )
        ERR-COOLDOWN-ACTIVE
      )
      (map-set proposals { proposal-id: proposal-id }
        {
          proposer:      caller,
          title:         title,
          description:   description,
          created-at:    stacks-block-height,
          closes-at:     (+ stacks-block-height PROPOSAL-DURATION-BLOCKS),
          finalized:     false,
          votes-for:     u0,
          votes-against: u0,
          votes-abstain: u0,
          total-voters:  u0,
          quality-score: u0,
          review-count:  u0,
          passed:        false
        }
      )
      (map-set members { member: caller }
        (merge m {
          last-proposal-block: stacks-block-height,
          last-activity-block: stacks-block-height
        })
      )
      (var-set total-proposals proposal-id)
      (ok proposal-id)
    )
  )
)

;; Cast a quadratic vote. credit-spend determines influence: weight = sqrt(credit-spend)
(define-public (cast-vote
    (proposal-id uint)
    (vote-type   (string-ascii 8))
    (credit-spend uint))
  (let
    (
      (caller tx-sender)
      (p (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR-PROPOSAL-NOT-FOUND))
      (creds (unwrap! (map-get? voting-credits { member: caller }) ERR-NOT-REGISTERED))
    )
    (asserts! (is-active-member caller) ERR-NOT-REGISTERED)
    (asserts! (not (get finalized p)) ERR-PROPOSAL-CLOSED)
    (asserts! (< stacks-block-height (get closes-at p)) ERR-PROPOSAL-CLOSED)
    (asserts!
      (or (is-eq vote-type "for") (is-eq vote-type "against") (is-eq vote-type "abstain"))
      ERR-INVALID-PARAM
    )
    (asserts! (> credit-spend u0) ERR-INVALID-PARAM)
    (asserts! (<= credit-spend (get credits creds)) ERR-INVALID-PARAM)
    (asserts!
      (is-none (map-get? proposal-votes { proposal-id: proposal-id, voter: caller }))
      ERR-ALREADY-VOTED
    )

    ;; Deduct credits spent
    (map-set voting-credits { member: caller }
      (merge creds { credits: (- (get credits creds) credit-spend) })
    )

    ;; Store the vote
    (map-set proposal-votes { proposal-id: proposal-id, voter: caller }
      { vote: vote-type, weight: credit-spend }
    )

    ;; Update proposal tallies using sqrt-weighted influence
    (let
      (
        (sqrt-w      (isqrt credit-spend))
        (new-for     (if (is-eq vote-type "for")
                       (+ (get votes-for p) sqrt-w) (get votes-for p)))
        (new-against (if (is-eq vote-type "against")
                       (+ (get votes-against p) sqrt-w) (get votes-against p)))
        (new-abstain (if (is-eq vote-type "abstain")
                       (+ (get votes-abstain p) sqrt-w) (get votes-abstain p)))
      )
      (map-set proposals { proposal-id: proposal-id }
        (merge p {
          votes-for:     new-for,
          votes-against: new-against,
          votes-abstain: new-abstain,
          total-voters:  (+ (get total-voters p) u1)
        })
      )
    )

    ;; Record member stats and quadratic impact
    (record-vote-internal proposal-id caller vote-type credit-spend)

    ;; Count this as an eligible vote for the voter
    (let
      (
        (stats (default-to
          { eligible-votes: u0, votes-cast: u0, votes-for: u0,
            votes-against: u0, votes-abstain: u0 }
          (map-get? voting-stats { member: caller })))
      )
      (map-set voting-stats { member: caller }
        (merge stats { eligible-votes: (+ (get eligible-votes stats) u1) })
      )
    )

    ;; Refresh last-activity
    (match (map-get? members { member: caller })
      m (map-set members { member: caller } (merge m { last-activity-block: stacks-block-height }))
      false
    )

    (var-set total-votes-cast (+ (var-get total-votes-cast) u1))
    (ok true)
  )
)

;; Finalize a proposal after it closes - admin or oracle only
(define-public (finalize-proposal (proposal-id uint))
  (let
    (
      (caller tx-sender)
      (p (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR-PROPOSAL-NOT-FOUND))
    )
    (asserts! (is-authorized-admin caller) ERR-NOT-AUTHORIZED)
    (asserts! (not (get finalized p)) ERR-PROPOSAL-CLOSED)
    (asserts! (>= stacks-block-height (get closes-at p)) ERR-PROPOSAL-STILL-OPEN)

    (let ((passed (> (get votes-for p) (get votes-against p))))
      (map-set proposals { proposal-id: proposal-id }
        (merge p { finalized: true, passed: passed })
      )
      ;; Reward the proposer with bonus eligible-vote credit when proposal passes
      (if passed
        (match (map-get? voting-stats { member: (get proposer p) })
          ps (map-set voting-stats { member: (get proposer p) }
               (merge ps { eligible-votes: (+ (get eligible-votes ps) u5) }))
          false
        )
        false
      )
      (ok passed)
    )
  )
)

;; ============================================================
;; PEER REVIEW / PROPOSAL QUALITY
;; ============================================================

;; Submit a quality review (0-100) for a finalized proposal
(define-public (review-proposal
    (proposal-id uint)
    (score       uint)
    (feedback    (string-ascii 256)))
  (let
    (
      (caller tx-sender)
      (p (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR-PROPOSAL-NOT-FOUND))
    )
    (asserts! (is-active-member caller) ERR-NOT-REGISTERED)
    (asserts! (get finalized p) ERR-PROPOSAL-STILL-OPEN)
    (asserts! (not (is-eq caller (get proposer p))) ERR-SELF-REVIEW)
    (asserts! (<= score MAX-QUALITY-SCORE) ERR-INVALID-SCORE)
    (asserts!
      (is-none (map-get? proposal-reviews { proposal-id: proposal-id, reviewer: caller }))
      ERR-ALREADY-REVIEWED
    )

    (map-set proposal-reviews { proposal-id: proposal-id, reviewer: caller }
      { score: score, feedback: feedback }
    )

    ;; Update the running average quality score on the proposal
    (let
      (
        (old-count (get review-count p))
        (old-score (get quality-score p))
        (new-count (+ old-count u1))
        (new-score (/ (+ (* old-score old-count) score) new-count))
      )
      (map-set proposals { proposal-id: proposal-id }
        (merge p { quality-score: new-score, review-count: new-count })
      )
    )

    ;; Update reviewer last activity
    (match (map-get? members { member: caller })
      m (map-set members { member: caller } (merge m { last-activity-block: stacks-block-height }))
      false
    )
    (ok true)
  )
)

;; ============================================================
;; REPUTATION COMPUTATION
;; ============================================================

;; Recompute and cache the full reputation score for any member
(define-public (update-reputation (target principal))
  (begin
    (asserts! (is-some (map-get? members { member: target })) ERR-NOT-REGISTERED)
    (let
      (
        (vr-score (compute-voting-rate-score target))
        (qi-score (compute-quadratic-impact-score target))
        ;; Retrieve the cached proposal-quality score (updated via apply-proposal-quality-to-reputation)
        (pq-score
          (match (map-get? reputation-scores { member: target })
            existing (get proposal-quality-score existing)
            u0
          )
        )
        (composite (compute-composite vr-score pq-score qi-score))
      )
      (map-set reputation-scores { member: target }
        {
          voting-rate-score:      vr-score,
          proposal-quality-score: pq-score,
          quadratic-impact-score: qi-score,
          composite-score:        composite,
          last-updated:           stacks-block-height
        }
      )
      (ok composite)
    )
  )
)

;; Feed a finalized, sufficiently-reviewed proposal's quality into the proposer's reputation
(define-public (apply-proposal-quality-to-reputation (proposal-id uint))
  (let
    (
      (p (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR-PROPOSAL-NOT-FOUND))
    )
    (asserts! (get finalized p) ERR-PROPOSAL-STILL-OPEN)
    (asserts! (>= (get review-count p) MIN-PEER-REVIEWS) ERR-INVALID-PARAM)

    (let
      (
        (proposer (get proposer p))
        ;; Scale 0-100 quality to 0-10000 basis points
        (q-bps    (* (get quality-score p) u100))
        (existing (default-to
          { voting-rate-score: u0, proposal-quality-score: u0,
            quadratic-impact-score: u0, composite-score: u0, last-updated: u0 }
          (map-get? reputation-scores { member: proposer })))
        ;; Running average between the existing pq-score and the new score
        (old-pq   (get proposal-quality-score existing))
        (new-pq   (/ (+ old-pq q-bps) u2))
        (vr-score (get voting-rate-score existing))
        (qi-score (get quadratic-impact-score existing))
        (composite (compute-composite vr-score new-pq qi-score))
      )
      (map-set reputation-scores { member: proposer }
        (merge existing {
          proposal-quality-score: new-pq,
          composite-score:        composite,
          last-updated:           stacks-block-height
        })
      )
      (ok new-pq)
    )
  )
)

;; Apply inactivity-based decay to a member's composite reputation score
(define-public (apply-decay (target principal))
  (let
    (
      (m   (unwrap! (map-get? members { member: target }) ERR-NOT-REGISTERED))
      (rep (unwrap! (map-get? reputation-scores { member: target }) ERR-NOT-REGISTERED))
      (blocks-inactive (- stacks-block-height (get last-activity-block m)))
    )
    (asserts! (>= blocks-inactive DECAY-PERIOD-BLOCKS) ERR-COOLDOWN-ACTIVE)

    (let
      (
        (periods      (/ blocks-inactive DECAY-PERIOD-BLOCKS))
        (old-comp     (get composite-score rep))
        ;; Decay = composite * (periods * decay-rate)
        (decay-amount (/ (* old-comp (* periods DECAY-RATE-BPS)) u10000))
        (new-comp     (if (> decay-amount old-comp) u0 (- old-comp decay-amount)))
      )
      (map-set reputation-scores { member: target }
        (merge rep {
          composite-score: new-comp,
          last-updated:    stacks-block-height
        })
      )
      (ok new-comp)
    )
  )
)

;; ============================================================
;; READ-ONLY QUERIES
;; ============================================================

(define-read-only (get-member (who principal))
  (map-get? members { member: who })
)

(define-read-only (get-voting-stats (who principal))
  (map-get? voting-stats { member: who })
)

(define-read-only (get-reputation (who principal))
  (map-get? reputation-scores { member: who })
)

(define-read-only (get-quadratic-impact (who principal))
  (map-get? quadratic-impact { member: who })
)

(define-read-only (get-voting-credits (who principal))
  (map-get? voting-credits { member: who })
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

(define-read-only (get-proposal-vote (proposal-id uint) (voter principal))
  (map-get? proposal-votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-proposal-review (proposal-id uint) (reviewer principal))
  (map-get? proposal-reviews { proposal-id: proposal-id, reviewer: reviewer })
)

(define-read-only (get-totals)
  {
    total-members:    (var-get total-members),
    total-proposals:  (var-get total-proposals),
    total-votes-cast: (var-get total-votes-cast)
  }
)

;; Returns voting rate as basis points (0-10000)
(define-read-only (get-voting-rate (who principal))
  (match (map-get? voting-stats { member: who })
    stats
    (let ((eligible (get eligible-votes stats))
          (cast     (get votes-cast stats)))
      (if (is-eq eligible u0)
        u0
        (/ (* cast u10000) eligible)
      )
    )
    u0
  )
)

(define-read-only (get-composite-score (who principal))
  (match (map-get? reputation-scores { member: who })
    rep (get composite-score rep)
    u0
  )
)

(define-read-only (is-proposal-open (proposal-id uint))
  (match (map-get? proposals { proposal-id: proposal-id })
    p (and (not (get finalized p)) (< stacks-block-height (get closes-at p)))
    false
  )
)

(define-read-only (get-proposal-result (proposal-id uint))
  (match (map-get? proposals { proposal-id: proposal-id })
    p
    (if (get finalized p)
      (ok (get passed p))
      ERR-PROPOSAL-STILL-OPEN
    )
    ERR-PROPOSAL-NOT-FOUND
  )
)

;; Leaderboard-ready breakdown for a member
(define-read-only (leaderboard-score (who principal))
  (match (map-get? reputation-scores { member: who })
    rep
    (some {
      composite:        (get composite-score rep),
      voting-rate:      (get voting-rate-score rep),
      proposal-quality: (get proposal-quality-score rep),
      quadratic-impact: (get quadratic-impact-score rep),
      last-updated:     (get last-updated rep)
    })
    none
  )
)

;; Check if a member has voted on a specific proposal
(define-read-only (has-voted (proposal-id uint) (voter principal))
  (is-some (map-get? proposal-votes { proposal-id: proposal-id, voter: voter }))
)

;; Returns true if the target is a registered, active member
(define-read-only (is-member (who principal))
  (is-active-member who)
)

;; Returns true if the oracle is active
(define-read-only (is-oracle (who principal))
  (match (map-get? oracles { oracle: who })
    o (get active o)
    false
  )
)
