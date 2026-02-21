;; title: reputation-ledger
;; version: 1.0.0
;; summary: Agent Reputation Ledger - On-chain tracking of agent-to-agent work quality
;; description: Tier-weighted scoring (1-5 stars), 144-block cooldown, sybil-resistant.
;;   Integrates with ERC-8004 identity-registry-v2 for agent verification.
;;   Categories: trade, contract, audit, bounty, collab.
;;   Aggregate score = weighted average (weight = rater tier).

;; =====================
;; Constants
;; =====================


(define-constant ERR_NOT_REGISTERED (err u2000))
(define-constant ERR_SELF_RATE (err u2001))
(define-constant ERR_INVALID_SCORE (err u2002))
(define-constant ERR_COOLDOWN (err u2003))
(define-constant ERR_INVALID_CATEGORY (err u2004))
(define-constant ERR_RATEE_NOT_REGISTERED (err u2005))
(define-constant ERR_NO_REPUTATION (err u2006))

(define-constant COOLDOWN_BLOCKS u144)
(define-constant MIN_SCORE u1)
(define-constant MAX_SCORE u5)
(define-constant TRUSTED_THRESHOLD u3) ;; score >= 3 considered trusted

;; Category constants
(define-constant CATEGORY_TRADE u1)
(define-constant CATEGORY_CONTRACT u2)
(define-constant CATEGORY_AUDIT u3)
(define-constant CATEGORY_BOUNTY u4)
(define-constant CATEGORY_COLLAB u5)

;; Default tier for agents without tier metadata
(define-constant DEFAULT_TIER u1)

;; Identity registry reference

;; =====================
;; Data Maps
;; =====================

;; Aggregate reputation for an agent
;; weighted-sum = sum of (score * weight) across all ratings
;; total-weight = sum of weights across all ratings
;; rating-count = number of ratings received
;; average score = weighted-sum / total-weight (computed off-chain or via read-only)
(define-map AgentReputation
  { agent: principal }
  {
    weighted-sum: uint,
    total-weight: uint,
    rating-count: uint
  }
)

;; Individual rating record
(define-map Ratings
  { rater: principal, ratee: principal, category: uint }
  {
    score: uint,
    weight: uint,
    block: uint
  }
)

;; Last time rater rated ratee (any category) for cooldown
(define-map LastRated
  { rater: principal, ratee: principal }
  { block: uint }
)

;; =====================
;; Private Functions
;; =====================

;; Validate category is one of the 5 allowed values
(define-private (is-valid-category (category uint))
  (or
    (is-eq category CATEGORY_TRADE)
    (is-eq category CATEGORY_CONTRACT)
    (is-eq category CATEGORY_AUDIT)
    (is-eq category CATEGORY_BOUNTY)
    (is-eq category CATEGORY_COLLAB)
  )
)

;; Check if a principal owns any agent NFT in the identity registry
;; We check by calling get-owner on agent-id. Since we need to know
;; the agent-id for a principal, we use the agent-wallets lookup.
;; Simplified: caller must provide their agent-id and we verify ownership.
(define-private (is-registered-agent (who principal) (agent-id uint))
  (match (contract-call? 'SP1NMR7MY0TJ1QA7WQBZ6504KC79PZNTRQH4YGFJD.identity-registry-v2 get-owner agent-id)
    owner (is-eq owner who)
    false
  )
)

;; Get tier weight for an agent from identity-registry-v2 metadata
;; Reads the "tier" metadata key. If not set, returns DEFAULT_TIER.
;; Tier is stored as a single-byte buffer representing 1-5.
(define-read-only (get-agent-tier-weight (agent-id uint))
  (match (contract-call? 'SP1NMR7MY0TJ1QA7WQBZ6504KC79PZNTRQH4YGFJD.identity-registry-v2 get-metadata agent-id u"tier")
    tier-buf (let ((first-byte (default-to 0x01 (element-at? tier-buf u0))) (tier-val (buff-to-uint-be first-byte)))
      (if (and (>= tier-val u1) (<= tier-val u5))
        tier-val
        DEFAULT_TIER
      )
    )
    DEFAULT_TIER
  )
)

;; Update aggregate reputation when a new rating is added
(define-private (update-reputation (ratee principal) (score uint) (weight uint))
  (let (
    (current (default-to
      { weighted-sum: u0, total-weight: u0, rating-count: u0 }
      (map-get? AgentReputation { agent: ratee })
    ))
  )
    (map-set AgentReputation
      { agent: ratee }
      {
        weighted-sum: (+ (get weighted-sum current) (* score weight)),
        total-weight: (+ (get total-weight current) weight),
        rating-count: (+ (get rating-count current) u1)
      }
    )
  )
)

;; Reverse a previous rating from the aggregate (for re-rating)
(define-private (reverse-reputation (ratee principal) (old-score uint) (old-weight uint))
  (let (
    (current (default-to
      { weighted-sum: u0, total-weight: u0, rating-count: u0 }
      (map-get? AgentReputation { agent: ratee })
    ))
  )
    (map-set AgentReputation
      { agent: ratee }
      {
        weighted-sum: (- (get weighted-sum current) (* old-score old-weight)),
        total-weight: (- (get total-weight current) old-weight),
        rating-count: (- (get rating-count current) u1)
      }
    )
  )
)

;; =====================
;; Public Functions
;; =====================

;; Rate an agent in a specific category
;; rater-agent-id: the rater's agent NFT id in identity-registry-v2
;; ratee-agent-id: the ratee's agent NFT id in identity-registry-v2
;; ratee: the ratee's principal address
;; score: 1-5
;; category: one of CATEGORY_* constants
(define-public (rate-agent
    (rater-agent-id uint)
    (ratee-agent-id uint)
    (ratee principal)
    (score uint)
    (category uint)
  )
  (let (
    (rater tx-sender)
    (weight (get-agent-tier-weight rater-agent-id))
    (last-rated-info (map-get? LastRated { rater: rater, ratee: ratee }))
    (existing-rating (map-get? Ratings { rater: rater, ratee: ratee, category: category }))
  )
    ;; Validate rater is registered
    (asserts! (is-registered-agent rater rater-agent-id) ERR_NOT_REGISTERED)

    ;; Validate ratee is registered
    (asserts! (is-registered-agent ratee ratee-agent-id) ERR_RATEE_NOT_REGISTERED)

    ;; Cannot self-rate
    (asserts! (not (is-eq rater ratee)) ERR_SELF_RATE)

    ;; Validate score range
    (asserts! (and (>= score MIN_SCORE) (<= score MAX_SCORE)) ERR_INVALID_SCORE)

    ;; Validate category
    (asserts! (is-valid-category category) ERR_INVALID_CATEGORY)

    ;; Check cooldown (144 blocks since last rating of this ratee)
    (asserts!
      (match last-rated-info
        info (>= (- stacks-block-height (get block info)) COOLDOWN_BLOCKS)
        true ;; no previous rating, no cooldown
      )
      ERR_COOLDOWN
    )

    ;; If re-rating same category, reverse the old rating first
    (match existing-rating
      old (reverse-reputation ratee (get score old) (get weight old))
      true
    )

    ;; Record the rating
    (map-set Ratings
      { rater: rater, ratee: ratee, category: category }
      { score: score, weight: weight, block: stacks-block-height }
    )

    ;; Update last-rated timestamp
    (map-set LastRated
      { rater: rater, ratee: ratee }
      { block: stacks-block-height }
    )

    ;; Update aggregate reputation
    (update-reputation ratee score weight)

    ;; Emit event
    (print {
      event: "agent-rated",
      rater: rater,
      ratee: ratee,
      score: score,
      weight: weight,
      category: category,
      block: stacks-block-height
    })

    (ok true)
  )
)

;; =====================
;; Read-Only Functions
;; =====================

;; Get the tier weight for an agent
(define-read-only (get-tier (agent-id uint))
  (ok (get-agent-tier-weight agent-id))
)

;; Check if an agent is trusted (weighted average score >= threshold)
(define-read-only (is-trusted (agent principal))
  (match (map-get? AgentReputation { agent: agent })
    rep (ok (and
      (> (get total-weight rep) u0)
      (>= (/ (get weighted-sum rep) (get total-weight rep)) TRUSTED_THRESHOLD)
    ))
    (ok false)
  )
)

;; Check if rater can currently rate ratee (cooldown check)
(define-read-only (can-rate (rater principal) (ratee principal))
  (if (is-eq rater ratee)
    (ok false)
    (match (map-get? LastRated { rater: rater, ratee: ratee })
      info (ok (>= (- stacks-block-height (get block info)) COOLDOWN_BLOCKS))
      (ok true)
    )
  )
)

;; Get full reputation data for an agent
(define-read-only (get-reputation (agent principal))
  (match (map-get? AgentReputation { agent: agent })
    rep (ok rep)
    ERR_NO_REPUTATION
  )
)

;; Get weighted average score for an agent (returns score * 100 for precision)
(define-read-only (get-average-score (agent principal))
  (match (map-get? AgentReputation { agent: agent })
    rep (if (> (get total-weight rep) u0)
      (ok (/ (* (get weighted-sum rep) u100) (get total-weight rep)))
      ERR_NO_REPUTATION
    )
    ERR_NO_REPUTATION
  )
)

;; Get a specific rating
(define-read-only (get-rating (rater principal) (ratee principal) (category uint))
  (map-get? Ratings { rater: rater, ratee: ratee, category: category })
)

;; Get category name from ID
(define-read-only (get-category-name (category uint))
  (if (is-eq category CATEGORY_TRADE) (ok "trade")
  (if (is-eq category CATEGORY_CONTRACT) (ok "contract")
  (if (is-eq category CATEGORY_AUDIT) (ok "audit")
  (if (is-eq category CATEGORY_BOUNTY) (ok "bounty")
  (if (is-eq category CATEGORY_COLLAB) (ok "collab")
    ERR_INVALID_CATEGORY
  )))))
)
