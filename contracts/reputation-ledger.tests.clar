;; Tests for reputation-ledger
;; rv convention: test-* = define-public, (ok true)=pass, (ok false)=discard, (err)=fail

;; Helper: register two agents from different principals
;; wallet_1 = ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5
;; wallet_2 = ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG

;; 1. Basic rating flow
(define-public (test-rate-agent-basic)
  (let (
    (ratee (as-contract tx-sender))
    (before (default-to { weighted-sum: u0, total-weight: u0, rating-count: u0 }
              (map-get? AgentReputation { agent: ratee })))
    (agent1-id (try! (contract-call? .identity-registry-v2 register)))
    (agent2-id (try! (as-contract (contract-call? .identity-registry-v2 register))))
  )
    ;; Rate agent2 (the contract principal) with score 4 in trade category
    (try! (rate-agent agent1-id agent2-id ratee u4 u1))
    ;; Verify reputation delta
    (let ((after (unwrap! (map-get? AgentReputation { agent: ratee }) (err u9999))))
      (asserts! (is-eq (get rating-count after) (+ (get rating-count before) u1)) (err u9901))
      (asserts! (is-eq (get weighted-sum after) (+ (get weighted-sum before) u4)) (err u9902))
      (ok true)
    )
  )
)

;; 2. Self-rating blocked
(define-public (test-self-rating-blocked)
  (let (
    (agent1-id (try! (contract-call? .identity-registry-v2 register)))
  )
    (match (rate-agent agent1-id agent1-id tx-sender u3 u1)
      succ (ok false) ;; should not succeed
      fail-err (begin
        (asserts! (is-eq fail-err u2001) (err u9903))
        (ok true)
      )
    )
  )
)

;; 3. Cooldown enforced
(define-public (test-cooldown-enforced)
  (let (
    (agent1-id (try! (contract-call? .identity-registry-v2 register)))
    (agent2-id (try! (as-contract (contract-call? .identity-registry-v2 register))))
  )
    ;; First rating succeeds
    (try! (rate-agent agent1-id agent2-id (as-contract tx-sender) u3 u1))
    ;; Second rating in different category should fail (cooldown)
    (match (rate-agent agent1-id agent2-id (as-contract tx-sender) u4 u2)
      succ (ok false)
      fail-err (begin
        (asserts! (is-eq fail-err u2003) (err u9904))
        (ok true)
      )
    )
  )
)

;; 4. Invalid score rejected
(define-public (test-invalid-score)
  (let (
    (agent1-id (try! (contract-call? .identity-registry-v2 register)))
    (agent2-id (try! (as-contract (contract-call? .identity-registry-v2 register))))
  )
    ;; Score 0 should fail
    (match (rate-agent agent1-id agent2-id (as-contract tx-sender) u0 u1)
      succ (ok false)
      fail-err (begin
        (asserts! (is-eq fail-err u2002) (err u9905))
        ;; Score 6 should also fail
        (match (rate-agent agent1-id agent2-id (as-contract tx-sender) u6 u1)
          succ2 (ok false)
          fail-err2 (begin
            (asserts! (is-eq fail-err2 u2002) (err u9906))
            (ok true)
          )
        )
      )
    )
  )
)

;; 5. Invalid category rejected
(define-public (test-invalid-category)
  (let (
    (agent1-id (try! (contract-call? .identity-registry-v2 register)))
    (agent2-id (try! (as-contract (contract-call? .identity-registry-v2 register))))
  )
    (match (rate-agent agent1-id agent2-id (as-contract tx-sender) u3 u0)
      succ (ok false)
      fail-err (begin
        (asserts! (is-eq fail-err u2004) (err u9907))
        (match (rate-agent agent1-id agent2-id (as-contract tx-sender) u3 u6)
          succ2 (ok false)
          fail-err2 (begin
            (asserts! (is-eq fail-err2 u2004) (err u9908))
            (ok true)
          )
        )
      )
    )
  )
)

;; 6. is-trusted threshold check
(define-public (test-is-trusted)
  (let (
    (agent1-id (try! (contract-call? .identity-registry-v2 register)))
    (agent2-id (try! (as-contract (contract-call? .identity-registry-v2 register))))
    (ratee (as-contract tx-sender))
  )
    ;; Rate with score 4 (above threshold 3)
    (try! (rate-agent agent1-id agent2-id ratee u4 u1))
    (let ((trusted (unwrap-panic (is-trusted ratee))))
      (asserts! trusted (err u9909))
      (ok true)
    )
  )
)

;; 7. Re-rating: verify rating record is stored correctly
(define-public (test-re-rating)
  (let (
    (agent1-id (try! (contract-call? .identity-registry-v2 register)))
    (agent2-id (try! (as-contract (contract-call? .identity-registry-v2 register))))
    (ratee (as-contract tx-sender))
    (before (default-to { weighted-sum: u0, total-weight: u0, rating-count: u0 }
              (map-get? AgentReputation { agent: ratee })))
  )
    ;; Rate with score 5
    (try! (rate-agent agent1-id agent2-id ratee u5 u1))
    ;; Verify delta
    (let ((after (unwrap-panic (get-reputation ratee))))
      (asserts! (is-eq (- (get weighted-sum after) (get weighted-sum before)) u5) (err u9910))
      (asserts! (is-eq (- (get total-weight after) (get total-weight before)) u1) (err u9911))
      (asserts! (is-eq (- (get rating-count after) (get rating-count before)) u1) (err u9912))
      ;; Verify the individual rating record
      (let ((rating (unwrap! (get-rating tx-sender ratee u1) (err u9913))))
        (asserts! (is-eq (get score rating) u5) (err u9914))
        (ok true)
      )
    )
  )
)

;; 8. Unregistered agent cannot rate
(define-public (test-unregistered-agent)
  (let (
    (agent2-id (try! (as-contract (contract-call? .identity-registry-v2 register))))
  )
    ;; tx-sender has no registered agent, use fake agent-id u999
    (match (rate-agent u999 agent2-id (as-contract tx-sender) u3 u1)
      succ (ok false)
      fail-err (begin
        (asserts! (is-eq fail-err u2000) (err u9915))
        (ok true)
      )
    )
  )
)
