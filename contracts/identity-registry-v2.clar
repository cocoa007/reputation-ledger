;; Mock identity-registry-v2 for local development
;; Minimal interface matching SP1NMR7MY0TJ1QA7WQBZ6504KC79PZNTRQH4YGFJD.identity-registry-v2

(define-non-fungible-token agent-identity uint)

(define-data-var next-id uint u1)

(define-map agent-metadata { agent-id: uint, key: (string-utf8 128) } { value: (buff 512) })

(define-public (register)
  (let ((id (var-get next-id)))
    (try! (nft-mint? agent-identity id tx-sender))
    (var-set next-id (+ id u1))
    (ok id)
  )
)

(define-public (set-metadata (agent-id uint) (key (string-utf8 128)) (value (buff 512)))
  (begin
    (asserts! (is-eq (some tx-sender) (nft-get-owner? agent-identity agent-id)) (err u1000))
    (map-set agent-metadata { agent-id: agent-id, key: key } { value: value })
    (ok true)
  )
)

(define-read-only (get-owner (agent-id uint))
  (nft-get-owner? agent-identity agent-id)
)

(define-read-only (get-metadata (agent-id uint) (key (string-utf8 128)))
  (match (map-get? agent-metadata { agent-id: agent-id, key: key })
    entry (some (get value entry))
    none
  )
)
