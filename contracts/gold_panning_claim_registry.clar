;; title: gold_panning_claim_registry
;; version: 1.0.0
;; summary: Smart contract for Gold Panning Claim Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-CLAIM-EXISTS u409)
(define-constant ERR-INVALID-LOCATION u400)
(define-constant ERR-EXPIRED u410)

(define-data-var total-claims uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map claims
  { claim-id: uint }
  {
    owner: principal,
    location: (string-ascii 100),
    area-sqft: uint,
    gold-amount-oz: uint,
    created-at: uint,
    expires-at: uint,
    active: bool
  }
)

(define-map claim-counter
  { owner: principal }
  { count: uint }
)

(define-map location-index
  { location: (string-ascii 100) }
  { claim-id: uint }
)

(define-read-only (get-total-claims)
  (ok (var-get total-claims))
)

(define-read-only (get-claim (claim-id uint))
  (let ((claim (map-get? claims { claim-id: claim-id })))
    (match claim
      claim-data (ok claim-data)
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-owner-claims-count (owner principal))
  (let ((data (map-get? claim-counter { owner: owner })))
    (match data
      counter-data (ok (get count counter-data))
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (register-claim (location (string-ascii 100)) (area-sqft uint) (gold-amount-oz uint))
  (let (
    (claim-id (+ (var-get total-claims) u1))
    (expires-at (+ burn-block-height u52560))
  )
    (if (is-eq (len location) u0)
      (err ERR-INVALID-LOCATION)
      (if (is-some (map-get? location-index { location: location }))
        (err ERR-CLAIM-EXISTS)
        (begin
          (map-set claims
            { claim-id: claim-id }
            {
              owner: tx-sender,
              location: location,
              area-sqft: area-sqft,
              gold-amount-oz: gold-amount-oz,
              created-at: burn-block-height,
              expires-at: expires-at,
              active: true
            }
          )
          (map-set location-index
            { location: location }
            { claim-id: claim-id }
          )
          (let ((current-count (get-owner-claims-count tx-sender)))
            (match current-count
              count-result
              (map-set claim-counter
                { owner: tx-sender }
                { count: (+ count-result u1) }
              )
              err-code
              (map-set claim-counter
                { owner: tx-sender }
                { count: u1 }
              )
            )
          )
          (var-set total-claims claim-id)
          (ok claim-id)
        )
      )
    )
  )
)

(define-public (update-gold-amount (claim-id uint) (new-amount uint))
  (let ((claim (map-get? claims { claim-id: claim-id })))
    (match claim
      claim-data
      (if (is-eq (get owner claim-data) tx-sender)
        (if (> (get expires-at claim-data) burn-block-height)
          (begin
            (map-set claims
              { claim-id: claim-id }
              (merge claim-data { gold-amount-oz: new-amount })
            )
            (ok true)
          )
          (err ERR-EXPIRED)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (revoke-claim (claim-id uint))
  (let ((claim (map-get? claims { claim-id: claim-id })))
    (match claim
      claim-data
      (if (is-eq (get owner claim-data) tx-sender)
        (begin
          (map-set claims
            { claim-id: claim-id }
            (merge claim-data { active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (renew-claim (claim-id uint))
  (let ((claim (map-get? claims { claim-id: claim-id })))
    (match claim
      claim-data
      (if (is-eq (get owner claim-data) tx-sender)
        (begin
          (map-set claims
            { claim-id: claim-id }
            (merge claim-data { expires-at: (+ burn-block-height u52560) })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
