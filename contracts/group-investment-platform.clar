(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-voted (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-voting-closed (err u104))

(define-map investment-deals
  { deal-id: uint }
  {
    property-address: (string-ascii 100),
    purchase-price: uint,
    required-capital: uint,
    collected-capital: uint,
    roi-projection: uint,
    voting-deadline: uint,
    votes-for: uint,
    votes-against: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map member-votes
  { deal-id: uint, member: principal }
  {
    vote: bool,
    voted-at: uint
  }
)

(define-map capital-contributions
  { deal-id: uint, member: principal }
  {
    amount: uint,
    contributed-at: uint
  }
)

(define-map distribution-records
  { distribution-id: uint }
  {
    deal-id: uint,
    total-profit: uint,
    distribution-date: uint,
    completed: bool
  }
)

(define-map member-distributions
  { distribution-id: uint, member: principal }
  {
    share-amount: uint,
    claimed: bool
  }
)

(define-data-var deal-nonce uint u0)
(define-data-var distribution-nonce uint u0)

(define-public (create-deal (property-address (string-ascii 100)) (purchase-price uint) (required-capital uint) (roi-projection uint) (voting-deadline uint))
  (let
    (
      (deal-id (+ (var-get deal-nonce) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set investment-deals
      { deal-id: deal-id }
      {
        property-address: property-address,
        purchase-price: purchase-price,
        required-capital: required-capital,
        collected-capital: u0,
        roi-projection: roi-projection,
        voting-deadline: voting-deadline,
        votes-for: u0,
        votes-against: u0,
        status: "voting",
        created-at: burn-block-height
      }
    )
    (var-set deal-nonce deal-id)
    (ok deal-id)
  )
)

(define-public (cast-vote (deal-id uint) (vote-for bool))
  (let
    (
      (deal (unwrap! (map-get? investment-deals { deal-id: deal-id }) err-not-found))
      (existing-vote (map-get? member-votes { deal-id: deal-id, member: tx-sender }))
    )
    (asserts! (is-none existing-vote) err-already-voted)
    (asserts! (is-eq (get status deal) "voting") err-voting-closed)
    (asserts! (< burn-block-height (get voting-deadline deal)) err-voting-closed)
    (map-set member-votes
      { deal-id: deal-id, member: tx-sender }
      {
        vote: vote-for,
        voted-at: burn-block-height
      }
    )
    (map-set investment-deals
      { deal-id: deal-id }
      (merge deal {
        votes-for: (if vote-for (+ (get votes-for deal) u1) (get votes-for deal)),
        votes-against: (if vote-for (get votes-against deal) (+ (get votes-against deal) u1))
      })
    )
    (ok true)
  )
)

(define-public (contribute-capital (deal-id uint) (amount uint))
  (let
    (
      (deal (unwrap! (map-get? investment-deals { deal-id: deal-id }) err-not-found))
      (existing-contribution (default-to { amount: u0, contributed-at: u0 } (map-get? capital-contributions { deal-id: deal-id, member: tx-sender })))
      (new-total (+ (get collected-capital deal) amount))
    )
    (asserts! (> amount u0) err-invalid-amount)
    (map-set capital-contributions
      { deal-id: deal-id, member: tx-sender }
      {
        amount: (+ (get amount existing-contribution) amount),
        contributed-at: burn-block-height
      }
    )
    (map-set investment-deals
      { deal-id: deal-id }
      (merge deal { collected-capital: new-total })
    )
    (ok true)
  )
)

(define-public (finalize-deal (deal-id uint))
  (let
    (
      (deal (unwrap! (map-get? investment-deals { deal-id: deal-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (>= burn-block-height (get voting-deadline deal)) err-voting-closed)
    (map-set investment-deals
      { deal-id: deal-id }
      (merge deal {
        status: (if (> (get votes-for deal) (get votes-against deal)) "approved" "rejected")
      })
    )
    (ok true)
  )
)

(define-public (create-distribution (deal-id uint) (total-profit uint))
  (let
    (
      (distribution-id (+ (var-get distribution-nonce) u1))
      (deal (unwrap! (map-get? investment-deals { deal-id: deal-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status deal) "approved") err-voting-closed)
    (map-set distribution-records
      { distribution-id: distribution-id }
      {
        deal-id: deal-id,
        total-profit: total-profit,
        distribution-date: burn-block-height,
        completed: false
      }
    )
    (var-set distribution-nonce distribution-id)
    (ok distribution-id)
  )
)

(define-public (allocate-member-share (distribution-id uint) (member principal) (share-amount uint))
  (let
    (
      (distribution (unwrap! (map-get? distribution-records { distribution-id: distribution-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set member-distributions
      { distribution-id: distribution-id, member: member }
      {
        share-amount: share-amount,
        claimed: false
      }
    )
    (ok true)
  )
)

(define-read-only (get-deal (deal-id uint))
  (map-get? investment-deals { deal-id: deal-id })
)

(define-read-only (get-member-vote (deal-id uint) (member principal))
  (map-get? member-votes { deal-id: deal-id, member: member })
)

(define-read-only (get-contribution (deal-id uint) (member principal))
  (map-get? capital-contributions { deal-id: deal-id, member: member })
)

(define-read-only (get-distribution (distribution-id uint))
  (map-get? distribution-records { distribution-id: distribution-id })
)

(define-read-only (get-member-share (distribution-id uint) (member principal))
  (map-get? member-distributions { distribution-id: distribution-id, member: member })
)
