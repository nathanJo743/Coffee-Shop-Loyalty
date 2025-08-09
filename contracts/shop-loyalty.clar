;; Coffee Shop Loyalty Contract
;; A simple punch card system for tracking customer visits and rewards

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-invalid-amount (err u102))
(define-constant err-insufficient-stamps (err u103))
(define-constant err-expired-card (err u104))
(define-constant err-card-not-found (err u105))

;; Data variables
(define-data-var next-card-id uint u1)
(define-data-var card-expiry-blocks uint u144000) ;; ~100 days (assuming 10-minute blocks)

;; Reward tiers configuration
(define-map reward-tiers
  { tier-id: uint }
  {
    stamps-required: uint,
    reward-name: (string-ascii 64),
    active: bool
  }
)

;; Customer loyalty cards
(define-map loyalty-cards
  { card-id: uint }
  {
    customer: principal,
    stamps: uint,
    created-at: uint,
    last-visit: uint,
    total-visits: uint,
    redeemed-rewards: uint
  }
)

;; Customer to card mapping (one card per customer)
(define-map customer-cards
  { customer: principal }
  { card-id: uint }
)

;; Authorized staff members who can add stamps
(define-map authorized-staff
  { staff: principal }
  { authorized: bool }
)

;; Initialize default reward tiers
(map-set reward-tiers { tier-id: u1 } { stamps-required: u5, reward-name: "Free Coffee", active: true })
(map-set reward-tiers { tier-id: u2 } { stamps-required: u10, reward-name: "Free Pastry + Coffee", active: true })
(map-set reward-tiers { tier-id: u3 } { stamps-required: u20, reward-name: "Free Meal + Coffee", active: true })

;; Set contract owner as initial authorized staff
(map-set authorized-staff { staff: contract-owner } { authorized: true })

;; Read-only functions

(define-read-only (get-customer-card (customer principal))
  (match (map-get? customer-cards { customer: customer })
    customer-data (match (map-get? loyalty-cards { card-id: (get card-id customer-data) })
      card-data (ok card-data)
      (err err-card-not-found))
    (err err-card-not-found)
  )
)

(define-read-only (get-card-by-id (card-id uint))
  (map-get? loyalty-cards { card-id: card-id })
)

(define-read-only (get-reward-tier (tier-id uint))
  (map-get? reward-tiers { tier-id: tier-id })
)

(define-read-only (is-authorized-staff (staff principal))
  (default-to false (get authorized (map-get? authorized-staff { staff: staff })))
)

(define-read-only (is-card-expired (card-id uint))
  (match (map-get? loyalty-cards { card-id: card-id })
    card-data
      (let ((expiry-block (+ (get last-visit card-data) (var-get card-expiry-blocks))))
        (> stacks-block-height expiry-block))
    true
  )
)

(define-read-only (get-available-rewards (customer principal))
  (match (get-customer-card customer)
    card-data
      (let ((stamps (get stamps card-data)))
        (list
          (if (>= stamps u5) (some { tier-id: u1, reward: "Free Coffee", cost: u5 }) none)
          (if (>= stamps u10) (some { tier-id: u2, reward: "Free Pastry + Coffee", cost: u10 }) none)
          (if (>= stamps u20) (some { tier-id: u3, reward: "Free Meal + Coffee", cost: u20 }) none)
        )
      )
    error-code (list none none none)
  )
)

(define-read-only (get-card-expiry-blocks)
  (var-get card-expiry-blocks)
)

(define-read-only (get-next-card-id)
  (var-get next-card-id)
)

;; Administrative functions

(define-public (authorize-staff (staff principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set authorized-staff { staff: staff } { authorized: true }))
  )
)

(define-public (revoke-staff-authorization (staff principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set authorized-staff { staff: staff } { authorized: false }))
  )
)

(define-public (update-card-expiry (new-expiry-blocks uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (var-set card-expiry-blocks new-expiry-blocks))
  )
)

(define-public (add-reward-tier (tier-id uint) (stamps-required uint) (reward-name (string-ascii 64)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set reward-tiers
      { tier-id: tier-id }
      { stamps-required: stamps-required, reward-name: reward-name, active: true }
    ))
  )
)

(define-public (deactivate-reward-tier (tier-id uint))
  (if (is-eq tx-sender contract-owner)
    (match (map-get? reward-tiers { tier-id: tier-id })
      tier-data
        (begin
          (map-set reward-tiers
            { tier-id: tier-id }
            (merge tier-data { active: false })
          )
          (ok true)
        )
      (err err-card-not-found)
    )
    (err err-owner-only)
  )
)

;; Core loyalty functions

(define-public (create-loyalty-card (customer principal))
  (let ((card-id (var-get next-card-id)))
    (begin
      (asserts! (is-none (map-get? customer-cards { customer: customer })) (err u106)) ;; Customer already has card
      (map-set loyalty-cards
        { card-id: card-id }
        {
          customer: customer,
          stamps: u0,
          created-at: stacks-block-height,
          last-visit: stacks-block-height,
          total-visits: u0,
          redeemed-rewards: u0
        }
      )
      (map-set customer-cards { customer: customer } { card-id: card-id })
      (var-set next-card-id (+ card-id u1))
      (ok card-id)
    )
  )
)

(define-public (add-stamp (customer principal) (stamps-to-add uint))
  (let (
    (card-data-result (get-customer-card customer))
  )
    (begin
      (asserts! (is-authorized-staff tx-sender) err-not-authorized)
      (asserts! (> stamps-to-add u0) err-invalid-amount)

      (match card-data-result
        card-data
          (let ((card-id (unwrap! (get card-id (map-get? customer-cards { customer: customer })) err-card-not-found)))
            (begin
              (asserts! (not (is-card-expired card-id)) err-expired-card)
              (map-set loyalty-cards
                { card-id: card-id }
                (merge card-data {
                  stamps: (+ (get stamps card-data) stamps-to-add),
                  last-visit: stacks-block-height,
                  total-visits: (+ (get total-visits card-data) u1)
                })
              )
              (ok true)
            )
          )
        error-code error-code
      )
    )
  )
)

(define-public (redeem-reward (tier-id uint))
  (let (
    (card-data-result (get-customer-card tx-sender))
    (tier-data (unwrap! (get-reward-tier tier-id) (err u107))) ;; Invalid tier
  )
    (begin
      (asserts! (get active tier-data) (err u108)) ;; Tier not active

      (match card-data-result
        card-data
          (let (
            (card-id (unwrap! (get card-id (map-get? customer-cards { customer: tx-sender })) err-card-not-found))
            (stamps-required (get stamps-required tier-data))
            (current-stamps (get stamps card-data))
          )
            (begin
              (asserts! (not (is-card-expired card-id)) err-expired-card)
              (asserts! (>= current-stamps stamps-required) err-insufficient-stamps)

              (map-set loyalty-cards
                { card-id: card-id }
                (merge card-data {
                  stamps: (- current-stamps stamps-required),
                  redeemed-rewards: (+ (get redeemed-rewards card-data) u1)
                })
              )
              (ok { reward: (get reward-name tier-data), stamps-used: stamps-required })
            )
          )
        error-code error-code
      )
    )
  )
)

(define-public (transfer-stamps (from-customer principal) (to-customer principal) (stamp-amount uint))
  (let (
    (from-card-result (get-customer-card from-customer))
    (to-card-result (get-customer-card to-customer))
  )
    (begin
      (asserts! (is-eq tx-sender from-customer) err-not-authorized)
      (asserts! (> stamp-amount u0) err-invalid-amount)

      (match from-card-result
        from-card-data
          (match to-card-result
            to-card-data
              (let (
                (from-card-id (unwrap! (get card-id (map-get? customer-cards { customer: from-customer })) err-card-not-found))
                (to-card-id (unwrap! (get card-id (map-get? customer-cards { customer: to-customer })) err-card-not-found))
              )
                (begin
                  (asserts! (not (is-card-expired from-card-id)) err-expired-card)
                  (asserts! (not (is-card-expired to-card-id)) err-expired-card)
                  (asserts! (>= (get stamps from-card-data) stamp-amount) err-insufficient-stamps)

                  ;; Deduct from sender
                  (map-set loyalty-cards
                    { card-id: from-card-id }
                    (merge from-card-data { stamps: (- (get stamps from-card-data) stamp-amount) })
                  )

                  ;; Add to receiver
                  (map-set loyalty-cards
                    { card-id: to-card-id }
                    (merge to-card-data { stamps: (+ (get stamps to-card-data) stamp-amount) })
                  )

                  (ok true)
                )
              )
            to-error to-error
          )
        from-error from-error
      )
    )
  )
)
