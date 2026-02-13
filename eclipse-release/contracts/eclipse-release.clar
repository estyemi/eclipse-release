;; Eclipse Release - Content Unlocking Smart Contract
;; A blockchain-powered creator economy platform for progressive content disclosure

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-insufficient-light (err u104))
(define-constant err-campaign-complete (err u105))

;; Data Variables
(define-data-var campaign-nonce uint u0)

;; Data Maps
(define-map campaigns
  { campaign-id: uint }
  {
    creator: principal,
    title: (string-ascii 100),
    total-milestones: uint,
    unlocked-milestones: uint,
    light-required: uint,
    current-light: uint,
    active: bool
  }
)

(define-map light-balances
  { user: principal, campaign-id: uint }
  { balance: uint }
)

(define-map engagement-nfts
  { campaign-id: uint, user: principal }
  { achievement-level: uint, claimed: bool }
)

(define-map milestone-content
  { campaign-id: uint, milestone: uint }
  { content-hash: (buff 32), unlocked: bool }
)

(define-map creator-royalties
  { campaign-id: uint, contributor: principal }
  { royalty-share: uint }
)

;; Read-only functions
(define-read-only (get-campaign (campaign-id uint))
  (map-get? campaigns { campaign-id: campaign-id })
)

(define-read-only (get-light-balance (user principal) (campaign-id uint))
  (default-to 
    { balance: u0 }
    (map-get? light-balances { user: user, campaign-id: campaign-id })
  )
)

(define-read-only (get-milestone-status (campaign-id uint) (milestone uint))
  (map-get? milestone-content { campaign-id: campaign-id, milestone: milestone })
)

(define-read-only (get-engagement-nft (campaign-id uint) (user principal))
  (map-get? engagement-nfts { campaign-id: campaign-id, user: user })
)

(define-read-only (get-royalty-share (campaign-id uint) (contributor principal))
  (default-to
    { royalty-share: u0 }
    (map-get? creator-royalties { campaign-id: campaign-id, contributor: contributor })
  )
)

;; Public functions

;; Create a new Eclipse Campaign
(define-public (create-campaign 
  (title (string-ascii 100))
  (total-milestones uint)
  (light-required uint))
  (let
    (
      (campaign-id (var-get campaign-nonce))
    )
    (map-set campaigns
      { campaign-id: campaign-id }
      {
        creator: tx-sender,
        title: title,
        total-milestones: total-milestones,
        unlocked-milestones: u0,
        light-required: light-required,
        current-light: u0,
        active: true
      }
    )
    (var-set campaign-nonce (+ campaign-id u1))
    (ok campaign-id)
  )
)

;; Add milestone content (creator only)
(define-public (add-milestone-content
  (campaign-id uint)
  (milestone uint)
  (content-hash (buff 32)))
  (let
    (
      (campaign (unwrap! (get-campaign campaign-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get creator campaign)) err-unauthorized)
    (asserts! (<= milestone (get total-milestones campaign)) err-not-found)
    (ok (map-set milestone-content
      { campaign-id: campaign-id, milestone: milestone }
      { content-hash: content-hash, unlocked: false }
    ))
  )
)

;; Generate Light Tokens from engagement
(define-public (generate-light-tokens
  (campaign-id uint)
  (user principal)
  (amount uint))
  (let
    (
      (campaign (unwrap! (get-campaign campaign-id) err-not-found))
      (current-balance (get balance (get-light-balance user campaign-id)))
    )
    (asserts! (get active campaign) err-campaign-complete)
    (map-set light-balances
      { user: user, campaign-id: campaign-id }
      { balance: (+ current-balance amount) }
    )
    (try! (update-campaign-light campaign-id amount))
    (ok true)
  )
)

;; Update campaign total light and check for milestone unlocks
(define-private (update-campaign-light (campaign-id uint) (amount uint))
  (let
    (
      (campaign (unwrap! (get-campaign campaign-id) err-not-found))
      (new-light (+ (get current-light campaign) amount))
      (milestones-to-unlock (/ new-light (get light-required campaign)))
    )
    (map-set campaigns
      { campaign-id: campaign-id }
      (merge campaign { current-light: new-light })
    )
    (if (> milestones-to-unlock (get unlocked-milestones campaign))
      (unlock-milestones campaign-id milestones-to-unlock)
      (ok true)
    )
  )
)

;; Unlock milestones when light threshold reached
(define-private (unlock-milestones (campaign-id uint) (target-milestone uint))
  (let
    (
      (campaign (unwrap! (get-campaign campaign-id) err-not-found))
    )
    (map-set campaigns
      { campaign-id: campaign-id }
      (merge campaign { unlocked-milestones: target-milestone })
    )
    (ok true)
  )
)

;; Claim engagement achievement NFT
(define-public (claim-achievement-nft (campaign-id uint))
  (let
    (
      (light-balance (get balance (get-light-balance tx-sender campaign-id)))
      (achievement-level (/ light-balance u100))
    )
    (asserts! (> achievement-level u0) err-insufficient-light)
    (ok (map-set engagement-nfts
      { campaign-id: campaign-id, user: tx-sender }
      { achievement-level: achievement-level, claimed: true }
    ))
  )
)

;; Assign royalty shares (creator only)
(define-public (assign-royalty-share
  (campaign-id uint)
  (contributor principal)
  (share uint))
  (let
    (
      (campaign (unwrap! (get-campaign campaign-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get creator campaign)) err-unauthorized)
    (ok (map-set creator-royalties
      { campaign-id: campaign-id, contributor: contributor }
      { royalty-share: share }
    ))
  )
)

;; Deactivate campaign (creator only)
(define-public (deactivate-campaign (campaign-id uint))
  (let
    (
      (campaign (unwrap! (get-campaign campaign-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get creator campaign)) err-unauthorized)
    (ok (map-set campaigns
      { campaign-id: campaign-id }
      (merge campaign { active: false })
    ))
  )
)