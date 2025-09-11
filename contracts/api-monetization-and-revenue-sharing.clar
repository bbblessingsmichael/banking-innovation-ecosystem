;; API Monetization and Revenue Sharing Smart Contract
;; Manages API usage tracking, billing, and automated revenue distribution

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u500))
(define-constant ERR_API_NOT_FOUND (err u501))
(define-constant ERR_INVALID_PRICING (err u502))
(define-constant ERR_INSUFFICIENT_BALANCE (err u503))
(define-constant ERR_INVALID_SHARE (err u504))
(define-constant ERR_ALREADY_EXISTS (err u505))
(define-constant ERR_RATE_LIMIT_EXCEEDED (err u506))

;; Data Variables
(define-data-var contract-admin principal CONTRACT_OWNER)
(define-data-var total-apis uint u0)
(define-data-var platform-fee-rate uint u250) ;; 2.5% in basis points
(define-data-var system-enabled bool true)
(define-data-var total-revenue uint u0)

;; Data Maps
(define-map api-endpoints
  uint
  {
    api-name: (string-ascii 50),
    provider: principal,
    endpoint-url: (string-ascii 200),
    pricing-model: (string-ascii 20),
    price-per-call: uint,
    rate-limit: uint,
    active: bool,
    created-at: uint,
    total-calls: uint,
    total-revenue: uint
  }
)

(define-map api-subscriptions
  {api-id: uint, subscriber: principal}
  {
    subscription-tier: (string-ascii 20),
    monthly-fee: uint,
    call-limit: uint,
    calls-used: uint,
    start-date: uint,
    expiry-date: uint,
    active: bool
  }
)

(define-map revenue-sharing
  {api-id: uint, partner: principal}
  {
    share-percentage: uint,
    total-earned: uint,
    last-payout: uint,
    payout-frequency: uint,
    auto-payout: bool
  }
)

(define-map api-usage-logs
  {api-id: uint, caller: principal, block: uint}
  {
    call-count: uint,
    timestamp: uint,
    cost: uint,
    response-time: uint,
    success: bool
  }
)

(define-map provider-profiles
  principal
  {
    provider-name: (string-ascii 100),
    total-apis: uint,
    total-revenue: uint,
    reputation-score: uint,
    verification-status: bool,
    created-at: uint
  }
)

(define-map subscriber-accounts
  principal
  {
    account-balance: uint,
    total-spent: uint,
    active-subscriptions: uint,
    api-calls-made: uint,
    account-tier: (string-ascii 20),
    credit-limit: uint
  }
)

(define-map billing-records
  {subscriber: principal, billing-period: uint}
  {
    total-amount: uint,
    paid: bool,
    due-date: uint,
    payment-date: (optional uint),
    api-usage-breakdown: (list 10 {api-id: uint, calls: uint, cost: uint})
  }
)

;; Public Functions

;; Register as API provider
(define-public (register-provider (provider-name (string-ascii 100)))
  (let (
    (provider tx-sender)
  )
    (asserts! (is-none (map-get? provider-profiles provider)) ERR_ALREADY_EXISTS)
    
    (map-set provider-profiles provider {
      provider-name: provider-name,
      total-apis: u0,
      total-revenue: u0,
      reputation-score: u100,
      verification-status: false,
      created-at: block-height
    })
    
    (ok true)
  )
)

;; Register new API endpoint
(define-public (register-api
  (api-name (string-ascii 50))
  (endpoint-url (string-ascii 200))
  (pricing-model (string-ascii 20))
  (price-per-call uint)
  (rate-limit uint))
  (let (
    (provider tx-sender)
    (api-id (+ (var-get total-apis) u1))
  )
    (asserts! (is-some (map-get? provider-profiles provider)) ERR_UNAUTHORIZED)
    (asserts! (> price-per-call u0) ERR_INVALID_PRICING)
    
    ;; Create API endpoint
    (map-set api-endpoints api-id {
      api-name: api-name,
      provider: provider,
      endpoint-url: endpoint-url,
      pricing-model: pricing-model,
      price-per-call: price-per-call,
      rate-limit: rate-limit,
      active: true,
      created-at: block-height,
      total-calls: u0,
      total-revenue: u0
    })
    
    ;; Update provider statistics
    (update-provider-api-count provider)
    (var-set total-apis (+ (var-get total-apis) u1))
    
    (ok api-id)
  )
)

;; Subscribe to API service
(define-public (subscribe-to-api
  (api-id uint)
  (subscription-tier (string-ascii 20))
  (monthly-fee uint)
  (call-limit uint))
  (let (
    (subscriber tx-sender)
    (api-data (unwrap! (map-get? api-endpoints api-id) ERR_API_NOT_FOUND))
  )
    (asserts! (get active api-data) ERR_API_NOT_FOUND)
    (asserts! (>= (get-account-balance subscriber) monthly-fee) ERR_INSUFFICIENT_BALANCE)
    
    ;; Create subscription
    (map-set api-subscriptions {api-id: api-id, subscriber: subscriber} {
      subscription-tier: subscription-tier,
      monthly-fee: monthly-fee,
      call-limit: call-limit,
      calls-used: u0,
      start-date: block-height,
      expiry-date: (+ block-height u4320), ;; 30 days
      active: true
    })
    
    ;; Charge subscriber
    (unwrap-panic (charge-subscriber subscriber monthly-fee))
    
    ;; Update subscriber account
    (update-subscriber-subscriptions subscriber)
    
    (ok true)
  )
)

;; Make API call (with usage tracking)
(define-public (make-api-call (api-id uint))
  (let (
    (caller tx-sender)
    (api-data (unwrap! (map-get? api-endpoints api-id) ERR_API_NOT_FOUND))
    (subscription-key {api-id: api-id, subscriber: caller})
    (subscription (map-get? api-subscriptions subscription-key))
  )
    (asserts! (get active api-data) ERR_API_NOT_FOUND)
    
    ;; Check rate limits and subscription
    (asserts! (is-within-rate-limit api-id caller) ERR_RATE_LIMIT_EXCEEDED)
    (asserts! (has-valid-subscription api-id caller) ERR_UNAUTHORIZED)
    
    ;; Calculate cost
    (let (
      (call-cost (calculate-call-cost api-id caller))
    )
      ;; Charge for API call
      (unwrap-panic (charge-subscriber caller call-cost))
      
      ;; Log usage
      (track-api-usage api-id caller call-cost)
      
      ;; Update API statistics
      (update-api-usage api-id call-cost)
      
      ;; Distribute revenue
      (unwrap-panic (distribute-api-revenue api-id call-cost))
      
      (ok call-cost)
    )
  )
)

;; Set up revenue sharing partnership
(define-public (setup-revenue-sharing
  (api-id uint)
  (partner principal)
  (share-percentage uint))
  (let (
    (api-owner tx-sender)
    (api-data (unwrap! (map-get? api-endpoints api-id) ERR_API_NOT_FOUND))
  )
    (asserts! (is-eq api-owner (get provider api-data)) ERR_UNAUTHORIZED)
    (asserts! (<= share-percentage u10000) ERR_INVALID_SHARE) ;; Max 100%
    
    (map-set revenue-sharing {api-id: api-id, partner: partner} {
      share-percentage: share-percentage,
      total-earned: u0,
      last-payout: block-height,
      payout-frequency: u144, ;; Daily
      auto-payout: true
    })
    
    (ok true)
  )
)

;; Process revenue distribution
(define-public (distribute-revenue (api-id uint) (amount uint))
  (let (
    (api-data (unwrap! (map-get? api-endpoints api-id) ERR_API_NOT_FOUND))
    (platform-fee (/ (* amount (var-get platform-fee-rate)) u10000))
    (provider-share (- amount platform-fee))
  )
    ;; Pay platform fee
    (var-set total-revenue (+ (var-get total-revenue) platform-fee))
    
    ;; Distribute to provider and partners
    (distribute-to-provider api-id provider-share)
    
    (ok true)
  )
)

;; Add funds to subscriber account
(define-public (add-funds (amount uint))
  (let (
    (subscriber tx-sender)
  )
    (asserts! (> amount u0) ERR_INVALID_PRICING)
    
    ;; Update account balance
    (let (
      (current-account (get-or-create-subscriber-account subscriber))
    )
      (map-set subscriber-accounts subscriber (merge current-account {
        account-balance: (+ (get account-balance current-account) amount)
      }))
    )
    
    (ok true)
  )
)

;; Update API pricing
(define-public (update-api-pricing
  (api-id uint)
  (new-price uint))
  (let (
    (provider tx-sender)
    (api-data (unwrap! (map-get? api-endpoints api-id) ERR_API_NOT_FOUND))
  )
    (asserts! (is-eq provider (get provider api-data)) ERR_UNAUTHORIZED)
    (asserts! (> new-price u0) ERR_INVALID_PRICING)
    
    (map-set api-endpoints api-id (merge api-data {
      price-per-call: new-price
    }))
    
    (ok true)
  )
)

;; Process automatic payouts
(define-public (process-auto-payouts (api-id uint))
  (let (
    (processor tx-sender)
  )
    (asserts! (is-eq processor (var-get contract-admin)) ERR_UNAUTHORIZED)
    
    ;; Process payouts for all partners of this API
    (process-partner-payouts api-id)
    
    (ok true)
  )
)

;; Private Functions

;; Check if user has valid subscription
(define-private (has-valid-subscription (api-id uint) (subscriber principal))
  (match (map-get? api-subscriptions {api-id: api-id, subscriber: subscriber})
    subscription (and 
      (get active subscription)
      (< block-height (get expiry-date subscription))
      (< (get calls-used subscription) (get call-limit subscription))
    )
    false
  )
)

;; Check rate limits
(define-private (is-within-rate-limit (api-id uint) (caller principal))
  (let (
    (api-data (unwrap-panic (map-get? api-endpoints api-id)))
    (recent-usage (get-recent-usage api-id caller))
  )
    (<= recent-usage (get rate-limit api-data))
  )
)

;; Calculate API call cost
(define-private (calculate-call-cost (api-id uint) (caller principal))
  (let (
    (api-data (unwrap-panic (map-get? api-endpoints api-id)))
    (base-price (get price-per-call api-data))
    (subscriber-tier (get-subscriber-tier caller))
  )
    ;; Apply tier-based discounts
    (if (is-eq subscriber-tier "PREMIUM")
      (/ (* base-price u80) u100) ;; 20% discount
      (if (is-eq subscriber-tier "ENTERPRISE")
        (/ (* base-price u70) u100) ;; 30% discount
        base-price ;; Regular price
      )
    )
  )
)

;; Track API usage
(define-private (track-api-usage (api-id uint) (caller principal) (cost uint))
  (let (
    (usage-key {api-id: api-id, caller: caller, block: block-height})
  )
    (map-set api-usage-logs usage-key {
      call-count: u1,
      timestamp: block-height,
      cost: cost,
      response-time: u100, ;; Simplified
      success: true
    })
  )
)

;; Update API usage statistics
(define-private (update-api-usage (api-id uint) (revenue uint))
  (let (
    (api-data (unwrap-panic (map-get? api-endpoints api-id)))
  )
    (map-set api-endpoints api-id (merge api-data {
      total-calls: (+ (get total-calls api-data) u1),
      total-revenue: (+ (get total-revenue api-data) revenue)
    }))
  )
)

;; Distribute revenue to API provider
(define-private (distribute-to-provider (api-id uint) (amount uint))
  (let (
    (api-data (unwrap-panic (map-get? api-endpoints api-id)))
    (provider (get provider api-data))
    (provider-data (unwrap-panic (map-get? provider-profiles provider)))
  )
    (map-set provider-profiles provider (merge provider-data {
      total-revenue: (+ (get total-revenue provider-data) amount)
    }))
  )
)

;; Distribute revenue among partners
(define-private (distribute-api-revenue (api-id uint) (total-amount uint))
  (distribute-revenue api-id total-amount)
)

;; Charge subscriber account
(define-private (charge-subscriber (subscriber principal) (amount uint))
  (let (
    (account (get-or-create-subscriber-account subscriber))
  )
    (map-set subscriber-accounts subscriber (merge account {
      account-balance: (- (get account-balance account) amount),
      total-spent: (+ (get total-spent account) amount)
    }))
    (ok true)
  )
)

;; Get or create subscriber account
(define-private (get-or-create-subscriber-account (subscriber principal))
  (default-to {
    account-balance: u0,
    total-spent: u0,
    active-subscriptions: u0,
    api-calls-made: u0,
    account-tier: "BASIC",
    credit-limit: u10000
  } (map-get? subscriber-accounts subscriber))
)

;; Get subscriber account balance
(define-private (get-account-balance (subscriber principal))
  (let (
    (account (get-or-create-subscriber-account subscriber))
  )
    (get account-balance account)
  )
)

;; Get subscriber tier
(define-private (get-subscriber-tier (subscriber principal))
  (let (
    (account (get-or-create-subscriber-account subscriber))
  )
    (get account-tier account)
  )
)

;; Update provider API count
(define-private (update-provider-api-count (provider principal))
  (let (
    (provider-data (unwrap-panic (map-get? provider-profiles provider)))
  )
    (map-set provider-profiles provider (merge provider-data {
      total-apis: (+ (get total-apis provider-data) u1)
    }))
  )
)

;; Update subscriber subscription count
(define-private (update-subscriber-subscriptions (subscriber principal))
  (let (
    (account (get-or-create-subscriber-account subscriber))
  )
    (map-set subscriber-accounts subscriber (merge account {
      active-subscriptions: (+ (get active-subscriptions account) u1)
    }))
  )
)

;; Get recent usage (simplified)
(define-private (get-recent-usage (api-id uint) (caller principal))
  u5 ;; Simplified rate limit check
)

;; Process partner payouts
(define-private (process-partner-payouts (api-id uint))
  (ok true) ;; Simplified implementation
)

;; Read Only Functions

;; Get API endpoint details
(define-read-only (get-api-details (api-id uint))
  (map-get? api-endpoints api-id)
)

;; Get subscription details
(define-read-only (get-subscription-details 
  (api-id uint)
  (subscriber principal))
  (map-get? api-subscriptions {api-id: api-id, subscriber: subscriber})
)

;; Get provider profile
(define-read-only (get-provider-profile (provider principal))
  (map-get? provider-profiles provider)
)

;; Get subscriber account
(define-read-only (get-subscriber-account (subscriber principal))
  (map-get? subscriber-accounts subscriber)
)

;; Get revenue sharing details
(define-read-only (get-revenue-sharing 
  (api-id uint)
  (partner principal))
  (map-get? revenue-sharing {api-id: api-id, partner: partner})
)

;; Get API usage logs
(define-read-only (get-usage-logs
  (api-id uint)
  (caller principal)
  (block uint))
  (map-get? api-usage-logs {api-id: api-id, caller: caller, block: block})
)

;; Get total APIs
(define-read-only (get-total-apis)
  (var-get total-apis)
)

;; Get total platform revenue
(define-read-only (get-total-revenue)
  (var-get total-revenue)
)

;; Get platform fee rate
(define-read-only (get-platform-fee-rate)
  (var-get platform-fee-rate)
)

;; Check if system is enabled
(define-read-only (is-system-enabled)
  (var-get system-enabled)
)

;; Get contract version
(define-read-only (get-contract-version)
  "1.0.0"
)
