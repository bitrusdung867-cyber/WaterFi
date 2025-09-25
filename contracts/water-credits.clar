;; water-credits
;; Clean Water Credits Token Contract for Incentivizing Water Infrastructure Development

;; Fungible Token Definition
(define-fungible-token water-credits)

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-insufficient-balance (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-project-not-found (err u105))
(define-constant err-invalid-recipient (err u106))
(define-constant err-trading-disabled (err u107))

;; Credit calculation constants
(define-constant credits-per-thousand-liters u1) ;; 1 credit = 1,000 liters/day capacity
(define-constant bonus-multiplier-underserved u150) ;; 50% bonus for underserved areas
(define-constant sustainability-bonus u125) ;; 25% bonus for sustainable projects
(define-constant maintenance-credits-per-month u10) ;; Monthly maintenance credits

;; Data Variables
(define-data-var total-credits-issued uint u0)
(define-data-var total-credits-redeemed uint u0)
(define-data-var credit-trading-enabled bool true)
(define-data-var platform-fee-percentage uint u2) ;; 2% platform fee
(define-data-var verified-issuers uint u0)

;; Data Maps
(define-map authorized-issuers
  { issuer: principal }
  {
    organization-name: (string-ascii 100),
    verification-status: (string-ascii 20),
    credits-issued: uint,
    projects-completed: uint,
    authorized-at: uint
  }
)

(define-map credit-issuance-records
  { record-id: uint }
  {
    project-id: uint,
    recipient: principal,
    credits-issued: uint,
    water-capacity: uint, ;; liters per day
    issuance-reason: (string-ascii 50),
    bonus-applied: uint,
    issued-at: uint,
    issued-by: principal
  }
)

(define-map marketplace-listings
  { listing-id: uint }
  {
    seller: principal,
    credits-amount: uint,
    price-per-credit: uint,
    project-origin: uint,
    listing-active: bool,
    created-at: uint
  }
)

(define-map user-credit-history
  { user: principal }
  {
    total-earned: uint,
    total-spent: uint,
    total-traded: uint,
    projects-contributed: uint,
    impact-score: uint
  }
)

(define-map redemption-requests
  { request-id: uint }
  {
    requester: principal,
    credits-amount: uint,
    redemption-purpose: (string-ascii 100),
    status: (string-ascii 20),
    requested-at: uint,
    processed-at: (optional uint)
  }
)

;; Authorization Functions
(define-public (authorize-issuer (issuer principal) (organization-name (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set authorized-issuers
      { issuer: issuer }
      {
        organization-name: organization-name,
        verification-status: "verified",
        credits-issued: u0,
        projects-completed: u0,
        authorized-at: stacks-block-height
      }
    )
    (var-set verified-issuers (+ (var-get verified-issuers) u1))
    (print { event: "issuer-authorized", issuer: issuer, organization: organization-name })
    (ok true)
  )
)

(define-public (revoke-issuer-authorization (issuer principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set authorized-issuers
      { issuer: issuer }
      {
        organization-name: "",
        verification-status: "revoked",
        credits-issued: u0,
        projects-completed: u0,
        authorized-at: u0
      }
    )
    (print { event: "issuer-revoked", issuer: issuer })
    (ok true)
  )
)

;; Credit Issuance Functions
(define-public (issue-credits-for-project 
    (record-id uint)
    (project-id uint)
    (recipient principal)
    (water-capacity uint)
    (is-underserved bool)
    (is-sustainable bool)
    (issuance-reason (string-ascii 50))
  )
  (let (
    (issuer-data (unwrap! (map-get? authorized-issuers { issuer: tx-sender }) err-unauthorized))
    (base-credits (/ water-capacity credits-per-thousand-liters))
    (bonus-multiplier (if is-underserved bonus-multiplier-underserved u100))
    (sustainability-mult (if is-sustainable sustainability-bonus u100))
    (total-multiplier (/ (* bonus-multiplier sustainability-mult) u10000))
    (final-credits (* base-credits total-multiplier))
    (bonus-amount (- final-credits base-credits))
  )
    (begin
      (asserts! (is-eq (get verification-status issuer-data) "verified") err-unauthorized)
      (asserts! (> water-capacity u0) err-invalid-amount)
      (asserts! (> final-credits u0) err-invalid-amount)
      
      ;; Mint credits to recipient
      (try! (ft-mint? water-credits final-credits recipient))
      
      ;; Record issuance
      (map-set credit-issuance-records
        { record-id: record-id }
        {
          project-id: project-id,
          recipient: recipient,
          credits-issued: final-credits,
          water-capacity: water-capacity,
          issuance-reason: issuance-reason,
          bonus-applied: bonus-amount,
          issued-at: stacks-block-height,
          issued-by: tx-sender
        }
      )
      
      ;; Update issuer statistics
      (map-set authorized-issuers
        { issuer: tx-sender }
        (merge issuer-data {
          credits-issued: (+ (get credits-issued issuer-data) final-credits),
          projects-completed: (+ (get projects-completed issuer-data) u1)
        })
      )
      
      ;; Update user history
      (update-user-credit-history recipient final-credits u0 u0)
      
      ;; Update global statistics
      (var-set total-credits-issued (+ (var-get total-credits-issued) final-credits))
      
      (print { 
        event: "credits-issued", 
        project-id: project-id, 
        recipient: recipient, 
        credits: final-credits,
        water-capacity: water-capacity,
        bonus: bonus-amount
      })
      (ok final-credits)
    )
  )
)

(define-public (issue-maintenance-credits (recipient principal) (project-id uint) (months-maintained uint))
  (let (
    (issuer-data (unwrap! (map-get? authorized-issuers { issuer: tx-sender }) err-unauthorized))
    (maintenance-credits (* months-maintained maintenance-credits-per-month))
  )
    (begin
      (asserts! (is-eq (get verification-status issuer-data) "verified") err-unauthorized)
      (asserts! (> months-maintained u0) err-invalid-amount)
      
      ;; Mint maintenance credits
      (try! (ft-mint? water-credits maintenance-credits recipient))
      
      ;; Update statistics
      (var-set total-credits-issued (+ (var-get total-credits-issued) maintenance-credits))
      (update-user-credit-history recipient maintenance-credits u0 u0)
      
      (print { 
        event: "maintenance-credits-issued", 
        recipient: recipient, 
        project-id: project-id,
        credits: maintenance-credits,
        months: months-maintained
      })
      (ok maintenance-credits)
    )
  )
)

;; Marketplace Functions
(define-public (create-marketplace-listing 
    (listing-id uint)
    (credits-amount uint)
    (price-per-credit uint)
    (project-origin uint)
  )
  (begin
    (asserts! (var-get credit-trading-enabled) err-trading-disabled)
    (asserts! (>= (ft-get-balance water-credits tx-sender) credits-amount) err-insufficient-balance)
    (asserts! (> credits-amount u0) err-invalid-amount)
    (asserts! (> price-per-credit u0) err-invalid-amount)
    
    ;; Escrow credits
    (try! (ft-transfer? water-credits credits-amount tx-sender (as-contract tx-sender)))
    
    ;; Create listing
    (map-set marketplace-listings
      { listing-id: listing-id }
      {
        seller: tx-sender,
        credits-amount: credits-amount,
        price-per-credit: price-per-credit,
        project-origin: project-origin,
        listing-active: true,
        created-at: stacks-block-height
      }
    )
    
    (print { event: "listing-created", listing-id: listing-id, seller: tx-sender, amount: credits-amount })
    (ok true)
  )
)

(define-public (purchase-from-marketplace (listing-id uint))
  (let (
    (listing (unwrap! (map-get? marketplace-listings { listing-id: listing-id }) err-project-not-found))
    (total-price (* (get credits-amount listing) (get price-per-credit listing)))
    (platform-fee (/ (* total-price (var-get platform-fee-percentage)) u100))
    (seller-amount (- total-price platform-fee))
  )
    (begin
      (asserts! (get listing-active listing) err-project-not-found)
      (asserts! (var-get credit-trading-enabled) err-trading-disabled)
      
      ;; Transfer payment to seller
      (try! (stx-transfer? seller-amount tx-sender (get seller listing)))
      
      ;; Transfer platform fee to contract owner
      (try! (stx-transfer? platform-fee tx-sender contract-owner))
      
      ;; Transfer credits from escrow to buyer
      (try! (as-contract (ft-transfer? water-credits (get credits-amount listing) tx-sender tx-sender)))
      
      ;; Deactivate listing
      (map-set marketplace-listings
        { listing-id: listing-id }
        (merge listing { listing-active: false })
      )
      
      ;; Update user histories
      (update-user-credit-history tx-sender u0 u0 (get credits-amount listing))
      (update-user-credit-history (get seller listing) u0 u0 (get credits-amount listing))
      
      (print { 
        event: "marketplace-purchase", 
        listing-id: listing-id, 
        buyer: tx-sender, 
        seller: (get seller listing),
        credits: (get credits-amount listing),
        price: total-price
      })
      (ok true)
    )
  )
)

;; Credit Redemption Functions
(define-public (submit-redemption-request 
    (request-id uint)
    (credits-amount uint)
    (redemption-purpose (string-ascii 100))
  )
  (begin
    (asserts! (>= (ft-get-balance water-credits tx-sender) credits-amount) err-insufficient-balance)
    (asserts! (> credits-amount u0) err-invalid-amount)
    
    ;; Burn credits
    (try! (ft-burn? water-credits credits-amount tx-sender))
    
    ;; Create redemption request
    (map-set redemption-requests
      { request-id: request-id }
      {
        requester: tx-sender,
        credits-amount: credits-amount,
        redemption-purpose: redemption-purpose,
        status: "pending",
        requested-at: stacks-block-height,
        processed-at: none
      }
    )
    
    ;; Update statistics
    (var-set total-credits-redeemed (+ (var-get total-credits-redeemed) credits-amount))
    (update-user-credit-history tx-sender u0 credits-amount u0)
    
    (print { event: "redemption-requested", request-id: request-id, requester: tx-sender, amount: credits-amount })
    (ok true)
  )
)

;; Helper Functions
(define-private (update-user-credit-history (user principal) (earned uint) (spent uint) (traded uint))
  (let ((current-history (default-to 
                          { total-earned: u0, total-spent: u0, total-traded: u0, projects-contributed: u0, impact-score: u0 }
                          (map-get? user-credit-history { user: user }))))
    (map-set user-credit-history
      { user: user }
      {
        total-earned: (+ (get total-earned current-history) earned),
        total-spent: (+ (get total-spent current-history) spent),
        total-traded: (+ (get total-traded current-history) traded),
        projects-contributed: (+ (get projects-contributed current-history) u1),
        impact-score: (+ (get impact-score current-history) earned)
      }
    )
  )
)

;; Administrative Functions
(define-public (toggle-credit-trading (enabled bool))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set credit-trading-enabled enabled)
    (print { event: "trading-toggled", enabled: enabled })
    (ok true)
  )
)

(define-public (update-platform-fee (new-percentage uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-percentage u10) err-invalid-amount) ;; Max 10% fee
    (var-set platform-fee-percentage new-percentage)
    (print { event: "platform-fee-updated", percentage: new-percentage })
    (ok true)
  )
)

;; Standard Token Functions
(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
  (begin
    (asserts! (is-eq tx-sender sender) err-not-token-owner)
    (ft-transfer? water-credits amount sender recipient)
  )
)

(define-public (get-name)
  (ok "WaterFi Credits")
)

(define-public (get-symbol)
  (ok "WATER")
)

(define-public (get-decimals)
  (ok u6)
)

(define-public (get-balance (user principal))
  (ok (ft-get-balance water-credits user))
)

(define-public (get-total-supply)
  (ok (ft-get-supply water-credits))
)

;; Read-only Functions
(define-read-only (get-credit-issuance-record (record-id uint))
  (map-get? credit-issuance-records { record-id: record-id })
)

(define-read-only (get-marketplace-listing (listing-id uint))
  (map-get? marketplace-listings { listing-id: listing-id })
)

(define-read-only (get-user-credit-history (user principal))
  (map-get? user-credit-history { user: user })
)

(define-read-only (get-authorized-issuer (issuer principal))
  (map-get? authorized-issuers { issuer: issuer })
)

(define-read-only (get-platform-statistics)
  {
    total-credits-issued: (var-get total-credits-issued),
    total-credits-redeemed: (var-get total-credits-redeemed),
    verified-issuers: (var-get verified-issuers),
    trading-enabled: (var-get credit-trading-enabled),
    platform-fee: (var-get platform-fee-percentage)
  }
)

