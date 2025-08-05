;; Digital Gift Card System
;; A comprehensive platform for creating, managing, and redeeming digital gift cards
;; with balance tracking, expiration dates, and partial usage capabilities

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_CARD_NOT_FOUND (err u101))
(define-constant ERR_INSUFFICIENT_BALANCE (err u102))
(define-constant ERR_CARD_EXPIRED (err u103))
(define-constant ERR_CARD_ALREADY_EXISTS (err u104))
(define-constant ERR_INVALID_AMOUNT (err u105))
(define-constant ERR_CARD_INACTIVE (err u106))
(define-constant ERR_INVALID_EXPIRATION (err u107))

;; Data Variables
(define-data-var card-id-nonce uint u0)
(define-data-var platform-fee-rate uint u250) ;; 2.5% (250 basis points)

;; Data Maps
(define-map gift-cards
  { card-id: uint }
  {
    issuer: principal,
    recipient: (optional principal),
    initial-amount: uint,
    current-balance: uint,
    created-at: uint,
    expires-at: (optional uint),
    is-active: bool,
    metadata: (string-ascii 256)
  }
)

(define-map card-transactions
  { card-id: uint, tx-index: uint }
  {
    transaction-type: (string-ascii 20), ;; "creation", "redemption", "transfer"
    amount: uint,
    from: (optional principal),
    to: (optional principal),
    timestamp: uint,
    description: (string-ascii 256)
  }
)

(define-map card-transaction-count
  { card-id: uint }
  { count: uint }
)

(define-map user-issued-cards
  { user: principal, index: uint }
  { card-id: uint }
)

(define-map user-received-cards
  { user: principal, index: uint }
  { card-id: uint }
)

(define-map user-card-counts
  { user: principal }
  { issued: uint, received: uint }
)

;; Public Functions

;; Create a new gift card
(define-public (create-gift-card
  (amount uint)
  (recipient (optional principal))
  (expires-in-blocks (optional uint))
  (metadata (string-ascii 256)))
  (let ((card-id (+ (var-get card-id-nonce) u1))
        (current-block stacks-block-height)
        (expires-at (match expires-in-blocks
                      blocks (some (+ current-block blocks))
                      none)))

    ;; Validate inputs
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (match expires-in-blocks
                blocks (> blocks u0)
                true) ERR_INVALID_EXPIRATION)

    ;; Check if card ID already exists (should never happen, but safety check)
    (asserts! (is-none (map-get? gift-cards { card-id: card-id })) ERR_CARD_ALREADY_EXISTS)

    ;; Transfer STX from sender to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))

    ;; Create the gift card
    (map-set gift-cards
      { card-id: card-id }
      {
        issuer: tx-sender,
        recipient: recipient,
        initial-amount: amount,
        current-balance: amount,
        created-at: current-block,
        expires-at: expires-at,
        is-active: true,
        metadata: metadata
      })

    ;; Record creation transaction
    (map-set card-transactions
      { card-id: card-id, tx-index: u0 }
      {
        transaction-type: "creation",
        amount: amount,
        from: none,
        to: recipient,
        timestamp: current-block,
        description: "Gift card created"
      })

    ;; Initialize transaction count
    (map-set card-transaction-count
      { card-id: card-id }
      { count: u1 })

    ;; Update user card tracking
    (update-user-card-tracking tx-sender recipient card-id)

    ;; Update card ID nonce
    (var-set card-id-nonce card-id)

    (ok card-id)))

;; Redeem gift card (full or partial amount)
(define-public (redeem-gift-card (card-id uint) (amount uint) (description (string-ascii 256)))
  (let ((card-data (unwrap! (map-get? gift-cards { card-id: card-id }) ERR_CARD_NOT_FOUND))
        (current-block stacks-block-height)
        (tx-count-data (default-to { count: u0 } (map-get? card-transaction-count { card-id: card-id })))
        (new-tx-index (get count tx-count-data)))

    ;; Validate redemption
    (asserts! (get is-active card-data) ERR_CARD_INACTIVE)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (>= (get current-balance card-data) amount) ERR_INSUFFICIENT_BALANCE)

    ;; Check if card has expired
    (match (get expires-at card-data)
      expires-block (asserts! (<= current-block expires-block) ERR_CARD_EXPIRED)
      true)

    ;; Check authorization (either recipient or issuer can redeem)
    (asserts! (or
      (is-eq tx-sender (get issuer card-data))
      (match (get recipient card-data)
        recipient (is-eq tx-sender recipient)
        (is-eq tx-sender (get issuer card-data)))) ERR_UNAUTHORIZED)

    ;; Calculate platform fee (only on redemption)
    (let ((platform-fee (/ (* amount (var-get platform-fee-rate)) u10000))
          (redemption-amount (- amount platform-fee))
          (new-balance (- (get current-balance card-data) amount)))

      ;; Transfer redemption amount to redeemer
      (try! (as-contract (stx-transfer? redemption-amount tx-sender tx-sender)))

      ;; Transfer platform fee to contract owner (if fee > 0)
      (if (> platform-fee u0)
        (try! (as-contract (stx-transfer? platform-fee tx-sender CONTRACT_OWNER)))
        true)

      ;; Update card balance
      (map-set gift-cards
        { card-id: card-id }
        (merge card-data { current-balance: new-balance }))

      ;; Record redemption transaction
      (map-set card-transactions
        { card-id: card-id, tx-index: new-tx-index }
        {
          transaction-type: "redemption",
          amount: amount,
          from: (some tx-sender),
          to: (some tx-sender),
          timestamp: current-block,
          description: description
        })

      ;; Update transaction count
      (map-set card-transaction-count
        { card-id: card-id }
        { count: (+ new-tx-index u1) })

      (ok { redeemed: redemption-amount, fee: platform-fee, remaining-balance: new-balance }))))

;; Transfer gift card to another recipient
(define-public (transfer-gift-card (card-id uint) (new-recipient principal))
  (let ((card-data (unwrap! (map-get? gift-cards { card-id: card-id }) ERR_CARD_NOT_FOUND))
        (current-block stacks-block-height)
        (tx-count-data (default-to { count: u0 } (map-get? card-transaction-count { card-id: card-id })))
        (new-tx-index (get count tx-count-data)))

    ;; Only issuer can transfer
    (asserts! (is-eq tx-sender (get issuer card-data)) ERR_UNAUTHORIZED)
    (asserts! (get is-active card-data) ERR_CARD_INACTIVE)

    ;; Check if card has expired
    (match (get expires-at card-data)
      expires-block (asserts! (<= current-block expires-block) ERR_CARD_EXPIRED)
      true)

    ;; Update recipient
    (map-set gift-cards
      { card-id: card-id }
      (merge card-data { recipient: (some new-recipient) }))

    ;; Record transfer transaction
    (map-set card-transactions
      { card-id: card-id, tx-index: new-tx-index }
      {
        transaction-type: "transfer",
        amount: u0,
        from: (get recipient card-data),
        to: (some new-recipient),
        timestamp: current-block,
        description: "Gift card transferred"
      })

    ;; Update transaction count
    (map-set card-transaction-count
      { card-id: card-id }
      { count: (+ new-tx-index u1) })

    ;; Update user tracking
    (update-user-card-tracking (get issuer card-data) (some new-recipient) card-id)

    (ok true)))

;; Deactivate gift card (only issuer)
(define-public (deactivate-gift-card (card-id uint))
  (let ((card-data (unwrap! (map-get? gift-cards { card-id: card-id }) ERR_CARD_NOT_FOUND)))

    ;; Only issuer can deactivate
    (asserts! (is-eq tx-sender (get issuer card-data)) ERR_UNAUTHORIZED)

    ;; Update card status
    (map-set gift-cards
      { card-id: card-id }
      (merge card-data { is-active: false }))

    ;; If there's remaining balance, refund to issuer
    (let ((remaining-balance (get current-balance card-data)))
      (if (> remaining-balance u0)
        (begin
          (try! (as-contract (stx-transfer? remaining-balance tx-sender (get issuer card-data))))
          (map-set gift-cards
            { card-id: card-id }
            (merge card-data { is-active: false, current-balance: u0 })))
        true))

    (ok true)))

;; Admin function to update platform fee rate
(define-public (set-platform-fee-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (<= new-rate u1000) ERR_INVALID_AMOUNT) ;; Max 10%
    (var-set platform-fee-rate new-rate)
    (ok true)))

;; Read-only Functions

;; Get gift card details
(define-read-only (get-gift-card (card-id uint))
  (map-get? gift-cards { card-id: card-id }))

;; Get gift card transaction history
(define-read-only (get-card-transaction (card-id uint) (tx-index uint))
  (map-get? card-transactions { card-id: card-id, tx-index: tx-index }))

;; Get transaction count for a card
(define-read-only (get-transaction-count (card-id uint))
  (default-to { count: u0 } (map-get? card-transaction-count { card-id: card-id })))

;; Check if gift card is valid and usable
(define-read-only (is-card-valid (card-id uint))
  (match (map-get? gift-cards { card-id: card-id })
    card-data
      (and
        (get is-active card-data)
        (> (get current-balance card-data) u0)
        (match (get expires-at card-data)
          expires-block (<= stacks-block-height expires-block)
          true))
    false))

;; Get user's issued cards
(define-read-only (get-user-issued-card (user principal) (index uint))
  (map-get? user-issued-cards { user: user, index: index }))

;; Get user's received cards
(define-read-only (get-user-received-card (user principal) (index uint))
  (map-get? user-received-cards { user: user, index: index }))

;; Get user card counts
(define-read-only (get-user-card-counts (user principal))
  (default-to { issued: u0, received: u0 } (map-get? user-card-counts { user: user })))

;; Get current card ID nonce
(define-read-only (get-card-id-nonce)
  (var-get card-id-nonce))

;; Get platform fee rate
(define-read-only (get-platform-fee-rate)
  (var-get platform-fee-rate))

;; Calculate redemption details including fees
(define-read-only (calculate-redemption (card-id uint) (amount uint))
  (match (map-get? gift-cards { card-id: card-id })
    card-data
      (let ((platform-fee (/ (* amount (var-get platform-fee-rate)) u10000))
            (redemption-amount (- amount platform-fee)))
        (ok {
          gross-amount: amount,
          platform-fee: platform-fee,
          net-amount: redemption-amount,
          sufficient-balance: (>= (get current-balance card-data) amount)
        }))
    ERR_CARD_NOT_FOUND))

;; Private Functions

;; Update user card tracking
(define-private (update-user-card-tracking (issuer principal) (recipient (optional principal)) (card-id uint))
  (let ((issuer-counts (default-to { issued: u0, received: u0 } (map-get? user-card-counts { user: issuer }))))

    ;; Update issuer tracking
    (map-set user-issued-cards
      { user: issuer, index: (get issued issuer-counts) }
      { card-id: card-id })

    (map-set user-card-counts
      { user: issuer }
      (merge issuer-counts { issued: (+ (get issued issuer-counts) u1) }))

    ;; Update recipient tracking if specified
    (match recipient
      recipient-addr
        (let ((recipient-counts (default-to { issued: u0, received: u0 } (map-get? user-card-counts { user: recipient-addr }))))
          (map-set user-received-cards
            { user: recipient-addr, index: (get received recipient-counts) }
            { card-id: card-id })

          (map-set user-card-counts
            { user: recipient-addr }
            (merge recipient-counts { received: (+ (get received recipient-counts) u1) })))
      true)))
