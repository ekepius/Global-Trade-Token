;; Global Trade Finance Platform
;; A decentralized platform for tokenizing international trade transactions
;; with automated escrow, multi-party verification, and secure payment release.
;; Enables exporters and importers to conduct cross-border trade with reduced
;; counterparty risk through smart contract-enforced payment guarantees and
;; milestone-based fund releases.

;; Error Constants
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-INSUFFICIENT-TOKEN-BALANCE (err u101))
(define-constant ERR-INVALID-TRANSACTION-AMOUNT (err u102))
(define-constant ERR-RESOURCE-NOT-FOUND (err u103))
(define-constant ERR-OPERATION-FORBIDDEN (err u104))
(define-constant ERR-TRADE-LIFECYCLE-VIOLATION (err u105))
(define-constant ERR-COLLATERAL-REQUIREMENT-NOT-MET (err u106))
(define-constant ERR-SHIPMENT-VERIFICATION-MISSING (err u107))
(define-constant ERR-PAYMENT-NOT-FINALIZED (err u108))
(define-constant ERR-INVALID-TRADE-STATUS (err u109))
(define-constant ERR-TRADE-ALREADY-COMPLETED (err u110))
(define-constant ERR-VERIFIER-NOT-AUTHORIZED (err u111))
(define-constant ERR-INVALID-PRINCIPAL (err u112))
(define-constant ERR-INVALID-STRING (err u113))

;; Trade Status Constants
(define-constant trade-status-pending u1)
(define-constant trade-status-shipped u2)
(define-constant trade-status-delivered u3)
(define-constant trade-status-paid u4)
(define-constant trade-status-finalized u5)
(define-constant trade-status-under-dispute u6)

;; Contract Configuration
(define-constant platform-administrator tx-sender)
(define-constant max-trades-per-user u100)

;; Token Definition
(define-fungible-token global-trade-finance-token)

;; State Variables
(define-data-var platform-token-name (string-ascii 64) "Global Trade Finance Token")
(define-data-var platform-token-symbol (string-ascii 32) "GTFT")
(define-data-var token-decimal-places uint u6)
(define-data-var metadata-resource-identifier (optional (string-utf8 256)) none)
(define-data-var circulating-token-supply uint u0)
(define-data-var total-trade-transactions uint u0)

;; Data Storage Maps
;; User account balances
(define-map user-token-balances 
  principal 
  uint
)

;; Trade transaction records
(define-map trade-transaction-registry
  uint
  {
    goods-exporter: principal,
    goods-importer: principal,
    transaction-value: uint,
    security-deposit-amount: uint,
    merchandise-details: (string-utf8 256),
    current-trade-status: uint,
    transaction-initiated-height: uint,
    transaction-completed-height: (optional uint),
    shipping-confirmation-received: bool,
    payment-transfer-completed: bool
  }
)

;; Authorized verification agents
(define-map authorized-verification-agents 
  principal 
  bool
)

;; User trade history tracking
(define-map participant-trade-history
  principal
  (list 100 uint)
)

;; Escrow holding accounts per trade
(define-map trade-escrow-holdings
  uint
  uint
)

;; Private Helper Functions
;; Validates that the provided amount is greater than zero
(define-private (validate-positive-amount (transaction-amount uint))
  (> transaction-amount u0)
)

;; Validates that a principal is not the zero address
(define-private (validate-principal (address principal))
  (not (is-eq address 'SP000000000000000000002Q6VF78))
)

;; Validates string is not empty
(define-private (validate-string (text (string-utf8 256)))
  (> (len text) u0)
)

;; Retrieves the token balance for a given account
(define-private (get-account-token-balance (account-holder principal))
  (default-to u0 (map-get? user-token-balances account-holder))
)

;; Updates the token balance for a given account
(define-private (update-account-balance (account-holder principal) (new-balance uint))
  (map-set user-token-balances account-holder new-balance)
)

;; Adds a trade ID to a participant's trade history
(define-private (add-trade-to-participant-history (participant principal) (trade-transaction-id uint))
  (let
    (
      (existing-trade-list (default-to (list) (map-get? participant-trade-history participant)))
    )
    (map-set participant-trade-history participant 
      (unwrap-panic (as-max-len? (append existing-trade-list trade-transaction-id) u100))
    )
  )
)

;; Read-Only Query Functions
(define-read-only (get-token-name)
  ;; Returns the name of the trade finance token
  (ok (var-get platform-token-name))
)

(define-read-only (get-token-symbol)
  ;; Returns the symbol of the trade finance token
  (ok (var-get platform-token-symbol))
)

(define-read-only (get-token-decimals)
  ;; Returns the number of decimal places for the token
  (ok (var-get token-decimal-places))
)

(define-read-only (get-user-balance (account-holder principal))
  ;; Returns the token balance of a specified account
  (ok (get-account-token-balance account-holder))
)

(define-read-only (get-circulating-supply)
  ;; Returns the total circulating supply of tokens
  (ok (var-get circulating-token-supply))
)

(define-read-only (get-metadata-uri)
  ;; Returns the metadata URI for token information
  (ok (var-get metadata-resource-identifier))
)

(define-read-only (fetch-trade-transaction-details (trade-transaction-id uint))
  ;; Returns complete details of a specific trade transaction
  (ok (map-get? trade-transaction-registry trade-transaction-id))
)

(define-read-only (get-total-trades-count)
  ;; Returns the total number of trade transactions created
  (ok (var-get total-trade-transactions))
)

(define-read-only (check-verification-agent-status (agent-address principal))
  ;; Checks if an address is an authorized verification agent
  (ok (default-to false (map-get? authorized-verification-agents agent-address)))
)

(define-read-only (fetch-participant-trade-history (participant-address principal))
  ;; Returns the list of trade IDs associated with a participant
  (ok (default-to (list) (map-get? participant-trade-history participant-address)))
)

(define-read-only (get-trade-escrow-amount (trade-transaction-id uint))
  ;; Returns the amount held in escrow for a specific trade
  (ok (default-to u0 (map-get? trade-escrow-holdings trade-transaction-id)))
)

;; Token Management Functions
(define-public (execute-token-transfer 
  (transfer-amount uint) 
  (sender-address principal) 
  (recipient-address principal) 
  (transaction-memo (optional (buff 34))))
  ;; Transfers tokens from sender to recipient with optional memo
  (let
    (
      (sender-current-balance (get-account-token-balance sender-address))
      (recipient-current-balance (get-account-token-balance recipient-address))
    )
    (asserts! (validate-positive-amount transfer-amount) ERR-INVALID-TRANSACTION-AMOUNT)
    (asserts! (is-eq tx-sender sender-address) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (>= sender-current-balance transfer-amount) ERR-INSUFFICIENT-TOKEN-BALANCE)
    (asserts! (validate-principal recipient-address) ERR-INVALID-PRINCIPAL)
    (asserts! (not (is-eq sender-address recipient-address)) ERR-OPERATION-FORBIDDEN)
    
    (try! (ft-transfer? global-trade-finance-token transfer-amount sender-address recipient-address))
    (update-account-balance sender-address (- sender-current-balance transfer-amount))
    (update-account-balance recipient-address (+ recipient-current-balance transfer-amount))
    
    (print {
      notification: "token-transfer-executed", 
      from: sender-address, 
      to: recipient-address, 
      amount: transfer-amount, 
      memo: transaction-memo
    })
    (ok true)
  )
)

(define-public (mint-new-tokens (mint-amount uint) (recipient-address principal))
  ;; Creates new tokens and assigns them to recipient (administrator only)
  (let
    (
      (recipient-current-balance (get-account-token-balance recipient-address))
    )
    (asserts! (is-eq tx-sender platform-administrator) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-positive-amount mint-amount) ERR-INVALID-TRANSACTION-AMOUNT)
    (asserts! (validate-principal recipient-address) ERR-INVALID-PRINCIPAL)
    
    (try! (ft-mint? global-trade-finance-token mint-amount recipient-address))
    (update-account-balance recipient-address (+ recipient-current-balance mint-amount))
    (var-set circulating-token-supply (+ (var-get circulating-token-supply) mint-amount))
    
    (print {
      notification: "tokens-minted", 
      recipient: recipient-address, 
      amount: mint-amount
    })
    (ok true)
  )
)

(define-public (burn-existing-tokens (burn-amount uint) (token-holder principal))
  ;; Destroys tokens from a specified account (administrator only)
  (let
    (
      (holder-current-balance (get-account-token-balance token-holder))
    )
    (asserts! (is-eq tx-sender platform-administrator) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-positive-amount burn-amount) ERR-INVALID-TRANSACTION-AMOUNT)
    (asserts! (>= holder-current-balance burn-amount) ERR-INSUFFICIENT-TOKEN-BALANCE)
    
    (try! (ft-burn? global-trade-finance-token burn-amount token-holder))
    (update-account-balance token-holder (- holder-current-balance burn-amount))
    (var-set circulating-token-supply (- (var-get circulating-token-supply) burn-amount))
    
    (print {
      notification: "tokens-burned", 
      holder: token-holder, 
      amount: burn-amount
    })
    (ok true)
  )
)

;; Trade Transaction Management
(define-public (create-trade-transaction 
  (importer-address principal) 
  (payment-amount uint) 
  (collateral-amount uint) 
  (product-description (string-utf8 256)))
  ;; Creates a new trade transaction between exporter and importer
  (let
    (
      (new-trade-id (+ (var-get total-trade-transactions) u1))
      (exporter-balance (get-account-token-balance tx-sender))
    )
    (asserts! (validate-positive-amount payment-amount) ERR-INVALID-TRANSACTION-AMOUNT)
    (asserts! (validate-positive-amount collateral-amount) ERR-INVALID-TRANSACTION-AMOUNT)
    (asserts! (>= exporter-balance collateral-amount) ERR-INSUFFICIENT-TOKEN-BALANCE)
    (asserts! (validate-principal importer-address) ERR-INVALID-PRINCIPAL)
    (asserts! (not (is-eq tx-sender importer-address)) ERR-OPERATION-FORBIDDEN)
    (asserts! (validate-string product-description) ERR-INVALID-STRING)
    
    ;; Lock collateral in escrow
    (update-account-balance tx-sender (- exporter-balance collateral-amount))
    (map-set trade-escrow-holdings new-trade-id collateral-amount)
    
    ;; Create trade record
    (map-set trade-transaction-registry new-trade-id {
      goods-exporter: tx-sender,
      goods-importer: importer-address,
      transaction-value: payment-amount,
      security-deposit-amount: collateral-amount,
      merchandise-details: product-description,
      current-trade-status: trade-status-pending,
      transaction-initiated-height: stacks-block-height,
      transaction-completed-height: none,
      shipping-confirmation-received: false,
      payment-transfer-completed: false
    })
    
    ;; Update trade history
    (add-trade-to-participant-history tx-sender new-trade-id)
    (add-trade-to-participant-history importer-address new-trade-id)
    
    (var-set total-trade-transactions new-trade-id)
    
    (print {
      notification: "trade-created", 
      trade-id: new-trade-id, 
      exporter: tx-sender, 
      importer: importer-address,
      value: payment-amount
    })
    (ok new-trade-id)
  )
)

(define-public (confirm-shipment-dispatch (trade-transaction-id uint))
  ;; Verification agent confirms goods have been shipped
  (let
    (
      (trade-record (unwrap! (map-get? trade-transaction-registry trade-transaction-id) 
        ERR-RESOURCE-NOT-FOUND))
    )
    (asserts! (default-to false (map-get? authorized-verification-agents tx-sender)) 
      ERR-VERIFIER-NOT-AUTHORIZED)
    (asserts! (is-eq (get current-trade-status trade-record) trade-status-pending) 
      ERR-TRADE-LIFECYCLE-VIOLATION)
    
    (map-set trade-transaction-registry trade-transaction-id
      (merge trade-record {
        current-trade-status: trade-status-shipped,
        shipping-confirmation-received: true
      })
    )
    
    (print {
      notification: "shipment-confirmed", 
      trade-id: trade-transaction-id, 
      verified-by: tx-sender
    })
    (ok true)
  )
)

(define-public (acknowledge-goods-delivery (trade-transaction-id uint))
  ;; Importer confirms receipt of goods
  (let
    (
      (trade-record (unwrap! (map-get? trade-transaction-registry trade-transaction-id) 
        ERR-RESOURCE-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get goods-importer trade-record)) 
      ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-trade-status trade-record) trade-status-shipped) 
      ERR-TRADE-LIFECYCLE-VIOLATION)
    (asserts! (get shipping-confirmation-received trade-record) 
      ERR-SHIPMENT-VERIFICATION-MISSING)
    
    (map-set trade-transaction-registry trade-transaction-id
      (merge trade-record {
        current-trade-status: trade-status-delivered
      })
    )
    
    (print {
      notification: "delivery-acknowledged", 
      trade-id: trade-transaction-id, 
      importer: tx-sender
    })
    (ok true)
  )
)

(define-public (execute-payment-release (trade-transaction-id uint))
  ;; Releases payment to exporter and returns security deposit
  (let
    (
      (trade-record (unwrap! (map-get? trade-transaction-registry trade-transaction-id) 
        ERR-RESOURCE-NOT-FOUND))
      (importer-current-balance (get-account-token-balance (get goods-importer trade-record)))
      (exporter-current-balance (get-account-token-balance (get goods-exporter trade-record)))
      (escrowed-security-deposit (default-to u0 
        (map-get? trade-escrow-holdings trade-transaction-id)))
    )
    (asserts! (is-eq tx-sender (get goods-importer trade-record)) 
      ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-trade-status trade-record) trade-status-delivered) 
      ERR-TRADE-LIFECYCLE-VIOLATION)
    (asserts! (>= importer-current-balance (get transaction-value trade-record)) 
      ERR-INSUFFICIENT-TOKEN-BALANCE)
    
    ;; Transfer payment from importer to exporter
    (update-account-balance (get goods-importer trade-record) 
      (- importer-current-balance (get transaction-value trade-record)))
    (update-account-balance (get goods-exporter trade-record) 
      (+ exporter-current-balance (get transaction-value trade-record)))
    
    ;; Return security deposit to exporter
    (update-account-balance (get goods-exporter trade-record) 
      (+ (+ exporter-current-balance (get transaction-value trade-record)) 
         escrowed-security-deposit))
    (map-delete trade-escrow-holdings trade-transaction-id)
    
    (map-set trade-transaction-registry trade-transaction-id
      (merge trade-record {
        current-trade-status: trade-status-paid,
        payment-transfer-completed: true
      })
    )
    
    (print {
      notification: "payment-released", 
      trade-id: trade-transaction-id, 
      amount: (get transaction-value trade-record)
    })
    (ok true)
  )
)

(define-public (complete-trade-transaction (trade-transaction-id uint))
  ;; Marks trade as finalized and complete
  (let
    (
      (trade-record (unwrap! (map-get? trade-transaction-registry trade-transaction-id) 
        ERR-RESOURCE-NOT-FOUND))
    )
    (asserts! (or (is-eq tx-sender (get goods-exporter trade-record)) 
      (is-eq tx-sender (get goods-importer trade-record))) 
      ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-trade-status trade-record) trade-status-paid) 
      ERR-TRADE-LIFECYCLE-VIOLATION)
    (asserts! (get payment-transfer-completed trade-record) 
      ERR-PAYMENT-NOT-FINALIZED)
    
    (map-set trade-transaction-registry trade-transaction-id
      (merge trade-record {
        current-trade-status: trade-status-finalized,
        transaction-completed-height: (some stacks-block-height)
      })
    )
    
    (print {
      notification: "trade-finalized", 
      trade-id: trade-transaction-id, 
      completed-by: tx-sender
    })
    (ok true)
  )
)

(define-public (initiate-trade-dispute (trade-transaction-id uint))
  ;; Raises a dispute flag on an active trade
  (let
    (
      (trade-record (unwrap! (map-get? trade-transaction-registry trade-transaction-id) 
        ERR-RESOURCE-NOT-FOUND))
    )
    (asserts! (or (is-eq tx-sender (get goods-exporter trade-record)) 
      (is-eq tx-sender (get goods-importer trade-record))) 
      ERR-UNAUTHORIZED-ACCESS)
    (asserts! (< (get current-trade-status trade-record) trade-status-paid) 
      ERR-TRADE-ALREADY-COMPLETED)
    
    (map-set trade-transaction-registry trade-transaction-id
      (merge trade-record {
        current-trade-status: trade-status-under-dispute
      })
    )
    
    (print {
      notification: "dispute-initiated", 
      trade-id: trade-transaction-id, 
      initiated-by: tx-sender
    })
    (ok true)
  )
)

;; Platform Administration Functions
(define-public (register-verification-agent (agent-address principal))
  ;; Adds a new authorized verification agent (administrator only)
  (begin
    (asserts! (is-eq tx-sender platform-administrator) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-principal agent-address) ERR-INVALID-PRINCIPAL)
    (asserts! (not (is-eq agent-address platform-administrator)) ERR-OPERATION-FORBIDDEN)
    (map-set authorized-verification-agents agent-address true)
    (print {
      notification: "verification-agent-registered", 
      agent: agent-address
    })
    (ok true)
  )
)

(define-public (revoke-verification-agent (agent-address principal))
  ;; Removes a verification agent's authorization (administrator only)
  (begin
    (asserts! (is-eq tx-sender platform-administrator) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-principal agent-address) ERR-INVALID-PRINCIPAL)
    (map-delete authorized-verification-agents agent-address)
    (print {
      notification: "verification-agent-revoked", 
      agent: agent-address
    })
    (ok true)
  )
)

(define-public (update-token-metadata-uri (new-metadata-uri (string-utf8 256)))
  ;; Updates the metadata URI for the token (administrator only)
  (begin
    (asserts! (is-eq tx-sender platform-administrator) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-string new-metadata-uri) ERR-INVALID-STRING)
    (var-set metadata-resource-identifier (some new-metadata-uri))
    (print {
      notification: "metadata-uri-updated", 
      uri: new-metadata-uri
    })
    (ok true)
  )
)

;; Emergency Recovery Functions
(define-public (emergency-escrow-release (trade-transaction-id uint))
  ;; Releases escrowed funds in case of dispute (administrator only)
  (let
    (
      (trade-record (unwrap! (map-get? trade-transaction-registry trade-transaction-id) 
        ERR-RESOURCE-NOT-FOUND))
      (escrowed-amount (default-to u0 (map-get? trade-escrow-holdings trade-transaction-id)))
      (exporter-current-balance (get-account-token-balance (get goods-exporter trade-record)))
    )
    (asserts! (is-eq tx-sender platform-administrator) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-trade-status trade-record) trade-status-under-dispute) 
      ERR-INVALID-TRADE-STATUS)
    
    ;; Return security deposit to exporter
    (update-account-balance (get goods-exporter trade-record) 
      (+ exporter-current-balance escrowed-amount))
    (map-delete trade-escrow-holdings trade-transaction-id)
    
    (print {
      notification: "emergency-escrow-released", 
      trade-id: trade-transaction-id, 
      amount: escrowed-amount
    })
    (ok true)
  )
)

;; Contract Initialization
(begin
  (map-set authorized-verification-agents platform-administrator true)
  (print {
    notification: "platform-initialized", 
    administrator: platform-administrator,
    token-name: "Global Trade Finance Token",
    token-symbol: "GTFT"
  })
)