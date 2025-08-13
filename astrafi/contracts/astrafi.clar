;; DeFi Lending Protocol
;; Allows users to lend and borrow assets with dynamic interest rates
;; based on utilization rates, with liquidation mechanisms to manage risk

;; Define SIP-010 fungible token trait
;; Note: In a real deployment, you would use the actual SIP-010 contract address
;; This example uses a placeholder principal that should be replaced with the actual deployed contract
(define-trait token-trait
  (
    ;; Transfer from the caller to a new principal
    (transfer (uint principal principal (optional (buff 256))) (response bool uint))
    
    ;; Get the token balance of the specified principal
    (get-balance (principal) (response uint uint))
    
    ;; Get the total supply of the token
    (get-total-supply () (response uint uint))
    
    ;; Get the token name
    (get-name () (response (string-ascii 32) uint))
    
    ;; Get the token symbol
    (get-symbol () (response (string-ascii 32) uint))
    
    ;; Get the token decimals
    (get-decimals () (response uint uint))
    
    ;; Get the URI for token metadata
    (get-token-uri () (response (optional (string-utf8 256)) uint))
  ))

;; Contract owner
(define-data-var protocol-owner principal tx-sender)

;; Constants
(define-constant ERR-NOT-AUTHORIZED u1000)
(define-constant ERR-INVALID-PARAMETER u1001)
(define-constant ERR-ASSET-NOT-FOUND u1002)
(define-constant ERR-MARKET-NOT-ACTIVE u1003)
(define-constant ERR-INVALID-TOKEN-CONTRACT u1004)
(define-constant ERR-AMOUNT-ZERO u1005)
(define-constant ERR-TRANSFER-FAILED u1006)
(define-constant ERR-INSUFFICIENT-BALANCE u1007)
(define-constant ERR-HEALTH-FACTOR-VIOLATION u1008)
(define-constant ERR-NO-BORROW-BALANCE u1009)
(define-constant ERR-NO-SUPPLY-BALANCE u1010)
(define-constant ERR-POSITION-NOT-LIQUIDATABLE u1011)
(define-constant ERR-ASSET-NOT-COLLATERAL u1012)
(define-constant ERR-INSUFFICIENT-COLLATERAL u1013)
(define-constant ERR-REPAY-AMOUNT-EXCEEDS-BORROW u1014)
(define-constant ERR-COLLATERAL-FACTOR-TOO-HIGH u1015)
(define-constant ERR-RESERVE-FACTOR-TOO-HIGH u1016)
(define-constant ERR-INVALID-LIQUIDATION-INCENTIVE u1017)
(define-constant ERR-INVALID-UTILIZATION u1018)

;; Supported asset details
(define-map approved-assets
  { token-id: uint }
  {
    title: (string-ascii 32),
    contract-address: principal,
    enabled: bool,
    backing-factor: uint,  ;; Out of 10000 (e.g., 7500 = 75%)
    protocol-factor: uint,     ;; Out of 10000 (e.g., 1000 = 10%)
    bonus-incentive: uint,  ;; Out of 10000 (e.g., 1100 = 110%)
    minimum-rate: uint,          ;; Base interest rate (out of 10000)
    rate-multiplier: uint,         ;; Rate multiplier for utilization (out of 10000)
    surge-multiplier: uint,    ;; Jump multiplier after optimal utilization
    target-utilization: uint,;; Optimal utilization rate (out of 10000)
    aggregate-supplied: uint,
    aggregate-borrowed: uint,
    previous-accrual-timestamp: uint
  })

;; Market tokens (represents share of the lending pool)
(define-map pool-tokens
  { token-id: uint }
  {
    title: (string-ascii 45),
    ticker: (string-ascii 33),
    precision: uint,
    metadata-uri: (optional (string-utf8 256)),
    circulating-supply: uint
  })

;; User balances of market tokens
(define-map account-supplies
  { token-id: uint, account: principal }
  {
    amount: uint,  ;; Market token balance
    collateral-enabled: bool  ;; Whether this asset is used as collateral
  })

;; User borrows
(define-map account-borrows
  { token-id: uint, account: principal }
  {
    amount: uint,  ;; Amount borrowed plus accrued interest
    rate-index: uint  ;; Interest index at time of borrow
  })

;; Interest rate model data
(define-map rate-model-data
  { token-id: uint }
  {
    cumulative-index: uint,  ;; Cumulative interest index (starts at 1e18)
    current-rate: uint,  ;; Current interest rate per block (out of 10000)
    previous-update-timestamp: uint  ;; Last timestamp interest was accrued
  })

;; Price oracles for assets
(define-map pricing-oracles
  { token-id: uint }
  {
    oracle-address: principal,
    scaling-factor: uint,  ;; To normalize decimal places
    cached-price: uint,
    cached-update-timestamp: uint
  })

;; Protocol configuration
(define-data-var system-fee-recipient principal tx-sender)
(define-data-var liquidation-penalty-percentage uint u300)  ;; 3%
(define-data-var system-fee-percentage uint u1000)    ;; 10%
(define-data-var minimum-health-factor uint u10000)         ;; 1.0 (scaled by 10000)
(define-data-var liquidation-limit uint u8500)      ;; 85%
(define-data-var next-token-id uint u0)

;; Authorization check
(define-private (is-protocol-owner)
  (is-eq tx-sender (var-get protocol-owner)))

;; Helper function to get the minimum of two uints
(define-private (min-uint (a uint) (b uint))
  (if (<= a b) a b))

;; Validate asset ID
(define-private (is-valid-token-id (token-id uint))
  (is-some (map-get? approved-assets { token-id: token-id })))

;; Validate uint is within range
(define-private (is-within-range (value uint) (min uint) (max uint))
  (and (>= value min) (<= value max)))

;; Validate string length
(define-private (is-valid-string-length (str (string-ascii 32)) (min uint) (max uint))
  (<= (len str) max))

;; Initialize a new lending market for an asset
(define-public (initialize-market
                (contract-address principal)
                (title (string-ascii 32))
                (backing-factor uint)
                (protocol-factor uint)
                (bonus-incentive uint)
                (minimum-rate uint)
                (rate-multiplier uint)
                (surge-multiplier uint)
                (target-utilization uint))
  (begin
    ;; Authorize
    (asserts! (is-protocol-owner) (err ERR-NOT-AUTHORIZED))
    
    ;; Validate parameters
    (asserts! (is-valid-string-length title u1 u32) (err ERR-INVALID-PARAMETER))
    (asserts! (not (is-eq contract-address (as-contract tx-sender))) (err ERR-INVALID-PARAMETER))
    (asserts! (< backing-factor u10000) (err ERR-COLLATERAL-FACTOR-TOO-HIGH))
    (asserts! (< protocol-factor u5000) (err ERR-RESERVE-FACTOR-TOO-HIGH))
    (asserts! (> bonus-incentive u10000) (err ERR-INVALID-LIQUIDATION-INCENTIVE))
    (asserts! (< target-utilization u10000) (err ERR-INVALID-UTILIZATION))
    (asserts! (is-within-range minimum-rate u0 u10000) (err ERR-INVALID-PARAMETER))
    (asserts! (is-within-range rate-multiplier u0 u100000) (err ERR-INVALID-PARAMETER))
    (asserts! (is-within-range surge-multiplier u0 u1000000) (err ERR-INVALID-PARAMETER))
    
    (let
      ((token-id (var-get next-token-id))
       (validated-title (if (> (len title) u0) title "Unnamed Asset")))
      
      ;; Create the asset record
      (map-set approved-assets
        { token-id: token-id }
        {
          title: validated-title,
          contract-address: contract-address,
          enabled: true,
          backing-factor: backing-factor,
          protocol-factor: protocol-factor,
          bonus-incentive: bonus-incentive,
          minimum-rate: minimum-rate,
          rate-multiplier: rate-multiplier,
          surge-multiplier: surge-multiplier,
          target-utilization: target-utilization,
          aggregate-supplied: u0,
          aggregate-borrowed: u0,
          previous-accrual-timestamp: block-height
        }
      )
      
      ;; Initialize market tokens
      (map-set pool-tokens
        { token-id: token-id }
        {
          title: (concat validated-title " Market Token"),
          ticker: (concat "m" validated-title),
          precision: u8,
          metadata-uri: none,
          circulating-supply: u0
        }
      )
      
      ;; Initialize interest rate model
      (map-set rate-model-data
        { token-id: token-id }
        {
          cumulative-index: u1000000000000000000,  ;; 1e18
          current-rate: minimum-rate,
          previous-update-timestamp: block-height
        }
      )
      
      ;; Increment asset ID counter
      (var-set next-token-id (+ token-id u1))
      
      (ok token-id)
    )
  ))

;; Supply assets to the protocol
(define-public (supply-asset (token-id uint) (contract-address <token-trait>) (quantity uint))
  (begin
    ;; Validate asset ID
    (asserts! (is-valid-token-id token-id) (err ERR-ASSET-NOT-FOUND))
    
    (let
      ((token-info (unwrap! (map-get? approved-assets { token-id: token-id }) (err ERR-ASSET-NOT-FOUND)))
       (pool-token (unwrap! (map-get? pool-tokens { token-id: token-id }) (err ERR-ASSET-NOT-FOUND)))
       (account-balance (default-to { amount: u0, collateral-enabled: false }
                        (map-get? account-supplies { token-id: token-id, account: tx-sender }))))
      
      ;; Validate
      (asserts! (get enabled token-info) (err ERR-MARKET-NOT-ACTIVE))
      (asserts! (is-eq (contract-of contract-address) (get contract-address token-info)) (err ERR-INVALID-TOKEN-CONTRACT))
      (asserts! (> quantity u0) (err ERR-AMOUNT-ZERO))
      
      ;; Accrue interest
      (try! (accrue-interest token-id))
      
      ;; Calculate market tokens to mint
      (let
        ((conversion-rate (calculate-exchange-rate token-id))
         (mint-quantity (if (is-eq (get circulating-supply pool-token) u0)
                        quantity
                        (/ (* quantity u1000000000000000000) conversion-rate))))
        
        ;; Transfer tokens from user to protocol
        ;; Unwrap the result to standardize the error handling
        (unwrap! (contract-call? contract-address transfer quantity tx-sender (as-contract tx-sender) none) (err ERR-TRANSFER-FAILED))
        
        ;; Update market state
        (map-set approved-assets
          { token-id: token-id }
          (merge token-info { aggregate-supplied: (+ (get aggregate-supplied token-info) quantity) })
        )
        
        ;; Update market token supply
        (map-set pool-tokens
          { token-id: token-id }
          (merge pool-token { circulating-supply: (+ (get circulating-supply pool-token) mint-quantity) })
        )
        
        ;; Update user supply balance
        (map-set account-supplies
          { token-id: token-id, account: tx-sender }
          {
            amount: (+ (get amount account-balance) mint-quantity),
            collateral-enabled: true
          }
        )
        
        (ok mint-quantity)
      )
    )
  ))

;; Withdraw supplied assets
(define-public (withdraw-asset (token-id uint) (contract-address <token-trait>) (quantity uint))
  (begin
    ;; Validate asset ID
    (asserts! (is-valid-token-id token-id) (err ERR-ASSET-NOT-FOUND))
    
    (let
      ((token-info (unwrap! (map-get? approved-assets { token-id: token-id }) (err ERR-ASSET-NOT-FOUND)))
       (pool-token (unwrap! (map-get? pool-tokens { token-id: token-id }) (err ERR-ASSET-NOT-FOUND)))
       (account-balance (unwrap! (map-get? account-supplies { token-id: token-id, account: tx-sender })
                              (err ERR-NO-SUPPLY-BALANCE))))
      
      ;; Validate
      (asserts! (get enabled token-info) (err ERR-MARKET-NOT-ACTIVE))
      (asserts! (is-eq (contract-of contract-address) (get contract-address token-info)) (err ERR-INVALID-TOKEN-CONTRACT))
      (asserts! (> quantity u0) (err ERR-AMOUNT-ZERO))
      
      ;; Accrue interest
      (try! (accrue-interest token-id))
      
      ;; Calculate tokens to withdraw
      (let
        ((conversion-rate (calculate-exchange-rate token-id))
         (tokens-to-burn (/ (* quantity u1000000000000000000) conversion-rate)))
        
        ;; Validate sufficient balance
        (asserts! (<= tokens-to-burn (get amount account-balance)) (err ERR-INSUFFICIENT-BALANCE))
        
        ;; Check that withdrawal maintains health factor
        (asserts! (or (not (get collateral-enabled account-balance))
                     (>= (get-health-factor tx-sender) (var-get minimum-health-factor)))
                  (err ERR-HEALTH-FACTOR-VIOLATION))
        
        ;; Update market state
        (map-set approved-assets
          { token-id: token-id }
          (merge token-info { aggregate-supplied: (- (get aggregate-supplied token-info) quantity) })
        )
        
        ;; Update market token supply
        (map-set pool-tokens
          { token-id: token-id }
          (merge pool-token { circulating-supply: (- (get circulating-supply pool-token) tokens-to-burn) })
        )
        
        ;; Update user supply balance
        (map-set account-supplies
          { token-id: token-id, account: tx-sender }
          {
            amount: (- (get amount account-balance) tokens-to-burn),
            collateral-enabled: (get collateral-enabled account-balance)
          }
        )
        
        ;; Transfer tokens to user
        (as-contract (unwrap! (contract-call? contract-address transfer quantity tx-sender tx-sender none) (err ERR-TRANSFER-FAILED)))
        
        (ok quantity)
      )
    )
  ))

;; Toggle whether an asset is used as collateral
(define-public (toggle-collateral (token-id uint))
  (begin
    ;; Validate asset ID
    (asserts! (is-valid-token-id token-id) (err ERR-ASSET-NOT-FOUND))
    
    (let
      ((account-balance (unwrap! (map-get? account-supplies { token-id: token-id, account: tx-sender })
                              (err ERR-NO-SUPPLY-BALANCE)))
       (current-status (get collateral-enabled account-balance)))
      
      ;; If turning off collateral, check if it would violate health factor
      (if (and current-status (> (get amount account-balance) u0))
          (asserts! (>= (simulate-health-factor-without-collateral tx-sender token-id)
                        (var-get minimum-health-factor))
                    (err ERR-HEALTH-FACTOR-VIOLATION))
          true)
      
      ;; Update collateral status
      (map-set account-supplies
        { token-id: token-id, account: tx-sender }
        (merge account-balance { collateral-enabled: (not current-status) })
      )
      
      (ok (not current-status))
    )
  ))

;; Borrow assets from the protocol
(define-public (borrow-asset (token-id uint) (contract-address <token-trait>) (quantity uint))
  (begin
    ;; Validate asset ID
    (asserts! (is-valid-token-id token-id) (err ERR-ASSET-NOT-FOUND))
    
    (let
      ((token-info (unwrap! (map-get? approved-assets { token-id: token-id }) (err ERR-ASSET-NOT-FOUND)))
       (rate-data (unwrap! (map-get? rate-model-data { token-id: token-id })
                              (err ERR-ASSET-NOT-FOUND)))
       (borrow-balance (default-to { amount: u0, rate-index: (get cumulative-index rate-data) }
                      (map-get? account-borrows { token-id: token-id, account: tx-sender })))
       (borrow-quantity quantity))
      
      ;; Validate
      (asserts! (get enabled token-info) (err ERR-MARKET-NOT-ACTIVE))
      (asserts! (is-eq (contract-of contract-address) (get contract-address token-info)) (err ERR-INVALID-TOKEN-CONTRACT))
      (asserts! (> quantity u0) (err ERR-AMOUNT-ZERO))
      (asserts! (<= quantity (get-borrowing-capacity tx-sender token-id))
                (err ERR-INSUFFICIENT-COLLATERAL))
      
      ;; Accrue interest
      (try! (accrue-interest token-id))
      
      ;; Update borrow balance with accrued interest
      (let
        ((accrued-balance (/ (* (get amount borrow-balance) (get cumulative-index rate-data))
                           (get rate-index borrow-balance)))
         (new-balance (+ accrued-balance borrow-quantity)))
        
        ;; Update user borrow balance
        (map-set account-borrows
          { token-id: token-id, account: tx-sender }
          {
            amount: new-balance,
            rate-index: (get cumulative-index rate-data)
          }
        )
        
        ;; Update market state
        (map-set approved-assets
          { token-id: token-id }
          (merge token-info { aggregate-borrowed: (+ (get aggregate-borrowed token-info) borrow-quantity) })
        )
        
        ;; Check health factor after borrow
        (asserts! (>= (get-health-factor tx-sender) (var-get minimum-health-factor))
                  (err ERR-HEALTH-FACTOR-VIOLATION))
        
        ;; Transfer tokens to borrower
        (as-contract (unwrap! (contract-call? contract-address transfer borrow-quantity tx-sender tx-sender none) (err ERR-TRANSFER-FAILED)))
        
        (ok borrow-quantity)
      )
    )
  ))

;; Repay borrowed assets
(define-public (repay-borrow (token-id uint) (contract-address <token-trait>) (quantity uint))
  (begin
    ;; Validate asset ID
    (asserts! (is-valid-token-id token-id) (err ERR-ASSET-NOT-FOUND))
    
    (let
      ((token-info (unwrap! (map-get? approved-assets { token-id: token-id }) (err ERR-ASSET-NOT-FOUND)))
       (rate-data (unwrap! (map-get? rate-model-data { token-id: token-id })
                              (err ERR-ASSET-NOT-FOUND)))
       (borrow-balance (unwrap! (map-get? account-borrows { token-id: token-id, account: tx-sender })
                              (err ERR-NO-BORROW-BALANCE))))
      
      ;; Validate
      (asserts! (get enabled token-info) (err ERR-MARKET-NOT-ACTIVE))
      (asserts! (is-eq (contract-of contract-address) (get contract-address token-info)) (err ERR-INVALID-TOKEN-CONTRACT))
      (asserts! (> quantity u0) (err ERR-AMOUNT-ZERO))
      
      ;; Accrue interest
      (try! (accrue-interest token-id))
      
      ;; Calculate current borrow balance with accrued interest
      (let
        ((current-borrow-balance (/ (* (get amount borrow-balance) (get cumulative-index rate-data))
                                  (get rate-index borrow-balance)))
         (repay-quantity (min-uint quantity current-borrow-balance)))
        
        ;; Transfer tokens from user to protocol
        (unwrap! (contract-call? contract-address transfer repay-quantity tx-sender (as-contract tx-sender) none) (err ERR-TRANSFER-FAILED))
        
        ;; Update user borrow balance
        (map-set account-borrows
          { token-id: token-id, account: tx-sender }
          {
            amount: (- current-borrow-balance repay-quantity),
            rate-index: (get cumulative-index rate-data)
          }
        )
        
        ;; Update market state
        (map-set approved-assets
          { token-id: token-id }
          (merge token-info { aggregate-borrowed: (- (get aggregate-borrowed token-info) repay-quantity) })
        )
        
        (ok repay-quantity)
      )
    )
  ))

;; Liquidate an unhealthy position
(define-public (liquidate
                (debtor principal)
                (repay-token-id uint)
                (repay-contract <token-trait>)
                (collateral-token-id uint)
                (repay-quantity uint))
  (begin
    ;; Validate asset IDs
    (asserts! (is-valid-token-id repay-token-id) (err ERR-ASSET-NOT-FOUND))
    (asserts! (is-valid-token-id collateral-token-id) (err ERR-ASSET-NOT-FOUND))
    (asserts! (not (is-eq debtor tx-sender)) (err ERR-INVALID-PARAMETER))
    (asserts! (> repay-quantity u0) (err ERR-AMOUNT-ZERO))
    
    (let
      ((debtor-health (get-health-factor debtor))
       (repay-token-info (unwrap! (map-get? approved-assets { token-id: repay-token-id })
                            (err ERR-ASSET-NOT-FOUND)))
       (collateral-token-info (unwrap! (map-get? approved-assets { token-id: collateral-token-id })
                                 (err ERR-ASSET-NOT-FOUND)))
       (borrow-balance (unwrap! (map-get? account-borrows { token-id: repay-token-id, account: debtor })
                              (err ERR-NO-BORROW-BALANCE)))
       (collateral-balance (unwrap! (map-get? account-supplies
                                   { token-id: collateral-token-id, account: debtor })
                                 (err ERR-NO-SUPPLY-BALANCE))))
      
      ;; Validate
      (asserts! (< debtor-health (var-get minimum-health-factor))
                (err ERR-POSITION-NOT-LIQUIDATABLE))
      (asserts! (get collateral-enabled collateral-balance)
                (err ERR-ASSET-NOT-COLLATERAL))
      (asserts! (is-eq (contract-of repay-contract) (get contract-address repay-token-info))
                (err ERR-INVALID-TOKEN-CONTRACT))
      
      ;; Accrue interest for both assets
      (try! (accrue-interest repay-token-id))
      (try! (accrue-interest collateral-token-id))
      
      ;; Calculate current borrow balance with accrued interest
      (let
        ((rate-data (unwrap-panic (map-get? rate-model-data { token-id: repay-token-id })))
         (current-borrow-balance (/ (* (get amount borrow-balance) (get cumulative-index rate-data))
                                  (get rate-index borrow-balance)))
         (max-repay (/ (* current-borrow-balance u5000) u10000))  ;; 50% of the debt
         (actual-repay-quantity (min-uint repay-quantity max-repay))
         
         ;; Calculate collateral to seize
         (repay-price (get-asset-price repay-token-id))
         (collateral-price (get-asset-price collateral-token-id))
         (bonus-incentive (get bonus-incentive collateral-token-info))
         (collateral-quantity (/ (* (* actual-repay-quantity repay-price) bonus-incentive)
                             (* collateral-price u10000)))
         
         ;; Convert collateral amount to market tokens
         (conversion-rate (calculate-exchange-rate collateral-token-id))
         (market-tokens-to-seize (/ (* collateral-quantity u1000000000000000000) conversion-rate)))
        
        ;; Validate sufficient balances
        (asserts! (<= actual-repay-quantity current-borrow-balance)
                  (err ERR-REPAY-AMOUNT-EXCEEDS-BORROW))
        (asserts! (<= market-tokens-to-seize (get amount collateral-balance))
                  (err ERR-INSUFFICIENT-COLLATERAL))
        
        ;; Transfer repay tokens from liquidator to protocol
        (unwrap! (contract-call? repay-contract transfer actual-repay-quantity tx-sender (as-contract tx-sender) none) (err ERR-TRANSFER-FAILED))
        
        ;; Update borrower's borrow balance
        (map-set account-borrows
          { token-id: repay-token-id, account: debtor }
          {
            amount: (- current-borrow-balance actual-repay-quantity),
            rate-index: (get cumulative-index rate-data)
          }
        )
        
        ;; Update borrower's collateral balance
        (map-set account-supplies
          { token-id: collateral-token-id, account: debtor }
          {
            amount: (- (get amount collateral-balance) market-tokens-to-seize),
            collateral-enabled: (get collateral-enabled collateral-balance)
          }
        )
        
        ;; Update liquidator's collateral balance
        (let
          ((liquidator-balance (default-to { amount: u0, collateral-enabled: true }
                              (map-get? account-supplies
                                { token-id: collateral-token-id, account: tx-sender }))))
          
          (map-set account-supplies
            { token-id: collateral-token-id, account: tx-sender }
            {
              amount: (+ (get amount liquidator-balance) market-tokens-to-seize),
              collateral-enabled: (get collateral-enabled liquidator-balance)
            }
          )
        )
        
        ;; Update market state
        (map-set approved-assets
          { token-id: repay-token-id }
          (merge repay-token-info { aggregate-borrowed: (- (get aggregate-borrowed repay-token-info) actual-repay-quantity) })
        )
        
        (ok actual-repay-quantity)
      )
    )
  ))

;; Accrue interest for an asset
(define-public (accrue-interest (token-id uint))
  (begin
    ;; Validate asset ID
    (asserts! (is-valid-token-id token-id) (err ERR-ASSET-NOT-FOUND))
    
    (let
      ((token-info (unwrap! (map-get? approved-assets { token-id: token-id }) (err ERR-ASSET-NOT-FOUND)))
       (rate-data (unwrap! (map-get? rate-model-data { token-id: token-id })
                              (err ERR-ASSET-NOT-FOUND)))
       (blocks-elapsed (- block-height (get previous-update-timestamp rate-data)))
       (usage-rate (calculate-utilization-rate token-id))
       (current-rate (calculate-borrow-rate token-id usage-rate))
       (interest-accumulated (* (* blocks-elapsed current-rate) (get aggregate-borrowed token-info)))
       (new-total-borrows (+ (get aggregate-borrowed token-info) interest-accumulated))
       (new-cumulative-index (/ (* (get cumulative-index rate-data)
                             (+ u1000000000000000000 (* blocks-elapsed current-rate)))
                         u1000000000000000000))
       (reserve-quantity (/ (* interest-accumulated (get protocol-factor token-info)) u10000)))
      
      ;; Update interest rate data
      (map-set rate-model-data
        { token-id: token-id }
        {
          cumulative-index: new-cumulative-index,
          current-rate: current-rate,
          previous-update-timestamp: block-height
        }
      )
      
      ;; Update market state
      (map-set approved-assets
        { token-id: token-id }
        (merge token-info 
          {
            aggregate-borrowed: new-total-borrows,
            aggregate-supplied: (+ (get aggregate-supplied token-info) reserve-quantity),
            previous-accrual-timestamp: block-height
          }
        )
      )
      
      (ok current-rate)
    )
  ))

;; Calculate the current utilization rate
(define-private (calculate-utilization-rate (token-id uint))
  (let
    ((token-info (unwrap-panic (map-get? approved-assets { token-id: token-id }))))
    
    (if (is-eq (get aggregate-supplied token-info) u0)
        u0
        (/ (* (get aggregate-borrowed token-info) u10000) (get aggregate-supplied token-info))
    )
  ))

;; Calculate the current borrow rate based on utilization
(define-private (calculate-borrow-rate (token-id uint) (usage-rate uint))
  (let
    ((token-info (unwrap-panic (map-get? approved-assets { token-id: token-id }))))
    
    (if (<= usage-rate (get target-utilization token-info))
        ;; Below optimal: base-rate + utilization * multiplier
        (+ (get minimum-rate token-info)
          (/ (* usage-rate (get rate-multiplier token-info)) u10000))
        ;; Above optimal: base-rate + optimal*multiplier + (utilization-optimal) * jump-multiplier
        (+ (+ (get minimum-rate token-info)
              (/ (* (get target-utilization token-info) (get rate-multiplier token-info)) u10000))
          (/ (* (- usage-rate (get target-utilization token-info)) (get surge-multiplier token-info)) u10000))
    )
  ))

;; Calculate the current exchange rate for market tokens
(define-private (calculate-exchange-rate (token-id uint))
  (let
    ((token-info (unwrap-panic (map-get? approved-assets { token-id: token-id })))
     (pool-token (unwrap-panic (map-get? pool-tokens { token-id: token-id }))))
    
    (if (is-eq (get circulating-supply pool-token) u0)
        u1000000000000000000  ;; 1:1 initially
        (/ (* (get aggregate-supplied token-info) u1000000000000000000) (get circulating-supply pool-token))
    )
  ))

;; Get current price of an asset from oracle
(define-private (get-asset-price (token-id uint))
  ;; In a real implementation, this would call the oracle contract
  ;; Simplified for this example
  u1000000)  ;; $1.00 with 6 decimals

;; Calculate the total collateral value for a user
(define-private (get-total-collateral-value (account principal))
  ;; In a real implementation, this would iterate over all assets
  ;; Simplified for this example
  u1000000000)  ;; $1000 with 6 decimals

;; Calculate the total borrow value for a user
(define-private (get-total-borrow-value (account principal))
  ;; In a real implementation, this would iterate over all assets
  ;; Simplified for this example
  u500000000)  ;; $500 with 6 decimals

;; Calculate a user's health factor
(define-read-only (get-health-factor (account principal))
  (let
    ((total-collateral (get-total-collateral-value account))
     (total-borrows (get-total-borrow-value account)))
    
    (if (is-eq total-borrows u0)
        u1000000000000000000  ;; Maximum health if no borrows
        (/ (* total-collateral (var-get liquidation-limit)) (* total-borrows u10000))
    )
  ))

;; Simulate health factor if collateral is removed
(define-private (simulate-health-factor-without-collateral (account principal) (token-id uint))
  ;; In a real implementation, this would recalculate health without the specified collateral
  ;; Simplified for this example
  u10000)  ;; 1.0 with 4 decimal scaling

;; Calculate borrowing capacity for a user
(define-private (get-borrowing-capacity (account principal) (token-id uint))
  ;; In a real implementation, this would calculate based on collateral value and factor
  ;; Simplified for this example
  u1000000000)  ;; 1000 tokens

;; Set the price oracle for an asset
(define-public (set-price-oracle
                (token-id uint)
                (oracle-address principal)
                (scaling-factor uint))
  (begin
    ;; Authorize
    (asserts! (is-protocol-owner) (err ERR-NOT-AUTHORIZED))
    
    ;; Validate asset ID
    (asserts! (is-valid-token-id token-id) (err ERR-ASSET-NOT-FOUND))
    (asserts! (> scaling-factor u0) (err ERR-INVALID-PARAMETER))
    
    (map-set pricing-oracles
      { token-id: token-id }
      {
        oracle-address: oracle-address,
        scaling-factor: scaling-factor,
        cached-price: u0,
        cached-update-timestamp: u0
      }
    )
    
    (ok true)
  ))

;; Update protocol parameters (only governance or admin)
(define-public (set-protocol-parameters
                (fee-recipient principal)
                (liquidation-penalty uint)
                (system-fee uint)
                (min-health uint)
                (liquidation-thr uint))
  (begin
    ;; Authorize
    (asserts! (is-protocol-owner) (err ERR-NOT-AUTHORIZED))
    
    ;; Validate parameters
    (asserts! (is-within-range liquidation-penalty u0 u5000) (err ERR-INVALID-PARAMETER))
    (asserts! (is-within-range system-fee u0 u5000) (err ERR-INVALID-PARAMETER))
    (asserts! (is-within-range min-health u5000 u20000) (err ERR-INVALID-PARAMETER))
    (asserts! (is-within-range liquidation-thr u5000 u10000) (err ERR-INVALID-PARAMETER))
    
    (var-set system-fee-recipient fee-recipient)
    (var-set liquidation-penalty-percentage liquidation-penalty)
    (var-set system-fee-percentage system-fee)
    (var-set minimum-health-factor min-health)
    (var-set liquidation-limit liquidation-thr)
    
    (ok true)
  ))

;; Read-only functions

;; Get asset details
(define-read-only (get-asset-details (token-id uint))
  (begin
    ;; Validate asset ID
    (asserts! (is-valid-token-id token-id) (err ERR-ASSET-NOT-FOUND))
    
    (ok (unwrap! (map-get? approved-assets { token-id: token-id }) (err ERR-ASSET-NOT-FOUND)))
  ))

;; Get user supply balance
(define-read-only (get-user-supply (token-id uint) (account principal))
  (begin
    ;; Validate asset ID
    (asserts! (is-valid-token-id token-id) (err ERR-ASSET-NOT-FOUND))
    
    (ok (default-to { amount: u0, collateral-enabled: false }
        (map-get? account-supplies { token-id: token-id, account: account })))
  ))

;; Get user borrow balance
(define-read-only (get-user-borrow (token-id uint) (account principal))
  (begin
    ;; Validate asset ID
    (asserts! (is-valid-token-id token-id) (err ERR-ASSET-NOT-FOUND))
    
    (ok (default-to { amount: u0, rate-index: u1000000000000000000 }
        (map-get? account-borrows { token-id: token-id, account: account })))
  ))

;; Get current interest rate
(define-read-only (get-current-interest-rate (token-id uint))
  (begin
    ;; Validate asset ID
    (asserts! (is-valid-token-id token-id) (err ERR-ASSET-NOT-FOUND))
    
    (ok (unwrap! (map-get? rate-model-data { token-id: token-id }) (err ERR-ASSET-NOT-FOUND)))
  ))

;; Get market token details
(define-read-only (get-market-token-details (token-id uint))
  (begin
    ;; Validate asset ID
    (asserts! (is-valid-token-id token-id) (err ERR-ASSET-NOT-FOUND))
    
    (ok (unwrap! (map-get? pool-tokens { token-id: token-id }) (err ERR-ASSET-NOT-FOUND)))
  ))

;; Get account liquidity
(define-read-only (get-account-liquidity (account principal))
  (let
    ((collateral-value (get-total-collateral-value account))
     (borrow-value (get-total-borrow-value account))
     (borrowing-capacity (/ (* collateral-value (var-get liquidation-limit)) u10000)))
    
    (if (> borrowing-capacity borrow-value)
        ;; Excess liquidity
        (ok { excess: (- borrowing-capacity borrow-value), shortfall: u0 })
        ;; Liquidity shortfall
        (ok { excess: u0, shortfall: (- borrow-value borrowing-capacity) })
    )
  ))