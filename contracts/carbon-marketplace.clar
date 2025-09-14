;; Carbon Marketplace
;; Trading platform for buying and selling carbon credits with automated price discovery

;; Constants
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_INSUFFICIENT_FUNDS (err u402))
(define-constant ERR_INVALID_AMOUNT (err u400))
(define-constant ERR_ORDER_EXISTS (err u409))
(define-constant ERR_CREDIT_NOT_AVAILABLE (err u410))
(define-constant ERR_PRICE_MISMATCH (err u411))

;; Data Variables
(define-data-var trading-fee-rate uint u250) ;; 2.5% trading fee
(define-data-var order-counter uint u0)
(define-data-var trade-counter uint u0)
(define-data-var marketplace-admin principal tx-sender)

;; Order Types
(define-constant ORDER_BUY u1)
(define-constant ORDER_SELL u2)

;; Order Status
(define-constant ORDER_ACTIVE u1)
(define-constant ORDER_FILLED u2)
(define-constant ORDER_CANCELLED u3)
(define-constant ORDER_PARTIAL u4)

;; Maps
(define-map orders
    { order-id: uint }
    {
        trader: principal,
        order-type: uint, ;; ORDER_BUY or ORDER_SELL
        credit-id: (optional uint), ;; For sell orders
        project-type: (optional (string-ascii 50)), ;; For buy orders (filter criteria)
        vintage-year: (optional uint), ;; For buy orders (filter criteria)
        quantity: uint, ;; Amount in tonnes of CO2
        price-per-tonne: uint, ;; Price in STX microunits
        filled-quantity: uint,
        status: uint,
        creation-time: uint,
        expiry-time: uint
    }
)

(define-map trades
    { trade-id: uint }
    {
        buy-order-id: uint,
        sell-order-id: uint,
        buyer: principal,
        seller: principal,
        credit-id: uint,
        quantity: uint,
        price-per-tonne: uint,
        total-price: uint,
        trading-fee: uint,
        trade-time: uint
    }
)

(define-map user-balances
    { user: principal }
    { escrowed-stx: uint }
)

;; Market statistics
(define-map market-stats
    { period: (string-ascii 10) } ;; "daily", "weekly", "monthly"
    {
        volume-tonnes: uint,
        volume-stx: uint,
        average-price: uint,
        trade-count: uint,
        unique-traders: uint
    }
)

;; Price history for analytics
(define-map price-history
    { timestamp: uint, project-type: (string-ascii 50) }
    { 
        price: uint,
        volume: uint,
        trade-count: uint
    }
)

;; Create buy order
(define-public (create-buy-order 
    (project-type (optional (string-ascii 50)))
    (vintage-year (optional uint))
    (quantity uint)
    (price-per-tonne uint)
    (expiry-blocks uint)
)
    (let ((order-id (+ (var-get order-counter) u1))
          (total-cost (+ (* quantity price-per-tonne) (calculate-trading-fee (* quantity price-per-tonne))))
          (current-balance (default-to u0 (get escrowed-stx (map-get? user-balances { user: tx-sender })))))
        
        ;; Validate parameters
        (asserts! (> quantity u0) ERR_INVALID_AMOUNT)
        (asserts! (> price-per-tonne u0) ERR_INVALID_AMOUNT)
        (asserts! (> expiry-blocks u0) ERR_INVALID_AMOUNT)
        (asserts! (>= (stx-get-balance tx-sender) total-cost) ERR_INSUFFICIENT_FUNDS)
        
        ;; Transfer STX to escrow
        (try! (stx-transfer? total-cost tx-sender (as-contract tx-sender)))
        
        ;; Update user escrow balance
        (map-set user-balances { user: tx-sender }
            { escrowed-stx: (+ current-balance total-cost) }
        )
        
        ;; Create order
        (map-set orders { order-id: order-id }
            {
                trader: tx-sender,
                order-type: ORDER_BUY,
                credit-id: none,
                project-type: project-type,
                vintage-year: vintage-year,
                quantity: quantity,
                price-per-tonne: price-per-tonne,
                filled-quantity: u0,
                status: ORDER_ACTIVE,
                creation-time: block-height,
                expiry-time: (+ block-height expiry-blocks)
            }
        )
        
        (var-set order-counter order-id)
        (ok order-id)
    )
)

;; Create sell order
(define-public (create-sell-order 
    (credit-id uint)
    (price-per-tonne uint)
    (expiry-blocks uint)
)
    (let ((order-id (+ (var-get order-counter) u1)))
        
        ;; Validate parameters
        (asserts! (> price-per-tonne u0) ERR_INVALID_AMOUNT)
        (asserts! (> expiry-blocks u0) ERR_INVALID_AMOUNT)
        
        ;; Verify credit ownership (would call registry contract)
        ;; For now, we'll assume verification is done
        
        ;; Create order
        (map-set orders { order-id: order-id }
            {
                trader: tx-sender,
                order-type: ORDER_SELL,
                credit-id: (some credit-id),
                project-type: none,
                vintage-year: none,
                quantity: u1, ;; For NFTs, quantity is always 1
                price-per-tonne: price-per-tonne,
                filled-quantity: u0,
                status: ORDER_ACTIVE,
                creation-time: block-height,
                expiry-time: (+ block-height expiry-blocks)
            }
        )
        
        (var-set order-counter order-id)
        (ok order-id)
    )
)

;; Execute trade between buy and sell orders
(define-public (execute-trade (buy-order-id uint) (sell-order-id uint))
    (let ((buy-order (unwrap! (map-get? orders { order-id: buy-order-id }) ERR_NOT_FOUND))
          (sell-order (unwrap! (map-get? orders { order-id: sell-order-id }) ERR_NOT_FOUND))
          (trade-id (+ (var-get trade-counter) u1))
          (credit-id (unwrap! (get credit-id sell-order) ERR_NOT_FOUND)))
        
        ;; Validate orders
        (asserts! (is-eq (get order-type buy-order) ORDER_BUY) ERR_INVALID_AMOUNT)
        (asserts! (is-eq (get order-type sell-order) ORDER_SELL) ERR_INVALID_AMOUNT)
        (asserts! (is-eq (get status buy-order) ORDER_ACTIVE) ERR_NOT_FOUND)
        (asserts! (is-eq (get status sell-order) ORDER_ACTIVE) ERR_NOT_FOUND)
        
        ;; Check price compatibility
        (asserts! (>= (get price-per-tonne buy-order) (get price-per-tonne sell-order)) ERR_PRICE_MISMATCH)
        
        ;; Check expiry
        (asserts! (<= block-height (get expiry-time buy-order)) ERR_NOT_FOUND)
        (asserts! (<= block-height (get expiry-time sell-order)) ERR_NOT_FOUND)
        
        ;; Calculate trade details
        (let ((trade-price (get price-per-tonne sell-order)) ;; Use seller's price
              (trade-quantity u1) ;; NFTs are quantity 1
              (total-price trade-price)
              (trading-fee (calculate-trading-fee total-price))
              (seller-proceeds (- total-price trading-fee))
              (buyer-escrow (default-to u0 (get escrowed-stx (map-get? user-balances { user: (get trader buy-order) })))))
            
            ;; Transfer credit ownership (would call registry contract)
            ;; For now, we'll record the trade
            
            ;; Transfer payment to seller
            (try! (as-contract (stx-transfer? seller-proceeds tx-sender (get trader sell-order))))
            
            ;; Update buyer's escrow (refund difference if buyer offered more)
            (let ((buyer-offered (* (get quantity buy-order) (get price-per-tonne buy-order)))
                  (buyer-paid (+ total-price trading-fee)))
                
                (if (> buyer-offered buyer-paid)
                    (try! (as-contract (stx-transfer? (- buyer-offered buyer-paid) tx-sender (get trader buy-order))))
                    true
                )
                
                (map-set user-balances { user: (get trader buy-order) }
                    { escrowed-stx: (- buyer-escrow buyer-offered) }
                )
            )
            
            ;; Record trade
            (map-set trades { trade-id: trade-id }
                {
                    buy-order-id: buy-order-id,
                    sell-order-id: sell-order-id,
                    buyer: (get trader buy-order),
                    seller: (get trader sell-order),
                    credit-id: credit-id,
                    quantity: trade-quantity,
                    price-per-tonne: trade-price,
                    total-price: total-price,
                    trading-fee: trading-fee,
                    trade-time: block-height
                }
            )
            
            ;; Update order statuses
            (map-set orders { order-id: buy-order-id }
                (merge buy-order 
                    { 
                        status: ORDER_FILLED,
                        filled-quantity: (+ (get filled-quantity buy-order) trade-quantity)
                    }
                )
            )
            
            (map-set orders { order-id: sell-order-id }
                (merge sell-order 
                    { 
                        status: ORDER_FILLED,
                        filled-quantity: (+ (get filled-quantity sell-order) trade-quantity)
                    }
                )
            )
            
            ;; Update market statistics
            (update-market-stats trade-quantity total-price)
            
            (var-set trade-counter trade-id)
            (ok trade-id)
        )
    )
)

;; Cancel order
(define-public (cancel-order (order-id uint))
    (let ((order-data (unwrap! (map-get? orders { order-id: order-id }) ERR_NOT_FOUND)))
        
        (asserts! (is-eq tx-sender (get trader order-data)) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get status order-data) ORDER_ACTIVE) ERR_NOT_FOUND)
        
        ;; Refund escrowed STX for buy orders
        (if (is-eq (get order-type order-data) ORDER_BUY)
            (let ((escrow-amount (* (- (get quantity order-data) (get filled-quantity order-data)) 
                                   (+ (get price-per-tonne order-data) 
                                      (calculate-trading-fee (get price-per-tonne order-data)))))
                  (current-escrow (default-to u0 (get escrowed-stx (map-get? user-balances { user: tx-sender })))))
                
                (try! (as-contract (stx-transfer? escrow-amount tx-sender (get trader order-data))))
                
                (map-set user-balances { user: tx-sender }
                    { escrowed-stx: (- current-escrow escrow-amount) }
                )
            )
            true
        )
        
        ;; Mark order as cancelled
        (map-set orders { order-id: order-id }
            (merge order-data { status: ORDER_CANCELLED })
        )
        
        (ok true)
    )
)

;; Helper function to calculate trading fees
(define-private (calculate-trading-fee (amount uint))
    (/ (* amount (var-get trading-fee-rate)) u10000)
)

;; Update market statistics
(define-private (update-market-stats (volume-tonnes uint) (volume-stx uint))
    (let ((daily-stats (default-to 
                       { volume-tonnes: u0, volume-stx: u0, average-price: u0, trade-count: u0, unique-traders: u0 }
                       (map-get? market-stats { period: "daily" }))))
        
        (map-set market-stats { period: "daily" }
            {
                volume-tonnes: (+ (get volume-tonnes daily-stats) volume-tonnes),
                volume-stx: (+ (get volume-stx daily-stats) volume-stx),
                average-price: (if (> (+ (get trade-count daily-stats) u1) u0)
                               (/ (+ (get volume-stx daily-stats) volume-stx) 
                                  (+ (get volume-tonnes daily-stats) volume-tonnes))
                               u0),
                trade-count: (+ (get trade-count daily-stats) u1),
                unique-traders: (get unique-traders daily-stats)
            }
        )
    )
)

;; Read-only functions
(define-read-only (get-order (order-id uint))
    (map-get? orders { order-id: order-id })
)

(define-read-only (get-trade (trade-id uint))
    (map-get? trades { trade-id: trade-id })
)

(define-read-only (get-user-balance (user principal))
    (map-get? user-balances { user: user })
)

(define-read-only (get-market-stats (period (string-ascii 10)))
    (map-get? market-stats { period: period })
)

(define-read-only (get-marketplace-stats)
    {
        total-orders: (var-get order-counter),
        total-trades: (var-get trade-counter),
        trading-fee-rate: (var-get trading-fee-rate),
        marketplace-admin: (var-get marketplace-admin)
    }
)

(define-read-only (calculate-order-cost (quantity uint) (price-per-tonne uint))
    (+ (* quantity price-per-tonne) (calculate-trading-fee (* quantity price-per-tonne)))
)

;; Check if orders can be matched
(define-read-only (can-match-orders (buy-order-id uint) (sell-order-id uint))
    (match (map-get? orders { order-id: buy-order-id })
        buy-order (match (map-get? orders { order-id: sell-order-id })
            sell-order (and
                (is-eq (get order-type buy-order) ORDER_BUY)
                (is-eq (get order-type sell-order) ORDER_SELL)
                (is-eq (get status buy-order) ORDER_ACTIVE)
                (is-eq (get status sell-order) ORDER_ACTIVE)
                (>= (get price-per-tonne buy-order) (get price-per-tonne sell-order))
                (<= block-height (get expiry-time buy-order))
                (<= block-height (get expiry-time sell-order))
            )
            false
        )
        false
    )
)

;; Admin functions
(define-public (set-trading-fee-rate (new-rate uint))
    (begin
        (asserts! (is-eq tx-sender (var-get marketplace-admin)) ERR_UNAUTHORIZED)
        (asserts! (<= new-rate u1000) ERR_INVALID_AMOUNT) ;; Max 10% fee
        (var-set trading-fee-rate new-rate)
        (ok true)
    )
)

(define-public (set-admin (new-admin principal))
    (begin
        (asserts! (is-eq tx-sender (var-get marketplace-admin)) ERR_UNAUTHORIZED)
        (var-set marketplace-admin new-admin)
        (ok true)
    )
)

;; Withdraw accumulated trading fees
(define-public (withdraw-fees (amount uint))
    (begin
        (asserts! (is-eq tx-sender (var-get marketplace-admin)) ERR_UNAUTHORIZED)
        (try! (as-contract (stx-transfer? amount tx-sender (var-get marketplace-admin))))
        (ok true)
    )
)