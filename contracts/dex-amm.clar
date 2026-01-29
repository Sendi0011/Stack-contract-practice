;; Simple DEX/AMM Contract
;; Automated Market Maker for token swaps

(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u100))
(define-constant err-insufficient-liquidity (err u101))
(define-constant err-slippage-too-high (err u102))
(define-constant err-zero-amount (err u103))

(define-data-var total-liquidity uint u0)
(define-data-var reserve-stx uint u0)
(define-data-var reserve-token uint u0)
(define-data-var fee-percent uint u30) ;; 0.3% fee

(define-map liquidity-providers principal uint)

;; Add liquidity to the pool
(define-public (add-liquidity (stx-amount uint) (token-amount uint))
    (let
        (
            (liquidity-minted (if (is-eq (var-get total-liquidity) u0)
                                  (sqrti (* stx-amount token-amount))
                                  (min 
                                      (/ (* stx-amount (var-get total-liquidity)) (var-get reserve-stx))
                                      (/ (* token-amount (var-get total-liquidity)) (var-get reserve-token)))))
            (current-liquidity (default-to u0 (map-get? liquidity-providers tx-sender)))
        )
        (asserts! (> stx-amount u0) err-zero-amount)
        (asserts! (> token-amount u0) err-zero-amount)
        
        (try! (stx-transfer? stx-amount tx-sender (as-contract tx-sender)))
        
        (var-set reserve-stx (+ (var-get reserve-stx) stx-amount))
        (var-set reserve-token (+ (var-get reserve-token) token-amount))
        (var-set total-liquidity (+ (var-get total-liquidity) liquidity-minted))
        (map-set liquidity-providers tx-sender (+ current-liquidity liquidity-minted))
        
        (ok liquidity-minted)
    )
)

;; Remove liquidity from pool
(define-public (remove-liquidity (liquidity-amount uint))
    (let
        (
            (user-liquidity (unwrap! (map-get? liquidity-providers tx-sender) err-insufficient-liquidity))
            (stx-amount (/ (* liquidity-amount (var-get reserve-stx)) (var-get total-liquidity)))
            (token-amount (/ (* liquidity-amount (var-get reserve-token)) (var-get total-liquidity)))
        )
        (asserts! (>= user-liquidity liquidity-amount) err-insufficient-liquidity)
        
        (try! (as-contract (stx-transfer? stx-amount tx-sender tx-sender)))
        
        (var-set reserve-stx (- (var-get reserve-stx) stx-amount))
        (var-set reserve-token (- (var-get reserve-token) token-amount))
        (var-set total-liquidity (- (var-get total-liquidity) liquidity-amount))
        (map-set liquidity-providers tx-sender (- user-liquidity liquidity-amount))
        
        (ok {stx: stx-amount, token: token-amount})
    )
)

;; Swap STX for tokens
(define-public (swap-stx-for-token (stx-in uint) (min-token-out uint))
    (let
        (
            (fee (/ (* stx-in (var-get fee-percent)) u10000))
            (stx-after-fee (- stx-in fee))
            (token-out (/ (* stx-after-fee (var-get reserve-token)) 
                         (+ (var-get reserve-stx) stx-after-fee)))
        )
        (asserts! (>= token-out min-token-out) err-slippage-too-high)
        (asserts! (> stx-in u0) err-zero-amount)
        
        (try! (stx-transfer? stx-in tx-sender (as-contract tx-sender)))
        
        (var-set reserve-stx (+ (var-get reserve-stx) stx-in))
        (var-set reserve-token (- (var-get reserve-token) token-out))
        
        (ok token-out)
    )
)

;; Helper function for square root
(define-read-only (sqrti (n uint))
    (if (<= n u1)
        n
        (/ (+ (sqrti-iter n u1 (/ n u2)) (sqrti-iter n u1 (/ n u2))) u2))
)

(define-read-only (sqrti-iter (n uint) (guess uint) (next uint))
    (if (is-eq guess next)
        guess
        (sqrti-iter n next (/ (+ next (/ n next)) u2)))
)

;; Helper function for min
(define-read-only (min (a uint) (b uint))
    (if (< a b) a b)
)

;; Read-only functions
(define-read-only (get-pool-info)
    {
        reserve-stx: (var-get reserve-stx),
        reserve-token: (var-get reserve-token),
        total-liquidity: (var-get total-liquidity)
    }
)

(define-read-only (get-user-liquidity (user principal))
    (default-to u0 (map-get? liquidity-providers user))
)
