;; Lottery Contract
;; Buy tickets and win prizes

(define-constant contract-owner tx-sender)
(define-constant err-lottery-not-active (err u100))
(define-constant err-insufficient-payment (err u101))
(define-constant err-not-owner (err u102))
(define-constant err-no-tickets (err u103))

(define-data-var lottery-round uint u0)
(define-data-var ticket-price uint u1000000) ;; 1 STX
(define-data-var is-active bool true)
(define-data-var prize-pool uint u0)

(define-map tickets {round: uint, ticket-id: uint} principal)
(define-map user-tickets {round: uint, user: principal} uint)
(define-map round-ticket-count uint uint)
(define-map round-winners uint principal)

;; Buy lottery tickets
(define-public (buy-ticket (quantity uint))
    (let
        (
            (current-round (var-get lottery-round))
            (total-cost (* (var-get ticket-price) quantity))
            (current-ticket-count (default-to u0 (map-get? round-ticket-count current-round)))
            (user-ticket-count (default-to u0 (map-get? user-tickets {round: current-round, user: tx-sender})))
        )
        (asserts! (var-get is-active) err-lottery-not-active)
        (asserts! (> quantity u0) err-insufficient-payment)
        
        (try! (stx-transfer? total-cost tx-sender (as-contract tx-sender)))
        
        ;; Add tickets
        (map-set user-tickets {round: current-round, user: tx-sender} (+ user-ticket-count quantity))
        (map-set round-ticket-count current-round (+ current-ticket-count quantity))
        (var-set prize-pool (+ (var-get prize-pool) total-cost))
        
        (ok (+ current-ticket-count quantity))
    )
)

;; Draw winner (owner only)
(define-public (draw-winner (winning-ticket uint))
    (let
        (
            (current-round (var-get lottery-round))
            (total-tickets (default-to u0 (map-get? round-ticket-count current-round)))
            (prize (var-get prize-pool))
        )
        (asserts! (is-eq tx-sender contract-owner) err-not-owner)
        (asserts! (> total-tickets u0) err-no-tickets)
        
        ;; In production, use VRF for randomness
        (let ((winner-ticket (mod winning-ticket total-tickets)))
            (match (get-ticket-owner current-round winner-ticket)
                winner
                (begin
                    (try! (as-contract (stx-transfer? prize tx-sender winner)))
                    (map-set round-winners current-round winner)
                    (var-set lottery-round (+ current-round u1))
                    (var-set prize-pool u0)
                    (ok winner)
                )
                (err err-no-tickets)
            )
        )
    )
)

;; Helper to get ticket owner
(define-read-only (get-ticket-owner (round uint) (ticket-id uint))
    (map-get? tickets {round: round, ticket-id: ticket-id})
)

;; Toggle lottery active state
(define-public (toggle-lottery)
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-not-owner)
        (var-set is-active (not (var-get is-active)))
        (ok (var-get is-active))
    )
)

;; Set ticket price
(define-public (set-ticket-price (new-price uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-not-owner)
        (var-set ticket-price new-price)
        (ok true)
    )
)

;; Read-only functions
(define-read-only (get-lottery-info)
    {
        round: (var-get lottery-round),
        ticket-price: (var-get ticket-price),
        is-active: (var-get is-active),
        prize-pool: (var-get prize-pool)
    }
)

(define-read-only (get-user-tickets (round uint) (user principal))
    (default-to u0 (map-get? user-tickets {round: round, user: user}))
)

(define-read-only (get-round-winner (round uint))
    (map-get? round-winners round)
)
