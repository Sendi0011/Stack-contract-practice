;; Quadratic Voting Contract
;; Democratic voting with quadratic cost

(define-constant err-proposal-not-found (err u100))
(define-constant err-voting-closed (err u101))
(define-constant err-insufficient-credits (err u102))

(define-data-var proposal-nonce uint u0)
(define-data-var credits-per-user uint u100)

(define-map proposals
    uint
    {
        title: (string-utf8 100),
        description: (string-utf8 500),
        creator: principal,
        total-votes: int,
        end-block: uint,
        executed: bool
    }
)

(define-map votes {proposal-id: uint, voter: principal} int)
(define-map user-credits principal uint)

(define-public (create-proposal (title (string-utf8 100)) (description (string-utf8 500)) (duration uint))
    (let ((proposal-id (var-get proposal-nonce)))
        (map-set proposals proposal-id {
            title: title,
            description: description,
            creator: tx-sender,
            total-votes: 0,
            end-block: (+ block-height duration),
            executed: false
        })
        (var-set proposal-nonce (+ proposal-id u1))
        (ok proposal-id)
    )
)

(define-public (vote (proposal-id uint) (vote-amount int))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) err-proposal-not-found))
            (current-credits (default-to (var-get credits-per-user) (map-get? user-credits tx-sender)))
            (current-vote (default-to 0 (map-get? votes {proposal-id: proposal-id, voter: tx-sender})))
            (cost (calculate-vote-cost vote-amount current-vote))
        )
        (asserts! (< block-height (get end-block proposal)) err-voting-closed)
        (asserts! (>= current-credits cost) err-insufficient-credits)
        
        (map-set votes {proposal-id: proposal-id, voter: tx-sender} vote-amount)
        (map-set user-credits tx-sender (- current-credits cost))
        (map-set proposals proposal-id (merge proposal {
            total-votes: (+ (- (get total-votes proposal) current-vote) vote-amount)
        }))
        (ok cost)
    )
)

(define-read-only (calculate-vote-cost (new-votes int) (old-votes int))
    (let
        (
            (new-cost (if (>= new-votes 0)
                         (to-uint (* new-votes new-votes))
                         (to-uint (* (- new-votes) (- new-votes)))))
            (old-cost (if (>= old-votes 0)
                         (to-uint (* old-votes old-votes))
                         (to-uint (* (- old-votes) (- old-votes)))))
        )
        (if (>= new-cost old-cost)
            (- new-cost old-cost)
            u0)
    )
)

(define-read-only (to-uint (value int))
    (if (>= value 0)
        (to-uint-positive value)
        u0)
)

(define-read-only (to-uint-positive (value int))
    (if (is-eq value 0)
        u0
        (+ u1 (to-uint-positive (- value 1))))
)

(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id)
)

(define-read-only (get-user-vote (proposal-id uint) (voter principal))
    (default-to 0 (map-get? votes {proposal-id: proposal-id, voter: voter}))
)

(define-read-only (get-user-credits (user principal))
    (default-to (var-get credits-per-user) (map-get? user-credits user))
)
