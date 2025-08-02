(define-non-fungible-token battle-nft uint)

(define-data-var last-token-id uint u0)
(define-data-var battle-counter uint u0)

(define-map nft-attributes uint {
    name: (string-ascii 50),
    attack: uint,
    defense: uint,
    speed: uint,
    health: uint,
    wins: uint,
    losses: uint,
    level: uint,
    experience: uint
})

(define-map active-battles uint {
    challenger: uint,
    opponent: uint,
    challenger-owner: principal,
    opponent-owner: principal,
    status: (string-ascii 20)
})

(define-map battle-results uint {
    winner: uint,
    loser: uint,
    winner-owner: principal,
    loser-owner: principal,
    battle-log: (string-ascii 200)
})

(define-map marketplace-listings uint {
    seller: principal,
    price: uint,
    is-active: bool
})

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-not-owner (err u102))
(define-constant err-invalid-battle (err u103))
(define-constant err-battle-not-found (err u104))
(define-constant err-nft-not-found (err u105))
(define-constant err-same-nft (err u106))
(define-constant err-battle-complete (err u107))
(define-constant err-insufficient-funds (err u108))
(define-constant err-not-listed (err u109))
(define-constant err-already-listed (err u110))
(define-constant err-invalid-price (err u111))

(define-read-only (get-last-token-id)
    (var-get last-token-id)
)

(define-read-only (get-nft-attributes (token-id uint))
    (map-get? nft-attributes token-id)
)

(define-read-only (get-battle-info (battle-id uint))
    (map-get? active-battles battle-id)
)

(define-read-only (get-battle-result (battle-id uint))
    (map-get? battle-results battle-id)
)

(define-read-only (get-nft-owner (token-id uint))
    (nft-get-owner? battle-nft token-id)
)

(define-private (generate-random (seed uint))
    (mod (+ seed (var-get last-token-id) stacks-block-height) u100)
)

(define-private (calculate-damage (attacker-attack uint) (defender-defense uint) (random-factor uint))
    (let ((base-damage (if (> attacker-attack defender-defense)
                          (- attacker-attack defender-defense)
                          u1)))
        (+ base-damage (mod random-factor u10))
    )
)

(define-private (calculate-experience-gain (is-winner bool) (level uint))
    (if is-winner
        (+ u50 (* level u10))
        (+ u20 (* level u5))
    )
)

(define-private (calculate-level-from-experience (experience uint))
    (+ u1 (/ experience u200))
)

(define-private (get-stat-bonus (level uint))
    (if (> level u1)
        (- level u1)
        u0
    )
)

(define-private (update-nft-stats (winner-id uint) (loser-id uint))
    (let ((winner-stats (unwrap-panic (map-get? nft-attributes winner-id)))
          (loser-stats (unwrap-panic (map-get? nft-attributes loser-id))))
        (let ((winner-exp-gain (calculate-experience-gain true (get level winner-stats)))
              (loser-exp-gain (calculate-experience-gain false (get level loser-stats))))
            (let ((winner-new-exp (+ (get experience winner-stats) winner-exp-gain))
                  (loser-new-exp (+ (get experience loser-stats) loser-exp-gain)))
                (let ((winner-new-level (calculate-level-from-experience winner-new-exp))
                      (loser-new-level (calculate-level-from-experience loser-new-exp)))
                    (let ((winner-stat-bonus (get-stat-bonus winner-new-level))
                          (loser-stat-bonus (get-stat-bonus loser-new-level)))
                        (begin
                            (map-set nft-attributes winner-id 
                                (merge winner-stats { 
                                    wins: (+ (get wins winner-stats) u1),
                                    experience: winner-new-exp,
                                    level: winner-new-level,
                                    attack: (+ (get attack winner-stats) winner-stat-bonus),
                                    defense: (+ (get defense winner-stats) winner-stat-bonus),
                                    speed: (+ (get speed winner-stats) winner-stat-bonus),
                                    health: (+ (get health winner-stats) winner-stat-bonus)
                                }))
                            (map-set nft-attributes loser-id 
                                (merge loser-stats { 
                                    losses: (+ (get losses loser-stats) u1),
                                    experience: loser-new-exp,
                                    level: loser-new-level,
                                    attack: (+ (get attack loser-stats) loser-stat-bonus),
                                    defense: (+ (get defense loser-stats) loser-stat-bonus),
                                    speed: (+ (get speed loser-stats) loser-stat-bonus),
                                    health: (+ (get health loser-stats) loser-stat-bonus)
                                }))
                        )
                    )
                )
            )
        )
    )
)

(define-public (mint-nft (name (string-ascii 50)) (attack uint) (defense uint) (speed uint) (health uint))
    (let ((token-id (+ (var-get last-token-id) u1)))
        (begin
            (asserts! (and (> attack u0) (> defense u0) (> speed u0) (> health u0)) err-invalid-battle)
            (asserts! (and (<= attack u100) (<= defense u100) (<= speed u100) (<= health u100)) err-invalid-battle)
            (try! (nft-mint? battle-nft token-id tx-sender))
            (map-set nft-attributes token-id {
                name: name,
                attack: attack,
                defense: defense,
                speed: speed,
                health: health,
                wins: u0,
                losses: u0,
                level: u1,
                experience: u0
            })
            (var-set last-token-id token-id)
            (ok token-id)
        )
    )
)

(define-public (transfer-nft (token-id uint) (sender principal) (recipient principal))
    (begin
        (asserts! (is-eq tx-sender sender) err-not-owner)
        (nft-transfer? battle-nft token-id sender recipient)
    )
)

(define-public (create-battle (challenger-id uint) (opponent-id uint))
    (let ((battle-id (+ (var-get battle-counter) u1))
          (challenger-owner (unwrap! (nft-get-owner? battle-nft challenger-id) err-nft-not-found))
          (opponent-owner (unwrap! (nft-get-owner? battle-nft opponent-id) err-nft-not-found)))
        (begin
            (asserts! (is-eq tx-sender challenger-owner) err-not-owner)
            (asserts! (not (is-eq challenger-id opponent-id)) err-same-nft)
            (asserts! (is-some (map-get? nft-attributes challenger-id)) err-nft-not-found)
            (asserts! (is-some (map-get? nft-attributes opponent-id)) err-nft-not-found)
            (map-set active-battles battle-id {
                challenger: challenger-id,
                opponent: opponent-id,
                challenger-owner: challenger-owner,
                opponent-owner: opponent-owner,
                status: "pending"
            })
            (var-set battle-counter battle-id)
            (ok battle-id)
        )
    )
)

(define-public (execute-battle (battle-id uint))
    (let ((battle-info (unwrap! (map-get? active-battles battle-id) err-battle-not-found)))
        (let ((challenger-id (get challenger battle-info))
              (opponent-id (get opponent battle-info))
              (challenger-stats (unwrap! (map-get? nft-attributes (get challenger battle-info)) err-nft-not-found))
              (opponent-stats (unwrap! (map-get? nft-attributes (get opponent battle-info)) err-nft-not-found)))
            (let ((challenger-health (get health challenger-stats))
                  (opponent-health (get health opponent-stats))
                  (challenger-speed (get speed challenger-stats))
                  (opponent-speed (get speed opponent-stats)))
                (let ((first-attacker (if (> challenger-speed opponent-speed) challenger-id opponent-id))
                      (second-attacker (if (> challenger-speed opponent-speed) opponent-id challenger-id))
                      (random1 (generate-random (+ battle-id stacks-block-height)))
                      (random2 (generate-random (+ battle-id stacks-block-height u1))))
                    (let ((first-stats (if (is-eq first-attacker challenger-id) challenger-stats opponent-stats))
                          (second-stats (if (is-eq first-attacker challenger-id) opponent-stats challenger-stats)))
                        (let ((damage1 (calculate-damage (get attack first-stats) (get defense second-stats) random1))
                              (remaining-health (if (> damage1 (get health second-stats)) u0 (- (get health second-stats) damage1))))
                            (if (is-eq remaining-health u0)
                                (let ((winner first-attacker)
                                      (loser second-attacker)
                                      (winner-owner (if (is-eq winner challenger-id) (get challenger-owner battle-info) (get opponent-owner battle-info)))
                                      (loser-owner (if (is-eq loser challenger-id) (get challenger-owner battle-info) (get opponent-owner battle-info))))
                                    (begin
                                        (update-nft-stats winner loser)
                                        (map-set battle-results battle-id {
                                            winner: winner,
                                            loser: loser,
                                            winner-owner: winner-owner,
                                            loser-owner: loser-owner,
                                            battle-log: "First attack wins"
                                        })
                                        (map-set active-battles battle-id (merge battle-info { status: "completed" }))
                                        (ok winner)
                                    )
                                )
                                (let ((damage2 (calculate-damage (get attack second-stats) (get defense first-stats) random2))
                                      (final-health (if (> damage2 (get health first-stats)) u0 (- (get health first-stats) damage2))))
                                    (if (is-eq final-health u0)
                                        (let ((winner second-attacker)
                                              (loser first-attacker)
                                              (winner-owner (if (is-eq winner challenger-id) (get challenger-owner battle-info) (get opponent-owner battle-info)))
                                              (loser-owner (if (is-eq loser challenger-id) (get challenger-owner battle-info) (get opponent-owner battle-info))))
                                            (begin
                                                (update-nft-stats winner loser)
                                                (map-set battle-results battle-id {
                                                    winner: winner,
                                                    loser: loser,
                                                    winner-owner: winner-owner,
                                                    loser-owner: loser-owner,
                                                    battle-log: "Second attack wins"
                                                })
                                                (map-set active-battles battle-id (merge battle-info { status: "completed" }))
                                                (ok winner)
                                            )
                                        )
                                        (let ((winner (if (> remaining-health final-health) second-attacker first-attacker))
                                              (loser (if (> remaining-health final-health) first-attacker second-attacker))
                                              (winner-owner (if (is-eq winner challenger-id) (get challenger-owner battle-info) (get opponent-owner battle-info)))
                                              (loser-owner (if (is-eq loser challenger-id) (get challenger-owner battle-info) (get opponent-owner battle-info))))
                                            (begin
                                                (update-nft-stats winner loser)
                                                (map-set battle-results battle-id {
                                                    winner: winner,
                                                    loser: loser,
                                                    winner-owner: winner-owner,
                                                    loser-owner: loser-owner,
                                                    battle-log: "Battle decided by remaining health"
                                                })
                                                (map-set active-battles battle-id (merge battle-info { status: "completed" }))
                                                (ok winner)
                                            )
                                        )
                                    )
                                )
                            )
                        )
                    )
                )
            )
        )
    )
)

(define-public (get-leaderboard (token-id uint))
    (match (map-get? nft-attributes token-id)
        stats (ok { 
            name: (get name stats),
            wins: (get wins stats),
            losses: (get losses stats),
            win-rate: (if (is-eq (+ (get wins stats) (get losses stats)) u0)
                         u0
                         (/ (* (get wins stats) u100) (+ (get wins stats) (get losses stats)))),
            level: (get level stats),
            experience: (get experience stats),
            next-level-exp: (* (get level stats) u200)
        })
        err-nft-not-found
    )
)

(define-read-only (get-nft-level (token-id uint))
    (match (map-get? nft-attributes token-id)
        stats (ok (get level stats))
        err-nft-not-found
    )
)

(define-read-only (get-nft-experience (token-id uint))
    (match (map-get? nft-attributes token-id)
        stats (ok (get experience stats))
        err-nft-not-found
    )
)

(define-read-only (get-marketplace-listing (token-id uint))
    (map-get? marketplace-listings token-id)
)

(define-read-only (is-nft-listed (token-id uint))
    (match (map-get? marketplace-listings token-id)
        listing (get is-active listing)
        false
    )
)

(define-public (list-nft-for-sale (token-id uint) (price uint))
    (let ((nft-owner (unwrap! (nft-get-owner? battle-nft token-id) err-nft-not-found)))
        (begin
            (asserts! (is-eq tx-sender nft-owner) err-not-owner)
            (asserts! (> price u0) err-invalid-price)
            (asserts! (not (is-nft-listed token-id)) err-already-listed)
            (map-set marketplace-listings token-id {
                seller: tx-sender,
                price: price,
                is-active: true
            })
            (ok true)
        )
    )
)

(define-public (cancel-nft-listing (token-id uint))
    (let ((listing (unwrap! (map-get? marketplace-listings token-id) err-not-listed)))
        (begin
            (asserts! (is-eq tx-sender (get seller listing)) err-not-owner)
            (asserts! (get is-active listing) err-not-listed)
            (map-set marketplace-listings token-id 
                (merge listing { is-active: false }))
            (ok true)
        )
    )
)

(define-public (buy-nft (token-id uint))
    (let ((listing (unwrap! (map-get? marketplace-listings token-id) err-not-listed)))
        (let ((seller (get seller listing))
              (price (get price listing)))
            (begin
                (asserts! (get is-active listing) err-not-listed)
                (asserts! (not (is-eq tx-sender seller)) err-not-owner)
                (try! (stx-transfer? price tx-sender seller))
                (try! (nft-transfer? battle-nft token-id seller tx-sender))
                (map-set marketplace-listings token-id 
                    (merge listing { is-active: false }))
                (ok true)
            )
        )
    )
)