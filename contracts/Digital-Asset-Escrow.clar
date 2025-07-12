(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-registered (err u101))
(define-constant err-already-registered (err u102))
(define-constant err-invalid-heir (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-insufficient-balance (err u105))
(define-constant err-not-heir (err u106))
(define-constant err-still-active (err u107))
(define-constant err-invalid-proof (err u108))

(define-data-var inactivity-period uint u5256000)
(define-data-var oracle-threshold uint u2)

(define-map Users
    principal
    {
        balance: uint,
        last-active: uint,
        heirs: (list 10 principal),
        heir-shares: (list 10 uint),
        total-shares: uint,
    }
)

(define-map Oracles
    principal
    bool
)

(define-map OracleVotes
    {
        user: principal,
        oracle: principal,
    }
    bool
)

(define-map DeathConfirmations
    principal
    uint
)

(define-public (register-user
        (heirs (list 10 principal))
        (shares (list 10 uint))
    )
    (let (
            (user-exists (map-get? Users tx-sender))
            (total-shares (fold + shares u0))
        )
        (asserts! (is-none user-exists) err-already-registered)
        (asserts! (> (len heirs) u0) err-invalid-heir)
        (asserts! (is-eq (len heirs) (len shares)) err-invalid-heir)
        (asserts! (> total-shares u0) err-invalid-amount)
        (ok (map-set Users tx-sender {
            balance: u0,
            last-active: burn-block-height,
            heirs: heirs,
            heir-shares: shares,
            total-shares: total-shares,
        }))
    )
)

(define-public (deposit (amount uint))
    (let ((user-data (unwrap! (map-get? Users tx-sender) err-not-registered)))
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (ok (map-set Users tx-sender
            (merge user-data {
                balance: (+ (get balance user-data) amount),
                last-active: burn-block-height,
            })
        ))
    )
)

(define-public (update-activity)
    (let ((user-data (unwrap! (map-get? Users tx-sender) err-not-registered)))
        (ok (map-set Users tx-sender
            (merge user-data { last-active: burn-block-height })
        ))
    )
)

(define-public (register-oracle (oracle principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set Oracles oracle true))
    )
)

(define-public (confirm-death (user principal))
    (let (
            (is-oracle (unwrap! (map-get? Oracles tx-sender) err-invalid-proof))
            (current-votes (default-to u0 (map-get? DeathConfirmations user)))
            (has-voted (default-to false
                (map-get? OracleVotes {
                    user: user,
                    oracle: tx-sender,
                })
            ))
        )
        (asserts! (not has-voted) err-invalid-proof)
        (map-set OracleVotes {
            user: user,
            oracle: tx-sender,
        }
            true
        )
        (map-set DeathConfirmations user (+ current-votes u1))
        (ok true)
    )
)

(define-public (claim-inheritance (deceased principal))
    (let (
            (user-data (unwrap! (map-get? Users deceased) err-not-registered))
            (current-time burn-block-height)
            (inactivity (- current-time (get last-active user-data)))
            (death-votes (default-to u0 (map-get? DeathConfirmations deceased)))
            (heirs (get heirs user-data))
            (shares (get heir-shares user-data))
            (total-shares (get total-shares user-data))
            (heir-index (unwrap! (index-of heirs tx-sender) err-not-heir))
            (heir-share (unwrap! (element-at shares heir-index) err-not-heir))
            (claim-amount (/ (* (get balance user-data) heir-share) total-shares))
        )
        (asserts!
            (or
                (>= inactivity (var-get inactivity-period))
                (>= death-votes (var-get oracle-threshold))
            )
            err-still-active
        )
        (try! (as-contract (stx-transfer? claim-amount (as-contract tx-sender) tx-sender)))
        (ok (map-set Users deceased
            (merge user-data { balance: (- (get balance user-data) claim-amount) })
        ))
    )
)

(define-public (update-inactivity-period (new-period uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (var-set inactivity-period new-period))
    )
)

(define-public (update-oracle-threshold (new-threshold uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (var-set oracle-threshold new-threshold))
    )
)

(define-read-only (get-user-data (user principal))
    (map-get? Users user)
)

(define-read-only (get-death-confirmations (user principal))
    (default-to u0 (map-get? DeathConfirmations user))
)
