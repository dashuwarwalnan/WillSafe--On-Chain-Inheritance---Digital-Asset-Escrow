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
        (asserts! (not (is-eq oracle 'SP000000000000000000002Q6VF78))
            err-invalid-amount
        )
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
        (asserts! (not (is-eq user 'SP000000000000000000002Q6VF78))
            err-invalid-amount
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

(define-public (request-inheritance-claim (deceased principal))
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
            (verification (map-get? BeneficiaryVerifications {
                deceased: deceased,
                heir: tx-sender,
            }))
            (inheritance-limit (default-to claim-amount
                (map-get? InheritanceLimits {
                    user: deceased,
                    heir: tx-sender,
                })
            ))
            (final-amount (if (<= claim-amount inheritance-limit)
                claim-amount
                inheritance-limit
            ))
        )
        (asserts!
            (or
                (>= inactivity (var-get inactivity-period))
                (>= death-votes (var-get oracle-threshold))
            )
            err-still-active
        )
        (asserts!
            (and (is-some verification) (get verified (unwrap-panic verification)))
            err-not-verified
        )
        (ok (map-set ClaimRequests {
            deceased: deceased,
            heir: tx-sender,
        } {
            amount: final-amount,
            request-time: current-time,
            claim-type: "STX",
        }))
    )
)

(define-public (claim-inheritance (deceased principal))
    (let (
            (claim-request (unwrap!
                (map-get? ClaimRequests {
                    deceased: deceased,
                    heir: tx-sender,
                })
                err-not-registered
            ))
            (user-data (unwrap! (map-get? Users deceased) err-not-registered))
            (current-time burn-block-height)
            (request-time (get request-time claim-request))
            (time-elapsed (- current-time request-time))
            (claim-amount (get amount claim-request))
        )
        (asserts! (not (is-eq deceased 'SP000000000000000000002Q6VF78))
            err-invalid-amount
        )
        (asserts! (>= time-elapsed claim-delay-period) err-claim-locked)
        (asserts! (is-eq (get claim-type claim-request) "STX") err-invalid-amount)
        (try! (as-contract (stx-transfer? claim-amount (as-contract tx-sender) tx-sender)))
        (map-delete ClaimRequests {
            deceased: deceased,
            heir: tx-sender,
        })
        (ok (map-set Users deceased
            (merge user-data { balance: (- (get balance user-data) claim-amount) })
        ))
    )
)

(define-public (update-inactivity-period (new-period uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> new-period u0) err-invalid-amount)
        (ok (var-set inactivity-period new-period))
    )
)

(define-public (update-oracle-threshold (new-threshold uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> new-threshold u0) err-invalid-amount)
        (ok (var-set oracle-threshold new-threshold))
    )
)

(define-read-only (get-user-data (user principal))
    (map-get? Users user)
)

(define-read-only (get-death-confirmations (user principal))
    (default-to u0 (map-get? DeathConfirmations user))
)

(define-constant err-emergency-cooldown (err u109))
(define-constant err-insufficient-withdrawal (err u110))
(define-constant emergency-cooldown-period u144)

(define-map EmergencyWithdrawals
    principal
    uint
)

(define-public (emergency-withdraw (amount uint))
    (let (
            (user-data (unwrap! (map-get? Users tx-sender) err-not-registered))
            (current-time burn-block-height)
            (last-emergency (default-to u0 (map-get? EmergencyWithdrawals tx-sender)))
            (time-since-last (- current-time last-emergency))
        )
        (asserts! (>= time-since-last emergency-cooldown-period)
            err-emergency-cooldown
        )
        (asserts! (<= amount (get balance user-data)) err-insufficient-withdrawal)
        (asserts! (> amount u0) err-invalid-amount)
        (try! (as-contract (stx-transfer? amount (as-contract tx-sender) tx-sender)))
        (map-set EmergencyWithdrawals tx-sender current-time)
        (ok (map-set Users tx-sender
            (merge user-data {
                balance: (- (get balance user-data) amount),
                last-active: current-time,
            })
        ))
    )
)

(define-public (partial-withdraw (amount uint))
    (let (
            (user-data (unwrap! (map-get? Users tx-sender) err-not-registered))
            (current-balance (get balance user-data))
            (max-withdrawal (/ (* current-balance max-withdrawal-percentage) u100))
        )
        (asserts! (> amount u0) err-invalid-amount)
        (asserts! (<= amount max-withdrawal) err-withdrawal-limit)
        (try! (as-contract (stx-transfer? amount (as-contract tx-sender) tx-sender)))
        (ok (map-set Users tx-sender
            (merge user-data {
                balance: (- current-balance amount),
                last-active: burn-block-height,
            })
        ))
    )
)

(define-read-only (get-emergency-withdrawal-status (user principal))
    (let (
            (last-emergency (default-to u0 (map-get? EmergencyWithdrawals user)))
            (current-time burn-block-height)
            (time-since-last (- current-time last-emergency))
        )
        {
            last-withdrawal: last-emergency,
            blocks-until-next: (if (>= time-since-last emergency-cooldown-period)
                u0
                (- emergency-cooldown-period time-since-last)
            ),
            can-withdraw: (>= time-since-last emergency-cooldown-period),
        }
    )
)

(define-constant err-heir-update-cooldown (err u111))
(define-constant err-same-heir-config (err u112))
(define-constant err-invalid-token (err u113))
(define-constant err-token-transfer-failed (err u114))
(define-constant err-verification-failed (err u115))
(define-constant err-already-verified (err u116))
(define-constant err-not-verified (err u117))
(define-constant err-claim-locked (err u118))
(define-constant err-withdrawal-limit (err u119))
(define-constant err-inheritance-limit (err u120))
(define-constant heir-update-cooldown u1008)
(define-constant claim-delay-period u1008)
(define-constant max-withdrawal-percentage u50)

(define-map HeirUpdates
    principal
    uint
)

(define-map TokenBalances
    {
        user: principal,
        token: principal,
    }
    uint
)

(define-map SupportedTokens
    principal
    bool
)

(define-map BeneficiaryVerifications
    {
        deceased: principal,
        heir: principal,
    }
    {
        verified: bool,
        verification-hash: (buff 64),
        verification-time: uint,
    }
)

(define-map ClaimRequests
    {
        deceased: principal,
        heir: principal,
    }
    {
        amount: uint,
        request-time: uint,
        claim-type: (string-ascii 10),
    }
)

(define-map InheritanceLimits
    {
        user: principal,
        heir: principal,
    }
    uint
)

(define-public (update-heirs
        (new-heirs (list 10 principal))
        (new-shares (list 10 uint))
    )
    (let (
            (user-data (unwrap! (map-get? Users tx-sender) err-not-registered))
            (current-time burn-block-height)
            (last-update (default-to u0 (map-get? HeirUpdates tx-sender)))
            (time-since-update (- current-time last-update))
            (new-total-shares (fold + new-shares u0))
        )
        (asserts! (>= time-since-update heir-update-cooldown)
            err-heir-update-cooldown
        )
        (asserts! (> (len new-heirs) u0) err-invalid-heir)
        (asserts! (is-eq (len new-heirs) (len new-shares)) err-invalid-heir)
        (asserts! (> new-total-shares u0) err-invalid-amount)
        (map-set HeirUpdates tx-sender current-time)
        (ok (map-set Users tx-sender
            (merge user-data {
                heirs: new-heirs,
                heir-shares: new-shares,
                total-shares: new-total-shares,
                last-active: current-time,
            })
        ))
    )
)

(define-public (add-heir
        (new-heir principal)
        (heir-share uint)
    )
    (let (
            (user-data (unwrap! (map-get? Users tx-sender) err-not-registered))
            (current-heirs (get heirs user-data))
            (current-shares (get heir-shares user-data))
            (current-time burn-block-height)
            (last-update (default-to u0 (map-get? HeirUpdates tx-sender)))
            (time-since-update (- current-time last-update))
        )
        (asserts! (>= time-since-update heir-update-cooldown)
            err-heir-update-cooldown
        )
        (asserts! (> heir-share u0) err-invalid-amount)
        (asserts! (< (len current-heirs) u10) err-invalid-heir)
        (asserts! (is-none (index-of current-heirs new-heir)) err-invalid-heir)
        (let (
                (updated-heirs (unwrap! (as-max-len? (append current-heirs new-heir) u10)
                    err-invalid-heir
                ))
                (updated-shares (unwrap! (as-max-len? (append current-shares heir-share) u10)
                    err-invalid-amount
                ))
                (new-total-shares (+ (get total-shares user-data) heir-share))
            )
            (map-set HeirUpdates tx-sender current-time)
            (ok (map-set Users tx-sender
                (merge user-data {
                    heirs: updated-heirs,
                    heir-shares: updated-shares,
                    total-shares: new-total-shares,
                    last-active: current-time,
                })
            ))
        )
    )
)

(define-public (remove-heir (heir-to-remove principal))
    (let (
            (user-data (unwrap! (map-get? Users tx-sender) err-not-registered))
            (current-heirs (get heirs user-data))
            (current-shares (get heir-shares user-data))
            (current-time burn-block-height)
            (last-update (default-to u0 (map-get? HeirUpdates tx-sender)))
            (time-since-update (- current-time last-update))
            (heir-index (unwrap! (index-of current-heirs heir-to-remove) err-not-heir))
            (heir-share (unwrap! (element-at current-shares heir-index) err-not-heir))
        )
        (asserts! (>= time-since-update heir-update-cooldown)
            err-heir-update-cooldown
        )
        (asserts! (> (len current-heirs) u1) err-invalid-heir)
        (asserts! (not (is-eq heir-to-remove 'SP000000000000000000002Q6VF78))
            err-invalid-amount
        )
        (let (
                (updated-heirs (filter-heir current-heirs heir-to-remove))
                (updated-shares (filter-share current-shares current-heirs heir-to-remove))
                (new-total-shares (- (get total-shares user-data) heir-share))
            )
            (map-set HeirUpdates tx-sender current-time)
            (ok (map-set Users tx-sender
                (merge user-data {
                    heirs: updated-heirs,
                    heir-shares: updated-shares,
                    total-shares: new-total-shares,
                    last-active: current-time,
                })
            ))
        )
    )
)

(define-private (filter-heir
        (heirs (list 10 principal))
        (heir-to-remove principal)
    )
    (begin
        (var-set heir-to-remove-var heir-to-remove)
        (filter is-not-target-heir heirs)
    )
)

(define-private (filter-share
        (shares (list 10 uint))
        (heirs (list 10 principal))
        (heir-to-remove principal)
    )
    (let ((heir-index (index-of heirs heir-to-remove)))
        (if (is-some heir-index)
            (let ((remove-idx (unwrap-panic heir-index)))
                (get result
                    (fold filter-share-fold (list u0 u1 u2 u3 u4 u5 u6 u7 u8 u9) {
                        shares: shares,
                        remove-idx: remove-idx,
                        result: (list),
                    })
                )
            )
            shares
        )
    )
)

(define-data-var heir-to-remove-var principal 'SP000000000000000000002Q6VF78)

(define-private (is-not-target-heir (heir principal))
    (not (is-eq heir (var-get heir-to-remove-var)))
)

(define-private (filter-share-fold
        (idx uint)
        (acc {
            shares: (list 10 uint),
            remove-idx: uint,
            result: (list 10 uint),
        })
    )
    (if (not (is-eq idx (get remove-idx acc)))
        (let ((share-opt (element-at (get shares acc) idx)))
            (if (is-some share-opt)
                (merge acc { result: (unwrap-panic (as-max-len? (append (get result acc) (unwrap-panic share-opt))
                    u10
                )) }
                )
                acc
            )
        )
        acc
    )
)

(define-read-only (get-heir-update-status (user principal))
    (let (
            (last-update (default-to u0 (map-get? HeirUpdates user)))
            (current-time burn-block-height)
            (time-since-update (- current-time last-update))
        )
        {
            last-update: last-update,
            blocks-until-next: (if (>= time-since-update heir-update-cooldown)
                u0
                (- heir-update-cooldown time-since-update)
            ),
            can-update: (>= time-since-update heir-update-cooldown),
        }
    )
)

(define-trait sip-010-trait (
    (transfer
        (uint principal principal (optional (buff 34)))
        (response bool uint)
    )
    (get-name
        ()
        (response (string-ascii 32) uint)
    )
    (get-symbol
        ()
        (response (string-ascii 32) uint)
    )
    (get-decimals
        ()
        (response uint uint)
    )
    (get-balance
        (principal)
        (response uint uint)
    )
    (get-total-supply
        ()
        (response uint uint)
    )
    (get-token-uri
        ()
        (response (optional (string-utf8 256)) uint)
    )
))

(define-public (register-token (token principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (not (is-eq token 'SP000000000000000000002Q6VF78))
            err-invalid-amount
        )
        (ok (map-set SupportedTokens token true))
    )
)

(define-public (deposit-token
        (token <sip-010-trait>)
        (amount uint)
    )
    (let (
            (user-data (unwrap! (map-get? Users tx-sender) err-not-registered))
            (token-contract (contract-of token))
            (is-supported (default-to false (map-get? SupportedTokens token-contract)))
            (current-balance (default-to u0
                (map-get? TokenBalances {
                    user: tx-sender,
                    token: token-contract,
                })
            ))
        )
        (asserts! is-supported err-invalid-token)
        (asserts! (> amount u0) err-invalid-amount)
        (match (contract-call? token transfer amount tx-sender (as-contract tx-sender)
            none
        )
            success (begin
                (map-set TokenBalances {
                    user: tx-sender,
                    token: token-contract,
                }
                    (+ current-balance amount)
                )
                (ok (map-set Users tx-sender
                    (merge user-data { last-active: burn-block-height })
                ))
            )
            error
            err-token-transfer-failed
        )
    )
)

(define-public (withdraw-token
        (token <sip-010-trait>)
        (amount uint)
    )
    (let (
            (user-data (unwrap! (map-get? Users tx-sender) err-not-registered))
            (token-contract (contract-of token))
            (current-balance (default-to u0
                (map-get? TokenBalances {
                    user: tx-sender,
                    token: token-contract,
                })
            ))
        )
        (asserts! (> amount u0) err-invalid-amount)
        (asserts! (<= amount current-balance) err-insufficient-balance)
        (match (as-contract (contract-call? token transfer amount (as-contract tx-sender) tx-sender
            none
        ))
            success (begin
                (map-set TokenBalances {
                    user: tx-sender,
                    token: token-contract,
                }
                    (- current-balance amount)
                )
                (ok (map-set Users tx-sender
                    (merge user-data { last-active: burn-block-height })
                ))
            )
            error
            err-token-transfer-failed
        )
    )
)

(define-public (claim-token-inheritance
        (token <sip-010-trait>)
        (deceased principal)
    )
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
            (token-contract (contract-of token))
            (total-token-balance (default-to u0
                (map-get? TokenBalances {
                    user: deceased,
                    token: token-contract,
                })
            ))
            (claim-amount (/ (* total-token-balance heir-share) total-shares))
            (verification (map-get? BeneficiaryVerifications {
                deceased: deceased,
                heir: tx-sender,
            }))
        )
        (asserts!
            (or
                (>= inactivity (var-get inactivity-period))
                (>= death-votes (var-get oracle-threshold))
            )
            err-still-active
        )
        (asserts!
            (and (is-some verification) (get verified (unwrap-panic verification)))
            err-not-verified
        )
        (asserts! (> claim-amount u0) err-invalid-amount)
        (match (as-contract (contract-call? token transfer claim-amount (as-contract tx-sender)
            tx-sender none
        ))
            success (begin
                (map-set TokenBalances {
                    user: deceased,
                    token: token-contract,
                }
                    (- total-token-balance claim-amount)
                )
                (ok true)
            )
            error
            err-token-transfer-failed
        )
    )
)

(define-read-only (get-token-balance
        (user principal)
        (token principal)
    )
    (default-to u0
        (map-get? TokenBalances {
            user: user,
            token: token,
        })
    )
)

(define-read-only (is-token-supported (token principal))
    (default-to false (map-get? SupportedTokens token))
)

(define-public (verify-beneficiary
        (deceased principal)
        (verification-code (buff 32))
    )
    (let (
            (user-data (unwrap! (map-get? Users deceased) err-not-registered))
            (heirs (get heirs user-data))
            (current-verification (map-get? BeneficiaryVerifications {
                deceased: deceased,
                heir: tx-sender,
            }))
            (expected-hash (sha256 (concat (unwrap-panic (to-consensus-buff? tx-sender))
                (unwrap-panic (to-consensus-buff? deceased))
            )))
        )
        (asserts! (is-some (index-of heirs tx-sender)) err-not-heir)
        (asserts! (is-none current-verification) err-already-verified)
        (asserts! (is-eq verification-code expected-hash) err-verification-failed)
        (ok (map-set BeneficiaryVerifications {
            deceased: deceased,
            heir: tx-sender,
        } {
            verified: true,
            verification-hash: verification-code,
            verification-time: burn-block-height,
        }))
    )
)

(define-public (revoke-beneficiary-verification
        (deceased principal)
        (heir principal)
    )
    (let (
            (user-data (unwrap! (map-get? Users deceased) err-not-registered))
            (heirs (get heirs user-data))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-some (index-of heirs heir)) err-not-heir)
        (ok (map-delete BeneficiaryVerifications {
            deceased: deceased,
            heir: heir,
        }))
    )
)

(define-read-only (get-verification-status
        (deceased principal)
        (heir principal)
    )
    (map-get? BeneficiaryVerifications {
        deceased: deceased,
        heir: heir,
    })
)

(define-read-only (is-heir-verified
        (deceased principal)
        (heir principal)
    )
    (let ((verification (map-get? BeneficiaryVerifications {
            deceased: deceased,
            heir: heir,
        })))
        (if (is-some verification)
            (get verified (unwrap-panic verification))
            false
        )
    )
)

(define-public (set-inheritance-limit
        (heir principal)
        (limit uint)
    )
    (let (
            (user-data (unwrap! (map-get? Users tx-sender) err-not-registered))
            (heirs (get heirs user-data))
        )
        (asserts! (is-some (index-of heirs heir)) err-not-heir)
        (asserts! (> limit u0) err-invalid-amount)
        (ok (map-set InheritanceLimits {
            user: tx-sender,
            heir: heir,
        }
            limit
        ))
    )
)

(define-public (remove-inheritance-limit (heir principal))
    (let (
            (user-data (unwrap! (map-get? Users tx-sender) err-not-registered))
            (heirs (get heirs user-data))
        )
        (asserts! (is-some (index-of heirs heir)) err-not-heir)
        (ok (map-delete InheritanceLimits {
            user: tx-sender,
            heir: heir,
        }))
    )
)

(define-read-only (get-inheritance-limit
        (user principal)
        (heir principal)
    )
    (map-get? InheritanceLimits {
        user: user,
        heir: heir,
    })
)

(define-read-only (get-claim-request
        (deceased principal)
        (heir principal)
    )
    (map-get? ClaimRequests {
        deceased: deceased,
        heir: heir,
    })
)

(define-read-only (can-claim-now
        (deceased principal)
        (heir principal)
    )
    (let ((claim-request (map-get? ClaimRequests {
            deceased: deceased,
            heir: heir,
        })))
        (if (is-some claim-request)
            (let (
                    (request-time (get request-time (unwrap-panic claim-request)))
                    (current-time burn-block-height)
                    (time-elapsed (- current-time request-time))
                )
                (>= time-elapsed claim-delay-period)
            )
            false
        )
    )
)

;; ===============================================
;; DIGITAL ASSET BACKUP SYSTEM
;; ===============================================

;; Error constants for backup system
(define-constant err-backup-not-found (err u200))
(define-constant err-backup-already-exists (err u201))
(define-constant err-invalid-backup-data (err u202))
(define-constant err-backup-expired (err u203))
(define-constant err-unauthorized-backup-access (err u204))
(define-constant err-backup-limit-exceeded (err u205))
(define-constant err-invalid-encryption-key (err u206))
(define-constant err-key-rotation-failed (err u207))

;; Constants for backup system
(define-constant max-backups-per-user u10)
(define-constant backup-expiry-blocks u525600) ;; ~1 year in blocks
(define-constant max-backup-size u1000) ;; Max characters in backup data

;; Data structures for backup system
(define-map DigitalAssetBackups
    {
        user: principal,
        backup-id: (buff 32),
    }
    {
        encrypted-data: (string-utf8 1000),
        backup-type: (string-ascii 50),
        creation-time: uint,
        expiry-time: uint,
        access-count: uint,
        metadata-hash: (buff 32),
        recovery-hints: (string-ascii 200),
    }
)

(define-map BackupAccessLog
    {
        user: principal,
        backup-id: (buff 32),
        accessor: principal,
    }
    {
        access-time: uint,
        access-type: (string-ascii 20),
    }
)

(define-map UserBackupCounts
    principal
    uint
)

(define-map BackupSharedAccess
    {
        user: principal,
        backup-id: (buff 32),
        shared-with: principal,
    }
    {
        granted: bool,
        grant-time: uint,
        access-level: (string-ascii 20), ;; "READ" or "FULL"
    }
)

;; Create encrypted backup of digital asset information
(define-public (create-digital-backup
        (backup-id (buff 32))
        (encrypted-data (string-utf8 1000))
        (backup-type (string-ascii 50))
        (recovery-hints (string-ascii 200))
        (encryption-key-hash (buff 32))
    )
    (let (
            (user tx-sender)
            (current-time burn-block-height)
            (expiry-time (+ current-time backup-expiry-blocks))
            (current-backups (default-to u0 (map-get? UserBackupCounts user)))
            (backup-exists (map-get? DigitalAssetBackups {
                user: user,
                backup-id: backup-id,
            }))
        )
        (asserts! (is-none backup-exists) err-backup-already-exists)
        (asserts! (< current-backups max-backups-per-user)
            err-backup-limit-exceeded
        )
        (asserts! (> (len encrypted-data) u0) err-invalid-backup-data)
        (asserts! (> (len backup-type) u0) err-invalid-backup-data)
        (asserts! (> (len encryption-key-hash) u0) err-invalid-encryption-key)
        (asserts! (<= (len encrypted-data) max-backup-size)
            err-invalid-backup-data
        )

        ;; Generate metadata hash for integrity verification
        (let ((metadata-hash (sha256 (concat (unwrap-panic (to-consensus-buff? user))
                (concat backup-id encryption-key-hash)
            ))))
            ;; Create the backup record
            (map-set DigitalAssetBackups {
                user: user,
                backup-id: backup-id,
            } {
                encrypted-data: encrypted-data,
                backup-type: backup-type,
                creation-time: current-time,
                expiry-time: expiry-time,
                access-count: u0,
                metadata-hash: metadata-hash,
                recovery-hints: recovery-hints,
            })

            ;; Update backup count
            (map-set UserBackupCounts user (+ current-backups u1))

            ;; Log the creation
            (map-set BackupAccessLog {
                user: user,
                backup-id: backup-id,
                accessor: user,
            } {
                access-time: current-time,
                access-type: "CREATE",
            })

            (ok backup-id)
        )
    )
)

;; Retrieve digital asset backup
(define-public (retrieve-digital-backup
        (owner principal)
        (backup-id (buff 32))
        (decryption-key-hash (buff 32))
    )
    (let (
            (backup-data (unwrap!
                (map-get? DigitalAssetBackups {
                    user: owner,
                    backup-id: backup-id,
                })
                err-backup-not-found
            ))
            (current-time burn-block-height)
            (has-access (or
                (is-eq tx-sender owner)
                (is-some (map-get? BackupSharedAccess {
                    user: owner,
                    backup-id: backup-id,
                    shared-with: tx-sender,
                }))
            ))
        )
        ;; Check access permissions
        (asserts! has-access err-unauthorized-backup-access)

        ;; Check if backup hasn't expired
        (asserts! (< current-time (get expiry-time backup-data))
            err-backup-expired
        )

        ;; Verify encryption key hash matches for integrity
        (let ((expected-hash (sha256 (concat (unwrap-panic (to-consensus-buff? owner))
                (concat backup-id decryption-key-hash)
            ))))
            (asserts! (is-eq expected-hash (get metadata-hash backup-data))
                err-invalid-encryption-key
            )

            ;; Update access count and log
            (map-set DigitalAssetBackups {
                user: owner,
                backup-id: backup-id,
            }
                (merge backup-data { access-count: (+ (get access-count backup-data) u1) })
            )

            (map-set BackupAccessLog {
                user: owner,
                backup-id: backup-id,
                accessor: tx-sender,
            } {
                access-time: current-time,
                access-type: "RETRIEVE",
            })

            (ok backup-data)
        )
    )
)

;; Update backup expiry time (owner only)
(define-public (extend-backup-expiry
        (backup-id (buff 32))
        (additional-blocks uint)
    )
    (let (
            (backup-data (unwrap!
                (map-get? DigitalAssetBackups {
                    user: tx-sender,
                    backup-id: backup-id,
                })
                err-backup-not-found
            ))
            (current-expiry (get expiry-time backup-data))
            (new-expiry (+ current-expiry additional-blocks))
        )
        (asserts! (> additional-blocks u0) err-invalid-backup-data)
        (asserts! (<= additional-blocks backup-expiry-blocks)
            err-invalid-backup-data
        )

        (ok (map-set DigitalAssetBackups {
            user: tx-sender,
            backup-id: backup-id,
        }
            (merge backup-data { expiry-time: new-expiry })
        ))
    )
)

;; Grant backup access to another user
(define-public (grant-backup-access
        (backup-id (buff 32))
        (grantee principal)
        (access-level (string-ascii 20))
    )
    (let (
            (backup-exists (map-get? DigitalAssetBackups {
                user: tx-sender,
                backup-id: backup-id,
            }))
            (current-time burn-block-height)
        )
        (asserts! (is-some backup-exists) err-backup-not-found)
        (asserts! (not (is-eq tx-sender grantee)) err-invalid-backup-data)
        (asserts! (or (is-eq access-level "READ") (is-eq access-level "FULL"))
            err-invalid-backup-data
        )

        (ok (map-set BackupSharedAccess {
            user: tx-sender,
            backup-id: backup-id,
            shared-with: grantee,
        } {
            granted: true,
            grant-time: current-time,
            access-level: access-level,
        }))
    )
)

;; Revoke backup access
(define-public (revoke-backup-access
        (backup-id (buff 32))
        (grantee principal)
    )
    (let ((backup-exists (map-get? DigitalAssetBackups {
            user: tx-sender,
            backup-id: backup-id,
        })))
        (asserts! (is-some backup-exists) err-backup-not-found)

        (ok (map-delete BackupSharedAccess {
            user: tx-sender,
            backup-id: backup-id,
            shared-with: grantee,
        }))
    )
)

;; Delete backup (owner only)
(define-public (delete-digital-backup (backup-id (buff 32)))
    (let (
            (backup-exists (map-get? DigitalAssetBackups {
                user: tx-sender,
                backup-id: backup-id,
            }))
            (current-backups (default-to u0 (map-get? UserBackupCounts tx-sender)))
        )
        (asserts! (is-some backup-exists) err-backup-not-found)

        ;; Delete backup and update count
        (map-delete DigitalAssetBackups {
            user: tx-sender,
            backup-id: backup-id,
        })

        (map-set UserBackupCounts tx-sender (- current-backups u1))

        ;; Log the deletion
        (map-set BackupAccessLog {
            user: tx-sender,
            backup-id: backup-id,
            accessor: tx-sender,
        } {
            access-time: burn-block-height,
            access-type: "DELETE",
        })

        (ok true)
    )
)

;; Read-only functions for backup system
(define-read-only (get-backup-info
        (user principal)
        (backup-id (buff 32))
    )
    (map-get? DigitalAssetBackups {
        user: user,
        backup-id: backup-id,
    })
)

(define-read-only (get-user-backup-count (user principal))
    (default-to u0 (map-get? UserBackupCounts user))
)

(define-read-only (has-backup-access
        (owner principal)
        (backup-id (buff 32))
        (accessor principal)
    )
    (or
        (is-eq owner accessor)
        (is-some (map-get? BackupSharedAccess {
            user: owner,
            backup-id: backup-id,
            shared-with: accessor,
        }))
    )
)

(define-read-only (get-backup-access-info
        (owner principal)
        (backup-id (buff 32))
        (accessor principal)
    )
    (map-get? BackupSharedAccess {
        user: owner,
        backup-id: backup-id,
        shared-with: accessor,
    })
)

(define-read-only (is-backup-expired
        (user principal)
        (backup-id (buff 32))
    )
    (let ((backup-data (map-get? DigitalAssetBackups {
            user: user,
            backup-id: backup-id,
        })))
        (if (is-some backup-data)
            (> burn-block-height (get expiry-time (unwrap-panic backup-data)))
            true
        )
    )
)

(define-read-only (get-backup-expiry-time
        (user principal)
        (backup-id (buff 32))
    )
    (let ((backup-data (map-get? DigitalAssetBackups {
            user: user,
            backup-id: backup-id,
        })))
        (if (is-some backup-data)
            (some (get expiry-time (unwrap-panic backup-data)))
            none
        )
    )
)

(define-public (rotate-backup-key
        (backup-id (buff 32))
        (old-key-hash (buff 32))
        (new-key-hash (buff 32))
        (new-encrypted-data (string-utf8 1000))
    )
    (let (
            (backup-data (unwrap!
                (map-get? DigitalAssetBackups {
                    user: tx-sender,
                    backup-id: backup-id,
                })
                err-backup-not-found
            ))
            (current-time burn-block-height)
            (expected-old (sha256 (concat (unwrap-panic (to-consensus-buff? tx-sender))
                (concat backup-id old-key-hash)
            )))
            (new-metadata (sha256 (concat (unwrap-panic (to-consensus-buff? tx-sender))
                (concat backup-id new-key-hash)
            )))
        )
        (asserts! (is-eq expected-old (get metadata-hash backup-data))
            err-invalid-encryption-key
        )
        (asserts! (> (len new-encrypted-data) u0) err-invalid-backup-data)
        (asserts! (<= (len new-encrypted-data) max-backup-size)
            err-invalid-backup-data
        )
        (asserts! (> (len new-key-hash) u0) err-invalid-encryption-key)
        (map-set DigitalAssetBackups {
            user: tx-sender,
            backup-id: backup-id,
        }
            (merge backup-data {
                encrypted-data: new-encrypted-data,
                metadata-hash: new-metadata,
            })
        )
        (map-set BackupAccessLog {
            user: tx-sender,
            backup-id: backup-id,
            accessor: tx-sender,
        } {
            access-time: current-time,
            access-type: "ROTATE",
        })
        (ok true)
    )
)
