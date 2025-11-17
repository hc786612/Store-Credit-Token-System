(define-fungible-token store-credit)

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INSUFFICIENT_BALANCE (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_VENDOR_NOT_FOUND (err u103))
(define-constant ERR_CREDIT_EXPIRED (err u104))
(define-constant ERR_INVALID_EXPIRY (err u105))
(define-constant ERR_TRANSFER_FAILED (err u106))
(define-constant ERR_VENDOR_EXISTS (err u107))
(define-constant ERR_INVALID_PRINCIPAL (err u108))

(define-map vendors
    principal
    {
        name: (string-ascii 50),
        active: bool,
        total-issued: uint,
        redemption-rate: uint,
    }
)

(define-map vendor-credits
    {
        vendor: principal,
        holder: principal,
    }
    {
        amount: uint,
        issued-at: uint,
        expires-at: uint,
    }
)

(define-map credit-metadata
    {
        vendor: principal,
        holder: principal,
    }
    {
        last-activity: uint,
        redemption-count: uint,
    }
)

(define-data-var total-vendors uint u0)
(define-data-var platform-fee-rate uint u250)

(define-public (register-vendor
        (name (string-ascii 50))
        (redemption-rate uint)
    )
    (let ((vendor tx-sender))
        (asserts! (> (len name) u0) ERR_INVALID_AMOUNT)
        (asserts! (and (>= redemption-rate u100) (<= redemption-rate u10000))
            ERR_INVALID_AMOUNT
        )
        (asserts! (is-none (map-get? vendors vendor)) ERR_VENDOR_EXISTS)
        (map-set vendors vendor {
            name: name,
            active: true,
            total-issued: u0,
            redemption-rate: redemption-rate,
        })
        (var-set total-vendors (+ (var-get total-vendors) u1))
        (ok true)
    )
)

(define-public (issue-credit
        (recipient principal)
        (amount uint)
        (expiry-blocks uint)
    )
    (let (
            (vendor tx-sender)
            (current-block stacks-block-height)
            (expires-at (+ current-block expiry-blocks))
            (vendor-info (unwrap! (map-get? vendors vendor) ERR_VENDOR_NOT_FOUND))
            (platform-fee (/ (* amount (var-get platform-fee-rate)) u10000))
            (net-amount (- amount platform-fee))
        )
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (asserts! (> expiry-blocks u0) ERR_INVALID_EXPIRY)
        (asserts! (get active vendor-info) ERR_UNAUTHORIZED)
        (asserts! (not (is-eq vendor recipient)) ERR_INVALID_PRINCIPAL)
        (try! (ft-mint? store-credit net-amount recipient))
        (map-set vendor-credits {
            vendor: vendor,
            holder: recipient,
        } {
            amount: net-amount,
            issued-at: current-block,
            expires-at: expires-at,
        })
        (map-set credit-metadata {
            vendor: vendor,
            holder: recipient,
        } {
            last-activity: current-block,
            redemption-count: u0,
        })
        (map-set vendors vendor
            (merge vendor-info { total-issued: (+ (get total-issued vendor-info) net-amount) })
        )
        (ok net-amount)
    )
)

(define-public (redeem-credit
        (vendor principal)
        (amount uint)
    )
    (let (
            (holder tx-sender)
            (current-block stacks-block-height)
            (credit-info (unwrap!
                (map-get? vendor-credits {
                    vendor: vendor,
                    holder: holder,
                })
                ERR_VENDOR_NOT_FOUND
            ))
            (metadata (default-to {
                last-activity: u0,
                redemption-count: u0,
            }
                (map-get? credit-metadata {
                    vendor: vendor,
                    holder: holder,
                })
            ))
            (vendor-info (unwrap! (map-get? vendors vendor) ERR_VENDOR_NOT_FOUND))
        )
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (asserts! (>= (get amount credit-info) amount) ERR_INSUFFICIENT_BALANCE)
        (asserts! (< current-block (get expires-at credit-info))
            ERR_CREDIT_EXPIRED
        )
        (asserts! (get active vendor-info) ERR_UNAUTHORIZED)
        (try! (ft-burn? store-credit amount holder))
        (map-set vendor-credits {
            vendor: vendor,
            holder: holder,
        }
            (merge credit-info { amount: (- (get amount credit-info) amount) })
        )
        (map-set credit-metadata {
            vendor: vendor,
            holder: holder,
        }
            (merge metadata {
                last-activity: current-block,
                redemption-count: (+ (get redemption-count metadata) u1),
            })
        )
        (ok amount)
    )
)

(define-public (transfer-credit
        (recipient principal)
        (vendor principal)
        (amount uint)
    )
    (let (
            (sender tx-sender)
            (current-block stacks-block-height)
            (sender-credit (unwrap!
                (map-get? vendor-credits {
                    vendor: vendor,
                    holder: sender,
                })
                ERR_VENDOR_NOT_FOUND
            ))
            (recipient-credit (default-to {
                amount: u0,
                issued-at: current-block,
                expires-at: (get expires-at sender-credit),
            }
                (map-get? vendor-credits {
                    vendor: vendor,
                    holder: recipient,
                })
            ))
        )
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (asserts! (not (is-eq sender recipient)) ERR_INVALID_PRINCIPAL)
        (asserts! (>= (get amount sender-credit) amount) ERR_INSUFFICIENT_BALANCE)
        (asserts! (< current-block (get expires-at sender-credit))
            ERR_CREDIT_EXPIRED
        )
        (try! (ft-transfer? store-credit amount sender recipient))
        (map-set vendor-credits {
            vendor: vendor,
            holder: sender,
        }
            (merge sender-credit { amount: (- (get amount sender-credit) amount) })
        )
        (map-set vendor-credits {
            vendor: vendor,
            holder: recipient,
        }
            (merge recipient-credit { amount: (+ (get amount recipient-credit) amount) })
        )
        (ok amount)
    )
)

(define-public (batch-issue-credits
        (recipients (list 10 {
            recipient: principal,
            amount: uint,
        }))
        (expiry-blocks uint)
    )
    (let ((vendor tx-sender))
        (asserts! (is-some (map-get? vendors vendor)) ERR_VENDOR_NOT_FOUND)
        (fold batch-issue-helper recipients (ok u0))
    )
)

(define-private (batch-issue-helper
        (recipient-data {
            recipient: principal,
            amount: uint,
        })
        (prev-result (response uint uint))
    )
    (match prev-result
        success (issue-credit (get recipient recipient-data) (get amount recipient-data)
            u144
        )
        error (err error)
    )
)

(define-public (update-vendor-status
        (vendor principal)
        (active bool)
    )
    (let ((vendor-info (unwrap! (map-get? vendors vendor) ERR_VENDOR_NOT_FOUND)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (map-set vendors vendor (merge vendor-info { active: active }))
        (ok active)
    )
)

(define-public (set-platform-fee (new-rate uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (<= new-rate u1000) ERR_INVALID_AMOUNT)
        (var-set platform-fee-rate new-rate)
        (ok new-rate)
    )
)

(define-read-only (get-vendor-info (vendor principal))
    (map-get? vendors vendor)
)

(define-read-only (get-credit-balance
        (vendor principal)
        (holder principal)
    )
    (match (map-get? vendor-credits {
        vendor: vendor,
        holder: holder,
    })
        credit-info (some (get amount credit-info))
        none
    )
)

(define-read-only (get-credit-details
        (vendor principal)
        (holder principal)
    )
    (map-get? vendor-credits {
        vendor: vendor,
        holder: holder,
    })
)

(define-read-only (is-vendor-credit-expired
        (vendor principal)
        (holder principal)
    )
    (match (map-get? vendor-credits {
        vendor: vendor,
        holder: holder,
    })
        credit-info (>= stacks-block-height (get expires-at credit-info))
        true
    )
)

(define-read-only (get-total-supply)
    (ft-get-supply store-credit)
)

(define-read-only (get-balance (account principal))
    (ft-get-balance store-credit account)
)

(define-read-only (get-platform-stats)
    {
        total-vendors: (var-get total-vendors),
        platform-fee-rate: (var-get platform-fee-rate),
        total-supply: (ft-get-supply store-credit),
    }
)

(define-read-only (calculate-redemption-value
        (vendor principal)
        (amount uint)
    )
    (match (map-get? vendors vendor)
        vendor-info (ok (/ (* amount (get redemption-rate vendor-info)) u10000))
        ERR_VENDOR_NOT_FOUND
    )
)

(define-read-only (get-credit-metadata
        (vendor principal)
        (holder principal)
    )
    (map-get? credit-metadata {
        vendor: vendor,
        holder: holder,
    })
)
(define-constant ERR_EXPIRED_CREDITS (err u109))
(define-constant ERR_INVALID_EXPIRATION (err u110))
(define-constant ERR_NOT_AUTHORIZED (err u111))

(define-data-var contract-owner principal tx-sender)
(define-data-var default-expiration-blocks uint u144000)

(define-map credit-expiration
    {
        user: principal,
        credit-id: uint,
    }
    {
        expiration-block: uint,
        amount: uint,
    }
)

(define-map user-credit-counter
    principal
    uint
)

(define-public (issue-expiring-credit
        (recipient principal)
        (amount uint)
        (expiration-blocks uint)
    )
    (let (
            (current-block stacks-block-height)
            (expiration-block (+ current-block expiration-blocks))
            (credit-counter (default-to u0 (map-get? user-credit-counter recipient)))
            (new-credit-id (+ credit-counter u1))
        )
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_NOT_AUTHORIZED)
        (asserts! (> expiration-blocks u0) ERR_INVALID_EXPIRATION)
        (asserts! (> amount u0) ERR_INVALID_EXPIRATION)
        (map-set credit-expiration {
            user: recipient,
            credit-id: new-credit-id,
        } {
            expiration-block: expiration-block,
            amount: amount,
        })
        (map-set user-credit-counter recipient new-credit-id)
        (ok new-credit-id)
    )
)

(define-public (use-expiring-credit
        (credit-id uint)
        (amount-to-use uint)
    )
    (let (
            (credit-key {
                user: tx-sender,
                credit-id: credit-id,
            })
            (credit-data (unwrap! (map-get? credit-expiration credit-key)
                ERR_INVALID_EXPIRATION
            ))
            (current-amount (get amount credit-data))
            (expiration-block (get expiration-block credit-data))
        )
        (asserts! (>= stacks-block-height expiration-block) ERR_EXPIRED_CREDITS)
        (asserts! (>= current-amount amount-to-use) ERR_INVALID_EXPIRATION)
        (if (is-eq current-amount amount-to-use)
            (map-delete credit-expiration credit-key)
            (map-set credit-expiration credit-key {
                expiration-block: expiration-block,
                amount: (- current-amount amount-to-use),
            })
        )
        (ok amount-to-use)
    )
)

(define-public (cleanup-expired-credits
        (user principal)
        (credit-id uint)
    )
    (let (
            (credit-key {
                user: user,
                credit-id: credit-id,
            })
            (credit-data (unwrap! (map-get? credit-expiration credit-key)
                ERR_INVALID_EXPIRATION
            ))
            (expiration-block (get expiration-block credit-data))
        )
        (asserts! (< expiration-block stacks-block-height) ERR_INVALID_EXPIRATION)
        (map-delete credit-expiration credit-key)
        (ok true)
    )
)

(define-read-only (get-credit-info
        (user principal)
        (credit-id uint)
    )
    (map-get? credit-expiration {
        user: user,
        credit-id: credit-id,
    })
)

(define-read-only (is-credit-expired
        (user principal)
        (credit-id uint)
    )
    (match (map-get? credit-expiration {
        user: user,
        credit-id: credit-id,
    })
        credit-data (< (get expiration-block credit-data) stacks-block-height)
        false
    )
)

(define-public (set-default-expiration (blocks uint))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_NOT_AUTHORIZED)
        (asserts! (> blocks u0) ERR_INVALID_EXPIRATION)
        (var-set default-expiration-blocks blocks)
        (ok true)
    )
)

(define-read-only (get-default-expiration)
    (var-get default-expiration-blocks)
)
(define-constant ERR_MERCHANT_NOT_FOUND (err u200))
(define-constant ERR_INSUFFICIENT_CREDITS (err u201))
(define-constant ERR_INVALID_EXCHANGE_RATE (err u202))
(define-constant ERR_NOT_MERCHANT_OWNER (err u203))
(define-constant ERR_MERCHANT_ALREADY_EXISTS (err u204))

(define-data-var platform-owner principal tx-sender)

(define-map merchants
    principal
    {
        name: (string-ascii 50),
        active: bool,
        total-credits-issued: uint,
        total-credits-redeemed: uint,
    }
)

(define-map merchant-credits
    {
        merchant: principal,
        user: principal,
    }
    uint
)

(define-map exchange-rates
    {
        from-merchant: principal,
        to-merchant: principal,
    }
    uint
)

(define-map merchant-balances
    principal
    uint
)

(define-public (register-merchant
        (merchant principal)
        (name (string-ascii 50))
    )
    (begin
        (asserts! (is-eq tx-sender (var-get platform-owner))
            ERR_NOT_MERCHANT_OWNER
        )
        (asserts! (is-none (map-get? merchants merchant))
            ERR_MERCHANT_ALREADY_EXISTS
        )
        (map-set merchants merchant {
            name: name,
            active: true,
            total-credits-issued: u0,
            total-credits-redeemed: u0,
        })
        (map-set merchant-balances merchant u0)
        (ok true)
    )
)

(define-public (issue-merchant-credits
        (user principal)
        (amount uint)
    )
    (let (
            (merchant-data (unwrap! (map-get? merchants tx-sender) ERR_MERCHANT_NOT_FOUND))
            (current-credits (default-to u0
                (map-get? merchant-credits {
                    merchant: tx-sender,
                    user: user,
                })
            ))
            (new-total-issued (+ (get total-credits-issued merchant-data) amount))
        )
        (asserts! (get active merchant-data) ERR_MERCHANT_NOT_FOUND)
        (asserts! (> amount u0) ERR_INSUFFICIENT_CREDITS)
        (map-set merchant-credits {
            merchant: tx-sender,
            user: user,
        }
            (+ current-credits amount)
        )
        (map-set merchants tx-sender
            (merge merchant-data { total-credits-issued: new-total-issued })
        )
        (ok amount)
    )
)

(define-public (exchange-credits
        (from-merchant principal)
        (to-merchant principal)
        (amount uint)
    )
    (let (
            (user-credits (default-to u0
                (map-get? merchant-credits {
                    merchant: from-merchant,
                    user: tx-sender,
                })
            ))
            (exchange-rate (default-to u100
                (map-get? exchange-rates {
                    from-merchant: from-merchant,
                    to-merchant: to-merchant,
                })
            ))
            (exchanged-amount (/ (* amount exchange-rate) u100))
            (current-to-credits (default-to u0
                (map-get? merchant-credits {
                    merchant: to-merchant,
                    user: tx-sender,
                })
            ))
        )
        (asserts! (is-some (map-get? merchants from-merchant))
            ERR_MERCHANT_NOT_FOUND
        )
        (asserts! (is-some (map-get? merchants to-merchant))
            ERR_MERCHANT_NOT_FOUND
        )
        (asserts! (>= user-credits amount) ERR_INSUFFICIENT_CREDITS)
        (asserts! (> exchange-rate u0) ERR_INVALID_EXCHANGE_RATE)
        (map-set merchant-credits {
            merchant: from-merchant,
            user: tx-sender,
        }
            (- user-credits amount)
        )
        (map-set merchant-credits {
            merchant: to-merchant,
            user: tx-sender,
        }
            (+ current-to-credits exchanged-amount)
        )
        (ok exchanged-amount)
    )
)

(define-public (redeem-credits
        (merchant principal)
        (amount uint)
    )
    (let (
            (merchant-data (unwrap! (map-get? merchants merchant) ERR_MERCHANT_NOT_FOUND))
            (user-credits (default-to u0
                (map-get? merchant-credits {
                    merchant: merchant,
                    user: tx-sender,
                })
            ))
            (new-total-redeemed (+ (get total-credits-redeemed merchant-data) amount))
        )
        (asserts! (get active merchant-data) ERR_MERCHANT_NOT_FOUND)
        (asserts! (>= user-credits amount) ERR_INSUFFICIENT_CREDITS)
        (map-set merchant-credits {
            merchant: merchant,
            user: tx-sender,
        }
            (- user-credits amount)
        )
        (map-set merchants merchant
            (merge merchant-data { total-credits-redeemed: new-total-redeemed })
        )
        (ok amount)
    )
)

(define-public (set-exchange-rate
        (to-merchant principal)
        (rate uint)
    )
    (begin
        (asserts! (is-some (map-get? merchants tx-sender)) ERR_MERCHANT_NOT_FOUND)
        (asserts! (is-some (map-get? merchants to-merchant))
            ERR_MERCHANT_NOT_FOUND
        )
        (asserts! (> rate u0) ERR_INVALID_EXCHANGE_RATE)
        (map-set exchange-rates {
            from-merchant: tx-sender,
            to-merchant: to-merchant,
        }
            rate
        )
        (ok true)
    )
)

(define-read-only (get-user-credits
        (merchant principal)
        (user principal)
    )
    (default-to u0
        (map-get? merchant-credits {
            merchant: merchant,
            user: user,
        })
    )
)

(define-read-only (get-merchant-info (merchant principal))
    (map-get? merchants merchant)
)

(define-read-only (get-exchange-rate
        (from-merchant principal)
        (to-merchant principal)
    )
    (default-to u100
        (map-get? exchange-rates {
            from-merchant: from-merchant,
            to-merchant: to-merchant,
        })
    )
)

(define-public (toggle-merchant-status (merchant principal))
    (let ((merchant-data (unwrap! (map-get? merchants merchant) ERR_MERCHANT_NOT_FOUND)))
        (asserts! (is-eq tx-sender (var-get platform-owner))
            ERR_NOT_MERCHANT_OWNER
        )
        (map-set merchants merchant
            (merge merchant-data { active: (not (get active merchant-data)) })
        )
        (ok true)
    )
)

(define-constant ERR_POOL_NOT_FOUND (err u300))
(define-constant ERR_POOL_ALREADY_EXISTS (err u301))
(define-constant ERR_NOT_POOL_MEMBER (err u302))
(define-constant ERR_INSUFFICIENT_POOL_BALANCE (err u303))
(define-constant ERR_POOL_INACTIVE (err u304))

(define-data-var pool-counter uint u0)

(define-map credit-pools
    uint
    {
        creator: principal,
        merchant: principal,
        total-balance: uint,
        active: bool,
        created-at: uint,
    }
)

(define-map pool-members
    {
        pool-id: uint,
        member: principal,
    }
    {
        contributed: uint,
        can-spend: bool,
    }
)

(define-public (create-credit-pool
        (merchant principal)
        (initial-contribution uint)
    )
    (let (
            (pool-id (+ (var-get pool-counter) u1))
            (user-credits (default-to u0
                (map-get? merchant-credits {
                    merchant: merchant,
                    user: tx-sender,
                })
            ))
        )
        (asserts! (is-some (map-get? merchants merchant)) ERR_MERCHANT_NOT_FOUND)
        (asserts! (>= user-credits initial-contribution) ERR_INSUFFICIENT_CREDITS)
        (map-set credit-pools pool-id {
            creator: tx-sender,
            merchant: merchant,
            total-balance: initial-contribution,
            active: true,
            created-at: stacks-block-height,
        })
        (map-set pool-members {
            pool-id: pool-id,
            member: tx-sender,
        } {
            contributed: initial-contribution,
            can-spend: true,
        })
        (map-set merchant-credits {
            merchant: merchant,
            user: tx-sender,
        }
            (- user-credits initial-contribution)
        )
        (var-set pool-counter pool-id)
        (ok pool-id)
    )
)

(define-public (contribute-to-pool
        (pool-id uint)
        (amount uint)
    )
    (let (
            (pool-data (unwrap! (map-get? credit-pools pool-id) ERR_POOL_NOT_FOUND))
            (merchant (get merchant pool-data))
            (user-credits (default-to u0
                (map-get? merchant-credits {
                    merchant: merchant,
                    user: tx-sender,
                })
            ))
            (existing-member (map-get? pool-members {
                pool-id: pool-id,
                member: tx-sender,
            }))
            (current-contribution (match existing-member
                member-data (get contributed member-data)
                u0
            ))
        )
        (asserts! (get active pool-data) ERR_POOL_INACTIVE)
        (asserts! (>= user-credits amount) ERR_INSUFFICIENT_CREDITS)
        (map-set pool-members {
            pool-id: pool-id,
            member: tx-sender,
        } {
            contributed: (+ current-contribution amount),
            can-spend: true,
        })
        (map-set credit-pools pool-id
            (merge pool-data { total-balance: (+ (get total-balance pool-data) amount) })
        )
        (map-set merchant-credits {
            merchant: merchant,
            user: tx-sender,
        }
            (- user-credits amount)
        )
        (ok amount)
    )
)

(define-public (spend-from-pool
        (pool-id uint)
        (amount uint)
    )
    (let (
            (pool-data (unwrap! (map-get? credit-pools pool-id) ERR_POOL_NOT_FOUND))
            (member-data (unwrap!
                (map-get? pool-members {
                    pool-id: pool-id,
                    member: tx-sender,
                })
                ERR_NOT_POOL_MEMBER
            ))
            (merchant (get merchant pool-data))
            (merchant-data (unwrap! (map-get? merchants merchant) ERR_MERCHANT_NOT_FOUND))
        )
        (asserts! (get active pool-data) ERR_POOL_INACTIVE)
        (asserts! (get can-spend member-data) ERR_NOT_POOL_MEMBER)
        (asserts! (>= (get total-balance pool-data) amount)
            ERR_INSUFFICIENT_POOL_BALANCE
        )
        (asserts! (get active merchant-data) ERR_MERCHANT_NOT_FOUND)
        (map-set credit-pools pool-id
            (merge pool-data { total-balance: (- (get total-balance pool-data) amount) })
        )
        (map-set merchants merchant
            (merge merchant-data { total-credits-redeemed: (+ (get total-credits-redeemed merchant-data) amount) })
        )
        (ok amount)
    )
)

(define-public (set-spending-permission
        (pool-id uint)
        (member principal)
        (can-spend bool)
    )
    (let (
            (pool-data (unwrap! (map-get? credit-pools pool-id) ERR_POOL_NOT_FOUND))
            (member-data (unwrap!
                (map-get? pool-members {
                    pool-id: pool-id,
                    member: member,
                })
                ERR_NOT_POOL_MEMBER
            ))
        )
        (asserts! (is-eq tx-sender (get creator pool-data))
            ERR_NOT_MERCHANT_OWNER
        )
        (map-set pool-members {
            pool-id: pool-id,
            member: member,
        }
            (merge member-data { can-spend: can-spend })
        )
        (ok can-spend)
    )
)

(define-public (deactivate-pool (pool-id uint))
    (let ((pool-data (unwrap! (map-get? credit-pools pool-id) ERR_POOL_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get creator pool-data))
            ERR_NOT_MERCHANT_OWNER
        )
        (map-set credit-pools pool-id (merge pool-data { active: false }))
        (ok true)
    )
)

(define-read-only (get-pool-info (pool-id uint))
    (map-get? credit-pools pool-id)
)

(define-read-only (get-pool-member-info
        (pool-id uint)
        (member principal)
    )
    (map-get? pool-members {
        pool-id: pool-id,
        member: member,
    })
)

(define-read-only (get-total-pools)
    (var-get pool-counter)
)

(define-constant ERR_STAKE_NOT_FOUND (err u400))
(define-constant ERR_STAKE_NOT_MATURE (err u401))
(define-constant ERR_INVALID_STAKE_DURATION (err u402))
(define-constant ERR_STAKE_ALREADY_CLAIMED (err u403))
(define-constant ERR_INSUFFICIENT_STAKE_BALANCE (err u404))

(define-data-var stake-counter uint u0)
(define-data-var total-staked-amount uint u0)

(define-map stake-tiers
    uint
    {
        min-duration-blocks: uint,
        annual-rate: uint,
    }
)

(define-map user-stakes
    {
        user: principal,
        stake-id: uint,
    }
    {
        amount: uint,
        start-block: uint,
        duration-blocks: uint,
        tier: uint,
        claimed: bool,
    }
)

(define-map user-stake-counter
    principal
    uint
)

(define-private (initialize-stake-tiers)
    (begin
        (map-set stake-tiers u1 {
            min-duration-blocks: u1440,
            annual-rate: u500,
        })
        (map-set stake-tiers u2 {
            min-duration-blocks: u4320,
            annual-rate: u800,
        })
        (map-set stake-tiers u3 {
            min-duration-blocks: u8640,
            annual-rate: u1200,
        })
        true
    )
)

(initialize-stake-tiers)
(define-public (stake-credits
        (amount uint)
        (duration-blocks uint)
    )
    (let (
            (user-balance (ft-get-balance store-credit tx-sender))
            (stake-counter-value (+ (var-get stake-counter) u1))
            (user-counter (default-to u0 (map-get? user-stake-counter tx-sender)))
            (new-user-stake-id (+ user-counter u1))
            (tier (get-stake-tier duration-blocks))
        )
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (asserts! (>= user-balance amount) ERR_INSUFFICIENT_BALANCE)
        (asserts! (> duration-blocks u0) ERR_INVALID_STAKE_DURATION)
        (asserts! (> tier u0) ERR_INVALID_STAKE_DURATION)
        (try! (ft-burn? store-credit amount tx-sender))
        (map-set user-stakes {
            user: tx-sender,
            stake-id: new-user-stake-id,
        } {
            amount: amount,
            start-block: stacks-block-height,
            duration-blocks: duration-blocks,
            tier: tier,
            claimed: false,
        })
        (map-set user-stake-counter tx-sender new-user-stake-id)
        (var-set stake-counter stake-counter-value)
        (var-set total-staked-amount (+ (var-get total-staked-amount) amount))
        (ok new-user-stake-id)
    )
)

(define-public (claim-stake (stake-id uint))
    (let (
            (stake-key {
                user: tx-sender,
                stake-id: stake-id,
            })
            (stake-data (unwrap! (map-get? user-stakes stake-key) ERR_STAKE_NOT_FOUND))
            (current-block stacks-block-height)
            (maturity-block (+ (get start-block stake-data) (get duration-blocks stake-data)))
            (yield-amount (calculate-yield-amount stake-data))
            (total-amount (+ (get amount stake-data) yield-amount))
        )
        (asserts! (not (get claimed stake-data)) ERR_STAKE_ALREADY_CLAIMED)
        (asserts! (>= current-block maturity-block) ERR_STAKE_NOT_MATURE)
        (map-set user-stakes stake-key (merge stake-data { claimed: true }))
        (try! (ft-mint? store-credit total-amount tx-sender))
        (var-set total-staked-amount
            (- (var-get total-staked-amount) (get amount stake-data))
        )
        (ok total-amount)
    )
)

(define-public (emergency-unstake (stake-id uint))
    (let (
            (stake-key {
                user: tx-sender,
                stake-id: stake-id,
            })
            (stake-data (unwrap! (map-get? user-stakes stake-key) ERR_STAKE_NOT_FOUND))
            (penalty-rate u2000)
            (penalty-amount (/ (* (get amount stake-data) penalty-rate) u10000))
            (return-amount (- (get amount stake-data) penalty-amount))
        )
        (asserts! (not (get claimed stake-data)) ERR_STAKE_ALREADY_CLAIMED)
        (map-set user-stakes stake-key (merge stake-data { claimed: true }))
        (try! (ft-mint? store-credit return-amount tx-sender))
        (var-set total-staked-amount
            (- (var-get total-staked-amount) (get amount stake-data))
        )
        (ok return-amount)
    )
)

(define-private (get-stake-tier (duration-blocks uint))
    (if (>= duration-blocks u8640)
        u3
        (if (>= duration-blocks u4320)
            u2
            (if (>= duration-blocks u1440)
                u1
                u0
            )
        )
    )
)

(define-private (calculate-yield-amount (stake-data {
    amount: uint,
    start-block: uint,
    duration-blocks: uint,
    tier: uint,
    claimed: bool,
}))
    (let (
            (tier-info (unwrap-panic (map-get? stake-tiers (get tier stake-data))))
            (annual-rate (get annual-rate tier-info))
            (blocks-per-year u52560)
            (yield-rate (/ (* annual-rate (get duration-blocks stake-data)) blocks-per-year))
        )
        (/ (* (get amount stake-data) yield-rate) u10000)
    )
)

(define-read-only (get-stake-info
        (user principal)
        (stake-id uint)
    )
    (map-get? user-stakes {
        user: user,
        stake-id: stake-id,
    })
)

(define-read-only (calculate-potential-yield
        (amount uint)
        (duration-blocks uint)
    )
    (let (
            (tier (get-stake-tier duration-blocks))
            (tier-info (map-get? stake-tiers tier))
        )
        (match tier-info
            tier-data (let (
                    (annual-rate (get annual-rate tier-data))
                    (blocks-per-year u52560)
                    (yield-rate (/ (* annual-rate duration-blocks) blocks-per-year))
                )
                (ok (/ (* amount yield-rate) u10000))
            )
            ERR_INVALID_STAKE_DURATION
        )
    )
)

(define-read-only (is-stake-mature
        (user principal)
        (stake-id uint)
    )
    (match (map-get? user-stakes {
        user: user,
        stake-id: stake-id,
    })
        stake-data (let ((maturity-block (+ (get start-block stake-data) (get duration-blocks stake-data))))
            (>= stacks-block-height maturity-block)
        )
        false
    )
)

(define-read-only (get-stake-tier-info (tier uint))
    (map-get? stake-tiers tier)
)

(define-read-only (get-total-staked)
    (var-get total-staked-amount)
)

(define-read-only (get-user-stake-count (user principal))
    (default-to u0 (map-get? user-stake-counter user))
)

(define-constant ERR_VOUCHER_NOT_FOUND (err u500))
(define-constant ERR_VOUCHER_ALREADY_REDEEMED (err u501))
(define-constant ERR_VOUCHER_EXPIRED (err u502))
(define-constant ERR_VOUCHER_CODE_EXISTS (err u503))
(define-constant ERR_CANNOT_REDEEM_OWN_VOUCHER (err u504))

(define-data-var voucher-counter uint u0)
(define-data-var total-vouchers-created uint u0)
(define-data-var total-vouchers-redeemed uint u0)

(define-map credit-vouchers
    (buff 32)
    {
        creator: principal,
        amount: uint,
        created-at: uint,
        expires-at: uint,
        redeemed: bool,
        redeemed-by: (optional principal),
        redeemed-at: (optional uint),
        merchant: (optional principal),
    }
)

(define-map user-voucher-count
    principal
    uint
)

(define-public (create-voucher
        (voucher-code (buff 32))
        (amount uint)
        (validity-blocks uint)
        (merchant (optional principal))
    )
    (let (
            (user-balance (ft-get-balance store-credit tx-sender))
            (current-block stacks-block-height)
            (expiry-block (+ current-block validity-blocks))
            (user-count (default-to u0 (map-get? user-voucher-count tx-sender)))
        )
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (asserts! (> validity-blocks u0) ERR_INVALID_EXPIRY)
        (asserts! (>= user-balance amount) ERR_INSUFFICIENT_BALANCE)
        (asserts! (is-none (map-get? credit-vouchers voucher-code))
            ERR_VOUCHER_CODE_EXISTS
        )
        (match merchant
            merchant-principal (asserts! (is-some (map-get? merchants merchant-principal))
                ERR_MERCHANT_NOT_FOUND
            )
            true
        )
        (try! (ft-burn? store-credit amount tx-sender))
        (map-set credit-vouchers voucher-code {
            creator: tx-sender,
            amount: amount,
            created-at: current-block,
            expires-at: expiry-block,
            redeemed: false,
            redeemed-by: none,
            redeemed-at: none,
            merchant: merchant,
        })
        (map-set user-voucher-count tx-sender (+ user-count u1))
        (var-set voucher-counter (+ (var-get voucher-counter) u1))
        (var-set total-vouchers-created (+ (var-get total-vouchers-created) u1))
        (ok voucher-code)
    )
)

(define-public (redeem-voucher (voucher-code (buff 32)))
    (let (
            (voucher-data (unwrap! (map-get? credit-vouchers voucher-code)
                ERR_VOUCHER_NOT_FOUND
            ))
            (current-block stacks-block-height)
            (voucher-amount (get amount voucher-data))
        )
        (asserts! (not (get redeemed voucher-data)) ERR_VOUCHER_ALREADY_REDEEMED)
        (asserts! (< current-block (get expires-at voucher-data))
            ERR_VOUCHER_EXPIRED
        )
        (asserts! (not (is-eq tx-sender (get creator voucher-data)))
            ERR_CANNOT_REDEEM_OWN_VOUCHER
        )
        (map-set credit-vouchers voucher-code
            (merge voucher-data {
                redeemed: true,
                redeemed-by: (some tx-sender),
                redeemed-at: (some current-block),
            })
        )
        (match (get merchant voucher-data)
            merchant-principal (begin
                (let ((current-credits (default-to u0
                        (map-get? merchant-credits {
                            merchant: merchant-principal,
                            user: tx-sender,
                        })
                    )))
                    (map-set merchant-credits {
                        merchant: merchant-principal,
                        user: tx-sender,
                    }
                        (+ current-credits voucher-amount)
                    )
                    (var-set total-vouchers-redeemed
                        (+ (var-get total-vouchers-redeemed) u1)
                    )
                    (ok voucher-amount)
                )
            )
            (begin
                (try! (ft-mint? store-credit voucher-amount tx-sender))
                (var-set total-vouchers-redeemed
                    (+ (var-get total-vouchers-redeemed) u1)
                )
                (ok voucher-amount)
            )
        )
    )
)

(define-public (cancel-voucher (voucher-code (buff 32)))
    (let (
            (voucher-data (unwrap! (map-get? credit-vouchers voucher-code)
                ERR_VOUCHER_NOT_FOUND
            ))
            (current-block stacks-block-height)
        )
        (asserts! (is-eq tx-sender (get creator voucher-data)) ERR_UNAUTHORIZED)
        (asserts! (not (get redeemed voucher-data)) ERR_VOUCHER_ALREADY_REDEEMED)
        (map-set credit-vouchers voucher-code
            (merge voucher-data {
                redeemed: true,
                redeemed-by: (some tx-sender),
                redeemed-at: (some current-block),
            })
        )
        (try! (ft-mint? store-credit (get amount voucher-data) tx-sender))
        (ok (get amount voucher-data))
    )
)

(define-public (batch-create-vouchers
        (vouchers (list 10 {
            code: (buff 32),
            amount: uint,
        }))
        (validity-blocks uint)
        (merchant (optional principal))
    )
    (let ((user-balance (ft-get-balance store-credit tx-sender)))
        (asserts! (> validity-blocks u0) ERR_INVALID_EXPIRY)
        (match merchant
            merchant-principal (asserts! (is-some (map-get? merchants merchant-principal))
                ERR_MERCHANT_NOT_FOUND
            )
            true
        )
        (fold batch-create-vouchers-helper vouchers
            (ok {
                total-amount: u0,
                validity-blocks: validity-blocks,
                merchant: merchant,
                user-balance: user-balance,
            })
        )
    )
)

(define-private (batch-create-vouchers-helper
        (voucher-item {
            code: (buff 32),
            amount: uint,
        })
        (prev-result (response {
            total-amount: uint,
            validity-blocks: uint,
            merchant: (optional principal),
            user-balance: uint,
        }
            uint
        ))
    )
    (match prev-result
        success-data (let ((new-total (+ (get total-amount success-data) (get amount voucher-item))))
            (asserts! (>= (get user-balance success-data) new-total)
                ERR_INSUFFICIENT_BALANCE
            )
            (try! (create-voucher (get code voucher-item) (get amount voucher-item)
                (get validity-blocks success-data)
                (get merchant success-data)
            ))
            (ok (merge success-data { total-amount: new-total }))
        )
        error (err error)
    )
)

(define-read-only (get-voucher-info (voucher-code (buff 32)))
    (map-get? credit-vouchers voucher-code)
)

(define-read-only (is-voucher-valid (voucher-code (buff 32)))
    (match (map-get? credit-vouchers voucher-code)
        voucher-data (and
            (not (get redeemed voucher-data))
            (< stacks-block-height (get expires-at voucher-data))
        )
        false
    )
)

(define-read-only (get-user-voucher-count (user principal))
    (default-to u0 (map-get? user-voucher-count user))
)

(define-read-only (get-voucher-stats)
    {
        total-created: (var-get total-vouchers-created),
        total-redeemed: (var-get total-vouchers-redeemed),
        total-active: (- (var-get total-vouchers-created) (var-get total-vouchers-redeemed)),
    }
)

(define-read-only (get-user-portfolio
        (user principal)
        (vendor principal)
        (merchant principal)
    )
    (let (
            (token-balance (ft-get-balance store-credit user))
            (vendor-credit (match (map-get? vendor-credits {
                vendor: vendor,
                holder: user,
            })
                credit-info (get amount credit-info)
                u0
            ))
            (merchant-credit (default-to u0
                (map-get? merchant-credits {
                    merchant: merchant,
                    user: user,
                })
            ))
            (voucher-count (default-to u0 (map-get? user-voucher-count user)))
            (stake-count (default-to u0 (map-get? user-stake-counter user)))
        )
        {
            token-balance: token-balance,
            vendor-credit: vendor-credit,
            merchant-credit: merchant-credit,
            voucher-count: voucher-count,
            stake-count: stake-count,
        }
    )
)

(define-constant ERR_INSUFFICIENT_ALLOWANCE (err u600))

(define-map credit-allowances
    {
        owner: principal,
        spender: principal,
        vendor: principal,
    }
    uint
)

(define-read-only (get-credit-allowance
        (owner principal)
        (spender principal)
        (vendor principal)
    )
    (default-to u0
        (map-get? credit-allowances {
            owner: owner,
            spender: spender,
            vendor: vendor,
        })
    )
)

(define-public (approve-credit-spender
        (spender principal)
        (vendor principal)
        (amount uint)
    )
    (begin
        (asserts! (not (is-eq tx-sender spender)) ERR_INVALID_PRINCIPAL)
        (asserts! (is-some (map-get? vendors vendor)) ERR_VENDOR_NOT_FOUND)
        (map-set credit-allowances {
            owner: tx-sender,
            spender: spender,
            vendor: vendor,
        }
            amount
        )
        (ok amount)
    )
)

(define-public (redeem-credit-from
        (owner principal)
        (vendor principal)
        (amount uint)
    )
    (let (
            (spender tx-sender)
            (current-block stacks-block-height)
            (credit-info (unwrap!
                (map-get? vendor-credits {
                    vendor: vendor,
                    holder: owner,
                })
                ERR_VENDOR_NOT_FOUND
            ))
            (metadata (default-to {
                last-activity: u0,
                redemption-count: u0,
            }
                (map-get? credit-metadata {
                    vendor: vendor,
                    holder: owner,
                })
            ))
            (vendor-info (unwrap! (map-get? vendors vendor) ERR_VENDOR_NOT_FOUND))
            (allowance (default-to u0
                (map-get? credit-allowances {
                    owner: owner,
                    spender: spender,
                    vendor: vendor,
                })
            ))
        )
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (asserts! (>= allowance amount) ERR_INSUFFICIENT_ALLOWANCE)
        (asserts! (>= (get amount credit-info) amount) ERR_INSUFFICIENT_BALANCE)
        (asserts! (< current-block (get expires-at credit-info))
            ERR_CREDIT_EXPIRED
        )
        (asserts! (get active vendor-info) ERR_UNAUTHORIZED)
        (try! (ft-burn? store-credit amount owner))
        (map-set vendor-credits {
            vendor: vendor,
            holder: owner,
        }
            (merge credit-info { amount: (- (get amount credit-info) amount) })
        )
        (map-set credit-metadata {
            vendor: vendor,
            holder: owner,
        }
            (merge metadata {
                last-activity: current-block,
                redemption-count: (+ (get redemption-count metadata) u1),
            })
        )
        (map-set credit-allowances {
            owner: owner,
            spender: spender,
            vendor: vendor,
        }
            (- allowance amount)
        )
        (ok amount)
    )
)
