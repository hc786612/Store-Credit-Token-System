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

(define-read-only (is-credit-expired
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
