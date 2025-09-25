;; IP Registry Contract
;; Register intellectual property, manage licensing agreements, and automate royalty payments

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u7001))
(define-constant ERR-IP-NOT-FOUND (err u7002))
(define-constant ERR-ALREADY-EXISTS (err u7003))
(define-constant ERR-INVALID-AMOUNT (err u7004))
(define-constant ERR-LICENSE-EXPIRED (err u7005))
(define-constant ERR-INSUFFICIENT-FUNDS (err u7006))

;; IP Types
(define-constant IP-PATENT u1)
(define-constant IP-TRADEMARK u2)
(define-constant IP-COPYRIGHT u3)
(define-constant IP-TRADE-SECRET u4)

;; Data Variables
(define-data-var next-ip-id uint u1)
(define-data-var next-license-id uint u1)
(define-data-var platform-fee-rate uint u300) ;; 3% fee
(define-data-var total-royalties-paid uint u0)

;; IP Registry
(define-map intellectual-properties
    { ip-id: uint }
    {
        owner: principal,
        ip-type: uint,
        title: (string-ascii 256),
        description: (string-ascii 1024),
        registration-date: uint,
        expiration-date: (optional uint),
        is-active: bool,
        total-licensed: uint,
        total-royalties: uint
    }
)

;; Licensing Agreements
(define-map licenses
    { license-id: uint }
    {
        ip-id: uint,
        licensee: principal,
        license-fee: uint,
        royalty-rate: uint,
        start-date: uint,
        end-date: uint,
        is-active: bool,
        usage-count: uint
    }
)

;; Royalty Payments
(define-map royalty-payments
    { payment-id: uint }
    {
        license-id: uint,
        amount: uint,
        payment-date: uint,
        usage-period: uint
    }
)

;; IP Usage Tracking
(define-map usage-records
    { ip-id: uint, user: principal }
    {
        total-usage: uint,
        last-used: uint,
        total-paid: uint
    }
)

(define-data-var next-payment-id uint u1)

;; Public Functions

;; Register intellectual property
(define-public (register-ip (ip-type uint) (title (string-ascii 256)) (description (string-ascii 1024)) (expiration-date (optional uint)))
    (let
        (
            (ip-id (var-get next-ip-id))
        )
        (asserts! (<= ip-type u4) ERR-INVALID-AMOUNT)
        (asserts! (> (len title) u0) ERR-INVALID-AMOUNT)
        
        ;; Register IP
        (map-set intellectual-properties
            { ip-id: ip-id }
            {
                owner: tx-sender,
                ip-type: ip-type,
                title: title,
                description: description,
                registration-date: block-height,
                expiration-date: expiration-date,
                is-active: true,
                total-licensed: u0,
                total-royalties: u0
            }
        )
        
        ;; Increment counter
        (var-set next-ip-id (+ ip-id u1))
        
        (ok ip-id)
    )
)

;; Create licensing agreement
(define-public (create-license (ip-id uint) (licensee principal) (license-fee uint) (royalty-rate uint) (duration uint))
    (let
        (
            (ip-data (unwrap! (map-get? intellectual-properties { ip-id: ip-id }) ERR-IP-NOT-FOUND))
            (license-id (var-get next-license-id))
            (end-date (+ block-height duration))
        )
        (asserts! (is-eq tx-sender (get owner ip-data)) ERR-NOT-AUTHORIZED)
        (asserts! (get is-active ip-data) ERR-IP-NOT-FOUND)
        (asserts! (> license-fee u0) ERR-INVALID-AMOUNT)
        (asserts! (> duration u0) ERR-INVALID-AMOUNT)
        
        ;; Create license
        (map-set licenses
            { license-id: license-id }
            {
                ip-id: ip-id,
                licensee: licensee,
                license-fee: license-fee,
                royalty-rate: royalty-rate,
                start-date: block-height,
                end-date: end-date,
                is-active: true,
                usage-count: u0
            }
        )
        
        ;; Update IP stats
        (map-set intellectual-properties
            { ip-id: ip-id }
            (merge ip-data { total-licensed: (+ (get total-licensed ip-data) u1) })
        )
        
        ;; Increment counter
        (var-set next-license-id (+ license-id u1))
        
        (ok license-id)
    )
)

;; Record IP usage and pay royalties
(define-public (record-usage (license-id uint) (usage-amount uint))
    (let
        (
            (license-data (unwrap! (map-get? licenses { license-id: license-id }) ERR-IP-NOT-FOUND))
            (ip-data (unwrap! (map-get? intellectual-properties { ip-id: (get ip-id license-data) }) ERR-IP-NOT-FOUND))
            (royalty-amount (/ (* usage-amount (get royalty-rate license-data)) u10000))
            (platform-fee (/ (* royalty-amount (var-get platform-fee-rate)) u10000))
            (owner-payment (- royalty-amount platform-fee))
            (payment-id (var-get next-payment-id))
            (usage-record (default-to
                { total-usage: u0, last-used: u0, total-paid: u0 }
                (map-get? usage-records { ip-id: (get ip-id license-data), user: tx-sender })))
        )
        (asserts! (is-eq tx-sender (get licensee license-data)) ERR-NOT-AUTHORIZED)
        (asserts! (get is-active license-data) ERR-LICENSE-EXPIRED)
        (asserts! (<= block-height (get end-date license-data)) ERR-LICENSE-EXPIRED)
        (asserts! (> usage-amount u0) ERR-INVALID-AMOUNT)
        
        ;; Record payment
        (map-set royalty-payments
            { payment-id: payment-id }
            {
                license-id: license-id,
                amount: royalty-amount,
                payment-date: block-height,
                usage-period: usage-amount
            }
        )
        
        ;; Update license usage
        (map-set licenses
            { license-id: license-id }
            (merge license-data { usage-count: (+ (get usage-count license-data) usage-amount) })
        )
        
        ;; Update IP royalties
        (map-set intellectual-properties
            { ip-id: (get ip-id license-data) }
            (merge ip-data { total-royalties: (+ (get total-royalties ip-data) owner-payment) })
        )
        
        ;; Update usage record
        (map-set usage-records
            { ip-id: (get ip-id license-data), user: tx-sender }
            (merge usage-record {
                total-usage: (+ (get total-usage usage-record) usage-amount),
                last-used: block-height,
                total-paid: (+ (get total-paid usage-record) royalty-amount)
            })
        )
        
        ;; Update global stats
        (var-set total-royalties-paid (+ (var-get total-royalties-paid) owner-payment))
        (var-set next-payment-id (+ payment-id u1))
        
        (ok { payment: owner-payment, fee: platform-fee })
    )
)

;; Transfer IP ownership
(define-public (transfer-ip (ip-id uint) (new-owner principal))
    (let
        (
            (ip-data (unwrap! (map-get? intellectual-properties { ip-id: ip-id }) ERR-IP-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get owner ip-data)) ERR-NOT-AUTHORIZED)
        (asserts! (get is-active ip-data) ERR-IP-NOT-FOUND)
        
        ;; Transfer ownership
        (map-set intellectual-properties
            { ip-id: ip-id }
            (merge ip-data { owner: new-owner })
        )
        
        (ok true)
    )
)

;; Renew license
(define-public (renew-license (license-id uint) (additional-duration uint) (new-fee uint))
    (let
        (
            (license-data (unwrap! (map-get? licenses { license-id: license-id }) ERR-IP-NOT-FOUND))
            (ip-data (unwrap! (map-get? intellectual-properties { ip-id: (get ip-id license-data) }) ERR-IP-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get owner ip-data)) ERR-NOT-AUTHORIZED)
        (asserts! (get is-active license-data) ERR-LICENSE-EXPIRED)
        (asserts! (> additional-duration u0) ERR-INVALID-AMOUNT)
        
        ;; Renew license
        (map-set licenses
            { license-id: license-id }
            (merge license-data {
                end-date: (+ (get end-date license-data) additional-duration),
                license-fee: (+ (get license-fee license-data) new-fee)
            })
        )
        
        (ok true)
    )
)

;; Read-only functions

;; Get IP information
(define-read-only (get-ip-info (ip-id uint))
    (map-get? intellectual-properties { ip-id: ip-id })
)

;; Get license information
(define-read-only (get-license-info (license-id uint))
    (map-get? licenses { license-id: license-id })
)

;; Get usage record
(define-read-only (get-usage-record (ip-id uint) (user principal))
    (map-get? usage-records { ip-id: ip-id, user: user })
)

;; Get payment information
(define-read-only (get-payment-info (payment-id uint))
    (map-get? royalty-payments { payment-id: payment-id })
)

;; Check if license is valid
(define-read-only (is-license-valid (license-id uint))
    (match (map-get? licenses { license-id: license-id })
        license-data (and (get is-active license-data)
                         (<= block-height (get end-date license-data)))
        false
    )
)

;; Get platform statistics
(define-read-only (get-platform-stats)
    {
        total-ips: (- (var-get next-ip-id) u1),
        total-licenses: (- (var-get next-license-id) u1),
        total-royalties-paid: (var-get total-royalties-paid),
        platform-fee-rate: (var-get platform-fee-rate)
    }
)

;; Calculate royalty amount
(define-read-only (calculate-royalty (license-id uint) (usage-amount uint))
    (match (map-get? licenses { license-id: license-id })
        license-data (ok (/ (* usage-amount (get royalty-rate license-data)) u10000))
        (err ERR-IP-NOT-FOUND)
    )
)
