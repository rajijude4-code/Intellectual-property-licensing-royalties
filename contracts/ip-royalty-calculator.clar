;; IP Royalty Calculator Smart Contract  
;; Automates patent and trademark licensing with usage-based royalties

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-license-not-found (err u102))
(define-constant err-invalid-data (err u103))
(define-constant err-license-expired (err u104))
(define-constant err-already-paid (err u105))
(define-constant err-insufficient-balance (err u106))

;; Data Variables
(define-data-var next-license-id uint u1)
(define-data-var next-royalty-id uint u1)
(define-data-var next-payment-id uint u1)

;; Data Maps

;; IP Rights Holders
(define-map rights-holders
    principal
    {
        name: (string-ascii 100),
        verified: bool,
        total-licenses: uint,
        total-royalties-earned: uint,
        registered-at: uint
    }
)

;; License Registry
(define-map licenses
    uint
    {
        ip-owner: principal,
        licensee: principal,
        ip-type: (string-ascii 20),
        ip-identifier: (string-ascii 100),
        royalty-rate: uint,
        minimum-payment: uint,
        license-start: uint,
        license-end: uint,
        active: bool,
        usage-based: bool,
        created-at: uint
    }
)

;; Royalty Tiers
(define-map royalty-tiers
    { license-id: uint, tier: uint }
    {
        sales-threshold: uint,
        royalty-percentage: uint
    }
)

;; Sales Reports
(define-map sales-reports
    uint
    {
        license-id: uint,
        reporting-period-start: uint,
        reporting-period-end: uint,
        units-sold: uint,
        gross-revenue: uint,
        reported-by: principal,
        report-date: uint,
        verified: bool
    }
)

;; Royalty Payments
(define-map royalty-payments
    uint
    {
        license-id: uint,
        rights-holder: principal,
        payment-amount: uint,
        sales-report-id: uint,
        payment-date: uint,
        paid: bool
    }
)

;; Multi-Rights Holders (for split ownership)
(define-map license-rights-splits
    { license-id: uint, holder: principal }
    uint
)

;; Read-only functions

(define-read-only (get-license-info (license-id uint))
    (map-get? licenses license-id)
)

(define-read-only (get-rights-holder-info (holder principal))
    (map-get? rights-holders holder)
)

(define-read-only (get-sales-report (report-id uint))
    (map-get? sales-reports report-id)
)

(define-read-only (get-royalty-payment (payment-id uint))
    (map-get? royalty-payments payment-id)
)

(define-read-only (get-royalty-tier (license-id uint) (tier uint))
    (map-get? royalty-tiers { license-id: license-id, tier: tier })
)

(define-read-only (get-rights-split (license-id uint) (holder principal))
    (default-to u0 (map-get? license-rights-splits { license-id: license-id, holder: holder }))
)

(define-read-only (is-license-active (license-id uint))
    (match (map-get? licenses license-id)
        license (and
            (get active license)
            (< stacks-block-height (get license-end license))
        )
        false
    )
)

(define-read-only (calculate-royalty-amount (license-id uint) (gross-revenue uint))
    (match (map-get? licenses license-id)
        license 
            (let ((rate (get royalty-rate license)))
                (/ (* gross-revenue rate) u10000)
            )
        u0
    )
)

;; Public functions

;; Register rights holder
(define-public (register-rights-holder (name (string-ascii 100)))
    (begin
        (ok (map-set rights-holders tx-sender {
            name: name,
            verified: false,
            total-licenses: u0,
            total-royalties-earned: u0,
            registered-at: stacks-block-height
        }))
    )
)

;; Verify rights holder (owner only)
(define-public (verify-rights-holder (holder principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set rights-holders holder
            (merge (unwrap-panic (map-get? rights-holders holder))
                { verified: true }
            )
        ))
    )
)

;; Create license
(define-public (create-license
    (licensee principal)
    (ip-type (string-ascii 20))
    (ip-identifier (string-ascii 100))
    (royalty-rate uint)
    (minimum-payment uint)
    (license-duration uint)
    (usage-based bool))
    (let
        ((license-id (var-get next-license-id)))
        (asserts! (is-some (map-get? rights-holders tx-sender)) err-not-authorized)
        (asserts! (> royalty-rate u0) err-invalid-data)
        
        (map-set licenses license-id {
            ip-owner: tx-sender,
            licensee: licensee,
            ip-type: ip-type,
            ip-identifier: ip-identifier,
            royalty-rate: royalty-rate,
            minimum-payment: minimum-payment,
            license-start: stacks-block-height,
            license-end: (+ stacks-block-height license-duration),
            active: true,
            usage-based: usage-based,
            created-at: stacks-block-height
        })
        
        (var-set next-license-id (+ license-id u1))
        (ok license-id)
    )
)

;; Add royalty tier
(define-public (add-royalty-tier
    (license-id uint)
    (tier uint)
    (sales-threshold uint)
    (royalty-percentage uint))
    (let
        ((license (unwrap! (map-get? licenses license-id) err-license-not-found)))
        (asserts! (is-eq tx-sender (get ip-owner license)) err-not-authorized)
        
        (ok (map-set royalty-tiers
            { license-id: license-id, tier: tier }
            {
                sales-threshold: sales-threshold,
                royalty-percentage: royalty-percentage
            }
        ))
    )
)

;; Set rights split (for multiple holders)
(define-public (set-rights-split
    (license-id uint)
    (holder principal)
    (percentage uint))
    (let
        ((license (unwrap! (map-get? licenses license-id) err-license-not-found)))
        (asserts! (is-eq tx-sender (get ip-owner license)) err-not-authorized)
        (asserts! (<= percentage u10000) err-invalid-data)
        
        (ok (map-set license-rights-splits
            { license-id: license-id, holder: holder }
            percentage
        ))
    )
)

;; Submit sales report (licensee)
(define-public (submit-sales-report
    (license-id uint)
    (period-start uint)
    (period-end uint)
    (units-sold uint)
    (gross-revenue uint))
    (let
        ((report-id (var-get next-royalty-id))
         (license (unwrap! (map-get? licenses license-id) err-license-not-found)))
        (asserts! (is-eq tx-sender (get licensee license)) err-not-authorized)
        (asserts! (is-license-active license-id) err-license-expired)
        
        (map-set sales-reports report-id {
            license-id: license-id,
            reporting-period-start: period-start,
            reporting-period-end: period-end,
            units-sold: units-sold,
            gross-revenue: gross-revenue,
            reported-by: tx-sender,
            report-date: stacks-block-height,
            verified: false
        })
        
        (var-set next-royalty-id (+ report-id u1))
        (ok report-id)
    )
)

;; Verify sales report (IP owner)
(define-public (verify-sales-report (report-id uint))
    (let
        ((report (unwrap! (map-get? sales-reports report-id) err-invalid-data))
         (license (unwrap! (map-get? licenses (get license-id report)) err-license-not-found)))
        (asserts! (is-eq tx-sender (get ip-owner license)) err-not-authorized)
        
        (ok (map-set sales-reports report-id
            (merge report { verified: true })
        ))
    )
)

;; Calculate and record royalty payment
(define-public (process-royalty-payment (report-id uint))
    (let
        ((report (unwrap! (map-get? sales-reports report-id) err-invalid-data))
         (license (unwrap! (map-get? licenses (get license-id report)) err-license-not-found))
         (payment-id (var-get next-payment-id))
         (royalty-amount (calculate-royalty-amount (get license-id report) (get gross-revenue report))))
        (asserts! (get verified report) err-not-authorized)
        (asserts! (> royalty-amount u0) err-invalid-data)
        
        (map-set royalty-payments payment-id {
            license-id: (get license-id report),
            rights-holder: (get ip-owner license),
            payment-amount: royalty-amount,
            sales-report-id: report-id,
            payment-date: stacks-block-height,
            paid: false
        })
        
        (var-set next-payment-id (+ payment-id u1))
        (ok payment-id)
    )
)

;; Mark payment as paid
(define-public (mark-payment-paid (payment-id uint))
    (let
        ((payment (unwrap! (map-get? royalty-payments payment-id) err-invalid-data)))
        (asserts! (is-eq tx-sender (get rights-holder payment)) err-not-authorized)
        (asserts! (not (get paid payment)) err-already-paid)
        
        (ok (map-set royalty-payments payment-id
            (merge payment { paid: true })
        ))
    )
)

;; Renew license
(define-public (renew-license (license-id uint) (additional-duration uint))
    (let
        ((license (unwrap! (map-get? licenses license-id) err-license-not-found)))
        (asserts! (is-eq tx-sender (get licensee license)) err-not-authorized)
        
        (ok (map-set licenses license-id
            (merge license {
                license-end: (+ (get license-end license) additional-duration)
            })
        ))
    )
)

;; Terminate license
(define-public (terminate-license (license-id uint))
    (let
        ((license (unwrap! (map-get? licenses license-id) err-license-not-found)))
        (asserts! (is-eq tx-sender (get ip-owner license)) err-not-authorized)
        
        (ok (map-set licenses license-id
            (merge license { active: false })
        ))
    )
)

;; Update royalty rate
(define-public (update-royalty-rate (license-id uint) (new-rate uint))
    (let
        ((license (unwrap! (map-get? licenses license-id) err-license-not-found)))
        (asserts! (is-eq tx-sender (get ip-owner license)) err-not-authorized)
        (asserts! (> new-rate u0) err-invalid-data)
        
        (ok (map-set licenses license-id
            (merge license { royalty-rate: new-rate })
        ))
    )
)
