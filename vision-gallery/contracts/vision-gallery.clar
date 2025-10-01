;; Vision Reef Gallery - IP Rights Management Platform
;; A blockchain-based platform for visual creators to manage and monetize their IP

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-price (err u104))
(define-constant err-insufficient-funds (err u105))

;; Data Variables
(define-data-var platform-fee-percentage uint u250) ;; 2.5% in basis points (250/10000)

;; Data Maps
(define-map artworks
    { artwork-id: uint }
    {
        creator: principal,
        title: (string-ascii 256),
        content-hash: (string-ascii 64),
        creation-timestamp: uint,
        commercial-price: uint,
        editorial-price: uint,
        derivative-price: uint,
        active: bool
    }
)

(define-map licenses
    { license-id: uint }
    {
        artwork-id: uint,
        licensee: principal,
        license-type: (string-ascii 32),
        price-paid: uint,
        issued-at: uint,
        expires-at: uint
    }
)

(define-map creator-artworks
    { creator: principal, artwork-id: uint }
    { exists: bool }
)

(define-map royalty-splits
    { artwork-id: uint, beneficiary: principal }
    { percentage: uint }
)

;; Counters
(define-data-var last-artwork-id uint u0)
(define-data-var last-license-id uint u0)

;; Read-only functions
(define-read-only (get-artwork (artwork-id uint))
    (map-get? artworks { artwork-id: artwork-id })
)

(define-read-only (get-license (license-id uint))
    (map-get? licenses { license-id: license-id })
)

(define-read-only (get-platform-fee)
    (var-get platform-fee-percentage)
)

(define-read-only (get-royalty-split (artwork-id uint) (beneficiary principal))
    (map-get? royalty-splits { artwork-id: artwork-id, beneficiary: beneficiary })
)

(define-read-only (calculate-platform-fee (amount uint))
    (/ (* amount (var-get platform-fee-percentage)) u10000)
)

;; Public functions

;; Register new artwork with rights management
(define-public (register-artwork 
    (title (string-ascii 256))
    (content-hash (string-ascii 64))
    (commercial-price uint)
    (editorial-price uint)
    (derivative-price uint))
    (let
        (
            (new-artwork-id (+ (var-get last-artwork-id) u1))
        )
        ;; Validate prices
        (asserts! (and (> commercial-price u0) (> editorial-price u0) (> derivative-price u0)) err-invalid-price)
        
        ;; Store artwork
        (map-set artworks
            { artwork-id: new-artwork-id }
            {
                creator: tx-sender,
                title: title,
                content-hash: content-hash,
                creation-timestamp: block-height,
                commercial-price: commercial-price,
                editorial-price: editorial-price,
                derivative-price: derivative-price,
                active: true
            }
        )
        
        ;; Track creator's artwork
        (map-set creator-artworks
            { creator: tx-sender, artwork-id: new-artwork-id }
            { exists: true }
        )
        
        ;; Update counter
        (var-set last-artwork-id new-artwork-id)
        
        (ok new-artwork-id)
    )
)

;; Purchase license for artwork
(define-public (purchase-license 
    (artwork-id uint)
    (license-type (string-ascii 32))
    (duration-blocks uint))
    (let
        (
            (artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) err-not-found))
            (price (if (is-eq license-type "commercial")
                        (get commercial-price artwork)
                        (if (is-eq license-type "editorial")
                            (get editorial-price artwork)
                            (get derivative-price artwork))))
            (platform-fee (calculate-platform-fee price))
            (creator-payment (- price platform-fee))
            (new-license-id (+ (var-get last-license-id) u1))
        )
        ;; Verify artwork is active
        (asserts! (get active artwork) err-not-found)
        
        ;; Transfer payment to creator
        (try! (stx-transfer? creator-payment tx-sender (get creator artwork)))
        
        ;; Transfer platform fee to contract owner
        (try! (stx-transfer? platform-fee tx-sender contract-owner))
        
        ;; Issue license
        (map-set licenses
            { license-id: new-license-id }
            {
                artwork-id: artwork-id,
                licensee: tx-sender,
                license-type: license-type,
                price-paid: price,
                issued-at: block-height,
                expires-at: (+ block-height duration-blocks)
            }
        )
        
        ;; Update counter
        (var-set last-license-id new-license-id)
        
        (ok new-license-id)
    )
)

;; Update artwork pricing
(define-public (update-artwork-pricing
    (artwork-id uint)
    (commercial-price uint)
    (editorial-price uint)
    (derivative-price uint))
    (let
        (
            (artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) err-not-found))
        )
        ;; Verify caller is creator
        (asserts! (is-eq tx-sender (get creator artwork)) err-unauthorized)
        
        ;; Validate prices
        (asserts! (and (> commercial-price u0) (> editorial-price u0) (> derivative-price u0)) err-invalid-price)
        
        ;; Update pricing
        (map-set artworks
            { artwork-id: artwork-id }
            (merge artwork {
                commercial-price: commercial-price,
                editorial-price: editorial-price,
                derivative-price: derivative-price
            })
        )
        
        (ok true)
    )
)

;; Set royalty split for collaborative works
(define-public (set-royalty-split
    (artwork-id uint)
    (beneficiary principal)
    (percentage uint))
    (let
        (
            (artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) err-not-found))
        )
        ;; Verify caller is creator
        (asserts! (is-eq tx-sender (get creator artwork)) err-unauthorized)
        
        ;; Validate percentage (max 10000 basis points = 100%)
        (asserts! (<= percentage u10000) err-invalid-price)
        
        ;; Set royalty split
        (map-set royalty-splits
            { artwork-id: artwork-id, beneficiary: beneficiary }
            { percentage: percentage }
        )
        
        (ok true)
    )
)

;; Deactivate artwork
(define-public (deactivate-artwork (artwork-id uint))
    (let
        (
            (artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) err-not-found))
        )
        ;; Verify caller is creator
        (asserts! (is-eq tx-sender (get creator artwork)) err-unauthorized)
        
        ;; Deactivate
        (map-set artworks
            { artwork-id: artwork-id }
            (merge artwork { active: false })
        )
        
        (ok true)
    )
)

;; Admin function to update platform fee
(define-public (set-platform-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-fee u1000) err-invalid-price) ;; Max 10%
        (var-set platform-fee-percentage new-fee)
        (ok true)
    )
)

;; Verify license validity
(define-read-only (verify-license (license-id uint))
    (match (map-get? licenses { license-id: license-id })
        license-data 
            (ok {
                valid: (<= block-height (get expires-at license-data)),
                licensee: (get licensee license-data),
                artwork-id: (get artwork-id license-data),
                license-type: (get license-type license-data)
            })
        err-not-found
    )
)