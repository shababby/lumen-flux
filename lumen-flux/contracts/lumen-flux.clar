;; Lumen-Flux Performance Rights NFT Smart Contract
;; Dynamic creator monetization through fractional performance rights tokenization

;; Error constants
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INVALID_INPUT (err u102))
(define-constant ERR_INSUFFICIENT_BALANCE (err u103))
(define-constant ERR_ALREADY_EXISTS (err u104))
(define-constant ERR_EXPIRED (err u105))
(define-constant ERR_INVALID_PERCENTAGE (err u106))
(define-constant ERR_INVALID_REGION (err u107))
(define-constant ERR_REPUTATION_TOO_LOW (err u108))
(define-constant ERR_DISPUTE_ACTIVE (err u109))
(define-constant ERR_ESCROW_LOCKED (err u110))
(define-constant ERR_INVALID_SIGNATURE (err u111))

;; Contract owner and admin
(define-constant CONTRACT_OWNER tx-sender)
(define-data-var platform-fee uint u250) ;; 2.5% in basis points

;; Data structures
(define-map performance-rights-nfts
    { token-id: uint }
    {
        creator: principal,
        work-title: (string-ascii 100),
        creation-timestamp: uint,
        total-supply: uint,
        rights-type: (string-ascii 20), ;; melody, lyrics, performance, production
        metadata-uri: (string-ascii 200),
        verified: bool,
        active: bool
    }
)

(define-map contributor-shares
    { token-id: uint, contributor: principal }
    {
        percentage: uint, ;; basis points (10000 = 100%)
        role: (string-ascii 50),
        contribution-weight: uint,
        last-payout: uint
    }
)

(define-map temporal-rights-contracts
    { contract-id: uint }
    {
        token-id: uint,
        licensee: principal,
        licensor: principal,
        start-time: uint,
        end-time: uint,
        region-code: (string-ascii 10),
        license-fee: uint,
        usage-type: (string-ascii 50),
        active: bool,
        revenue-generated: uint
    }
)

(define-map creator-reputation
    { creator: principal }
    {
        score: uint, ;; 0-1000 scale
        collaborations: uint,
        successful-projects: uint,
        disputes: uint,
        last-updated: uint
    }
)

(define-map royalty-pools
    { token-id: uint }
    {
        total-revenue: uint,
        distributed-amount: uint,
        pending-amount: uint,
        last-distribution: uint,
        micro-streaming-rate: uint
    }
)

(define-map escrow-accounts
    { escrow-id: uint }
    {
        project-id: uint,
        total-amount: uint,
        released-amount: uint,
        collaborators: (list 10 principal),
        milestone-count: uint,
        current-milestone: uint,
        locked: bool
    }
)

(define-map content-fingerprints
    { fingerprint-hash: (buff 32) }
    {
        token-id: uint,
        verified: bool,
        usage-count: uint,
        last-detected: uint
    }
)

(define-map dispute-cases
    { dispute-id: uint }
    {
        token-id: uint,
        plaintiff: principal,
        defendant: principal,
        dispute-type: (string-ascii 50),
        status: (string-ascii 20),
        resolution: (optional (string-ascii 500)),
        created-at: uint,
        resolved-at: (optional uint)
    }
)

;; Data variables
(define-data-var next-token-id uint u1)
(define-data-var next-contract-id uint u1)
(define-data-var next-escrow-id uint u1)
(define-data-var next-dispute-id uint u1)
(define-data-var min-reputation-score uint u100)
(define-data-var oracle-address (optional principal) none)
(define-data-var total-platform-revenue uint u0)

;; Initialize creator reputation for new users
(define-private (init-creator-reputation (creator principal))
    (map-set creator-reputation
        { creator: creator }
        {
            score: u500,
            collaborations: u0,
            successful-projects: u0,
            disputes: u0,
            last-updated: block-height
        }
    )
)

;; Validate percentage input
(define-private (validate-percentage (percentage uint))
    (and (> percentage u0) (<= percentage u10000))
)

;; Calculate contribution weight based on performance metrics
(define-private (calculate-contribution-weight (base-percentage uint) (engagement-score uint) (usage-frequency uint))
    (let ((weight-multiplier (+ u10000 (* engagement-score u100) (* usage-frequency u50))))
        (/ (* base-percentage weight-multiplier) u10000)
    )
)

;; Owner/Admin functions
(define-public (set-platform-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (asserts! (<= new-fee u1000) ERR_INVALID_INPUT)
        (var-set platform-fee new-fee)
        (ok true)
    )
)

(define-public (set-oracle-address (oracle principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (var-set oracle-address (some oracle))
        (ok true)
    )
)

(define-public (verify-performance-rights (token-id uint) (verified bool))
    (begin
        (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-eq (some tx-sender) (var-get oracle-address))) ERR_NOT_AUTHORIZED)
        (match (map-get? performance-rights-nfts { token-id: token-id })
            nft-data (begin
                (map-set performance-rights-nfts
                    { token-id: token-id }
                    (merge nft-data { verified: verified })
                )
                (ok true)
            )
            ERR_NOT_FOUND
        )
    )
)

;; Public functions for minting and managing Performance Rights NFTs
(define-public (mint-performance-rights-nft 
    (work-title (string-ascii 100))
    (total-supply uint)
    (rights-type (string-ascii 20))
    (metadata-uri (string-ascii 200))
    (contributors (list 10 { contributor: principal, percentage: uint, role: (string-ascii 50) }))
)
    (let (
        (token-id (var-get next-token-id))
        (total-percentage (fold + (map get-percentage contributors) u0))
    )
        (asserts! (> (len work-title) u0) ERR_INVALID_INPUT)
        (asserts! (> total-supply u0) ERR_INVALID_INPUT)
        (asserts! (is-eq total-percentage u10000) ERR_INVALID_PERCENTAGE)
        (asserts! (>= (get-creator-reputation-score tx-sender) (var-get min-reputation-score)) ERR_REPUTATION_TOO_LOW)
        
        ;; Initialize creator reputation if not exists
        (if (is-none (map-get? creator-reputation { creator: tx-sender }))
            (init-creator-reputation tx-sender)
            true
        )
        
        ;; Mint the NFT
        (map-set performance-rights-nfts
            { token-id: token-id }
            {
                creator: tx-sender,
                work-title: work-title,
                creation-timestamp: block-height,
                total-supply: total-supply,
                rights-type: rights-type,
                metadata-uri: metadata-uri,
                verified: false,
                active: true
            }
        )
        
        ;; Set contributor shares
        (fold set-contributor-share contributors token-id)
        
        ;; Initialize royalty pool
        (map-set royalty-pools
            { token-id: token-id }
            {
                total-revenue: u0,
                distributed-amount: u0,
                pending-amount: u0,
                last-distribution: block-height,
                micro-streaming-rate: u100
            }
        )
        
        (var-set next-token-id (+ token-id u1))
        (ok token-id)
    )
)

(define-private (get-percentage (contributor-info { contributor: principal, percentage: uint, role: (string-ascii 50) }))
    (get percentage contributor-info)
)

(define-private (set-contributor-share (contributor-info { contributor: principal, percentage: uint, role: (string-ascii 50) }) (token-id uint))
    (map-set contributor-shares
        { token-id: token-id, contributor: (get contributor contributor-info) }
        {
            percentage: (get percentage contributor-info),
            role: (get role contributor-info),
            contribution-weight: (get percentage contributor-info),
            last-payout: block-height
        }
    )
)

(define-public (create-temporal-rights-contract
    (token-id uint)
    (licensee principal)
    (start-time uint)
    (end-time uint)
    (region-code (string-ascii 10))
    (license-fee uint)
    (usage-type (string-ascii 50))
)
    (let ((contract-id (var-get next-contract-id)))
        (asserts! (is-some (map-get? performance-rights-nfts { token-id: token-id })) ERR_NOT_FOUND)
        (asserts! (> end-time start-time) ERR_INVALID_INPUT)
        (asserts! (> license-fee u0) ERR_INVALID_INPUT)
        (asserts! (> (len region-code) u0) ERR_INVALID_REGION)
        
        (map-set temporal-rights-contracts
            { contract-id: contract-id }
            {
                token-id: token-id,
                licensee: licensee,
                licensor: tx-sender,
                start-time: start-time,
                end-time: end-time,
                region-code: region-code,
                license-fee: license-fee,
                usage-type: usage-type,
                active: true,
                revenue-generated: u0
            }
        )
        
        (var-set next-contract-id (+ contract-id u1))
        (ok contract-id)
    )
)

(define-public (distribute-royalties (token-id uint) (total-amount uint))
    (let (
        (pool-data (unwrap! (map-get? royalty-pools { token-id: token-id }) ERR_NOT_FOUND))
        (platform-cut (/ (* total-amount (var-get platform-fee)) u10000))
        (distributable-amount (- total-amount platform-cut))
    )
        (asserts! (is-some (map-get? performance-rights-nfts { token-id: token-id })) ERR_NOT_FOUND)
        (asserts! (> total-amount u0) ERR_INVALID_INPUT)
        
        ;; Update royalty pool
        (map-set royalty-pools
            { token-id: token-id }
            (merge pool-data {
                total-revenue: (+ (get total-revenue pool-data) total-amount),
                pending-amount: (+