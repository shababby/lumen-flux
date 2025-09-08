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

;; Private helper functions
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

(define-private (validate-percentage (percentage uint))
    (and (> percentage u0) (<= percentage u10000))
)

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

;; Core NFT functions
(define-public (mint-performance-rights-nft 
    (work-title (string-ascii 100))
    (total-supply uint)
    (rights-type (string-ascii 20))
    (metadata-uri (string-ascii 200))
)
    (let ((token-id (var-get next-token-id)))
        (asserts! (> (len work-title) u0) ERR_INVALID_INPUT)
        (asserts! (> total-supply u0) ERR_INVALID_INPUT)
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

;; Add contributor share manually (separate function)
(define-public (add-contributor-share 
    (token-id uint) 
    (contributor principal) 
    (percentage uint) 
    (role (string-ascii 50))
)
    (let ((nft-data (unwrap! (map-get? performance-rights-nfts { token-id: token-id }) ERR_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get creator nft-data)) ERR_NOT_AUTHORIZED)
        (asserts! (validate-percentage percentage) ERR_INVALID_PERCENTAGE)
        (asserts! (is-none (map-get? contributor-shares { token-id: token-id, contributor: contributor })) ERR_ALREADY_EXISTS)
        
        (map-set contributor-shares
            { token-id: token-id, contributor: contributor }
            {
                percentage: percentage,
                role: role,
                contribution-weight: percentage,
                last-payout: block-height
            }
        )
        
        (ok true)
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

;; Royalty and revenue functions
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
                pending-amount: (+ (get pending-amount pool-data) distributable-amount),
                last-distribution: block-height
            })
        )
        
        ;; Update platform revenue
        (var-set total-platform-revenue (+ (var-get total-platform-revenue) platform-cut))
        
        (ok { distributed: distributable-amount, platform-fee: platform-cut })
    )
)

(define-public (claim-royalty-share (token-id uint))
    (let (
        (contributor-data (unwrap! (map-get? contributor-shares { token-id: token-id, contributor: tx-sender }) ERR_NOT_FOUND))
        (pool-data (unwrap! (map-get? royalty-pools { token-id: token-id }) ERR_NOT_FOUND))
        (contributor-share (/ (* (get pending-amount pool-data) (get percentage contributor-data)) u10000))
    )
        (asserts! (> contributor-share u0) ERR_INSUFFICIENT_BALANCE)
        (asserts! (> (get pending-amount pool-data) u0) ERR_INSUFFICIENT_BALANCE)
        
        ;; Update contributor's last payout
        (map-set contributor-shares
            { token-id: token-id, contributor: tx-sender }
            (merge contributor-data { last-payout: block-height })
        )
        
        ;; Update royalty pool
        (map-set royalty-pools
            { token-id: token-id }
            (merge pool-data {
                distributed-amount: (+ (get distributed-amount pool-data) contributor-share),
                pending-amount: (- (get pending-amount pool-data) contributor-share)
            })
        )
        
        (ok contributor-share)
    )
)

;; Escrow functions
(define-public (create-escrow-account
    (project-id uint)
    (total-amount uint)
    (collaborators (list 10 principal))
    (milestone-count uint)
)
    (let ((escrow-id (var-get next-escrow-id)))
        (asserts! (> total-amount u0) ERR_INVALID_INPUT)
        (asserts! (> milestone-count u0) ERR_INVALID_INPUT)
        (asserts! (> (len collaborators) u0) ERR_INVALID_INPUT)
        
        (map-set escrow-accounts
            { escrow-id: escrow-id }
            {
                project-id: project-id,
                total-amount: total-amount,
                released-amount: u0,
                collaborators: collaborators,
                milestone-count: milestone-count,
                current-milestone: u0,
                locked: false
            }
        )
        
        (var-set next-escrow-id (+ escrow-id u1))
        (ok escrow-id)
    )
)

(define-public (release-escrow-milestone (escrow-id uint))
    (let (
        (escrow-data (unwrap! (map-get? escrow-accounts { escrow-id: escrow-id }) ERR_NOT_FOUND))
        (milestone-amount (/ (get total-amount escrow-data) (get milestone-count escrow-data)))
        (new-milestone (+ (get current-milestone escrow-data) u1))
    )
        (asserts! (not (get locked escrow-data)) ERR_ESCROW_LOCKED)
        (asserts! (< (get current-milestone escrow-data) (get milestone-count escrow-data)) ERR_INVALID_INPUT)
        
        ;; Update escrow account
        (map-set escrow-accounts
            { escrow-id: escrow-id }
            (merge escrow-data {
                released-amount: (+ (get released-amount escrow-data) milestone-amount),
                current-milestone: new-milestone
            })
        )
        
        (ok { milestone: new-milestone, amount-released: milestone-amount })
    )
)

;; Content protection functions
(define-public (register-content-fingerprint (fingerprint-hash (buff 32)) (token-id uint))
    (begin
        (asserts! (is-some (map-get? performance-rights-nfts { token-id: token-id })) ERR_NOT_FOUND)
        (asserts! (is-none (map-get? content-fingerprints { fingerprint-hash: fingerprint-hash })) ERR_ALREADY_EXISTS)
        
        (map-set content-fingerprints
            { fingerprint-hash: fingerprint-hash }
            {
                token-id: token-id,
                verified: false,
                usage-count: u0,
                last-detected: block-height
            }
        )
        
        (ok true)
    )
)

(define-public (report-content-usage (fingerprint-hash (buff 32)))
    (let (
        (fingerprint-data (unwrap! (map-get? content-fingerprints { fingerprint-hash: fingerprint-hash }) ERR_NOT_FOUND))
    )
        (map-set content-fingerprints
            { fingerprint-hash: fingerprint-hash }
            (merge fingerprint-data {
                usage-count: (+ (get usage-count fingerprint-data) u1),
                last-detected: block-height
            })
        )
        
        (ok (+ (get usage-count fingerprint-data) u1))
    )
)

;; Dispute resolution functions
(define-public (create-dispute
    (token-id uint)
    (defendant principal)
    (dispute-type (string-ascii 50))
)
    (let ((dispute-id (var-get next-dispute-id)))
        (asserts! (is-some (map-get? performance-rights-nfts { token-id: token-id })) ERR_NOT_FOUND)
        (asserts! (not (is-eq tx-sender defendant)) ERR_INVALID_INPUT)
        
        (map-set dispute-cases
            { dispute-id: dispute-id }
            {
                token-id: token-id,
                plaintiff: tx-sender,
                defendant: defendant,
                dispute-type: dispute-type,
                status: "active",
                resolution: none,
                created-at: block-height,
                resolved-at: none
            }
        )
        
        (var-set next-dispute-id (+ dispute-id u1))
        (ok dispute-id)
    )
)

(define-public (resolve-dispute 
    (dispute-id uint) 
    (resolution (string-ascii 500))
)
    (let (
        (dispute-data (unwrap! (map-get? dispute-cases { dispute-id: dispute-id }) ERR_NOT_FOUND))
    )
        (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-eq (some tx-sender) (var-get oracle-address))) ERR_NOT_AUTHORIZED)
        (asserts! (is-eq (get status dispute-data) "active") ERR_INVALID_INPUT)
        
        (map-set dispute-cases
            { dispute-id: dispute-id }
            (merge dispute-data {
                status: "resolved",
                resolution: (some resolution),
                resolved-at: (some block-height)
            })
        )
        
        (ok true)
    )
)

;; Reputation management
(define-public (update-creator-reputation (creator principal) (score-change int))
    (let (
        (current-rep (default-to 
            { score: u500, collaborations: u0, successful-projects: u0, disputes: u0, last-updated: block-height }
            (map-get? creator-reputation { creator: creator })
        ))
        (current-score (get score current-rep))
        (new-score 
            (if (> score-change 0)
                (let ((potential-score (+ current-score (to-uint score-change))))
                    (if (<= potential-score u1000) potential-score u1000)
                )
                (if (>= current-score (to-uint (- score-change)))
                    (- current-score (to-uint (- score-change)))
                    u0
                )
            )
        )
    )
        (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-eq (some tx-sender) (var-get oracle-address))) ERR_NOT_AUTHORIZED)
        
        (map-set creator-reputation
            { creator: creator }
            (merge current-rep {
                score: new-score,
                last-updated: block-height
            })
        )
        
        (ok new-score)
    )
)

;; Read-only functions
(define-read-only (get-performance-rights-nft (token-id uint))
    (map-get? performance-rights-nfts { token-id: token-id })
)

(define-read-only (get-contributor-share (token-id uint) (contributor principal))
    (map-get? contributor-shares { token-id: token-id, contributor: contributor })
)

(define-read-only (get-temporal-rights-contract (contract-id uint))
    (map-get? temporal-rights-contracts { contract-id: contract-id })
)

(define-read-only (get-creator-reputation-score (creator principal))
    (default-to u500 (get score (map-get? creator-reputation { creator: creator })))
)

(define-read-only (get-royalty-pool (token-id uint))
    (map-get? royalty-pools { token-id: token-id })
)

(define-read-only (get-escrow-account (escrow-id uint))
    (map-get? escrow-accounts { escrow-id: escrow-id })
)

(define-read-only (get-content-fingerprint (fingerprint-hash (buff 32)))
    (map-get? content-fingerprints { fingerprint-hash: fingerprint-hash })
)

(define-read-only (get-dispute-case (dispute-id uint))
    (map-get? dispute-cases { dispute-id: dispute-id })
)

(define-read-only (get-platform-fee)
    (var-get platform-fee)
)

(define-read-only (get-total-platform-revenue)
    (var-get total-platform-revenue)
)