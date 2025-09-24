;; Dust Mitigation Rewards Contract
;; Token incentives for windbreak planting, soil conservation, and air quality reporting

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u4001))
(define-constant ERR_INVALID_DATA (err u4002))
(define-constant ERR_PROJECT_NOT_FOUND (err u4003))
(define-constant ERR_INSUFFICIENT_FUNDS (err u4004))
(define-constant ERR_ALREADY_CLAIMED (err u4005))
(define-constant ERR_PROJECT_NOT_VERIFIED (err u4006))

;; Token Configuration
(define-constant TOKEN_NAME "DustMitigation")
(define-constant TOKEN_SYMBOL "DUST")
(define-constant TOKEN_DECIMALS u6)
(define-constant MAX_SUPPLY u1000000000000) ;; 1 million tokens with 6 decimals

;; Reward Amounts (in micro-tokens)
(define-constant WINDBREAK_REWARD u50000000) ;; 50 DUST per windbreak project
(define-constant SOIL_CONSERVATION_REWARD u30000000) ;; 30 DUST per conservation project
(define-constant AIR_QUALITY_REPORT_REWARD u5000000) ;; 5 DUST per quality report
(define-constant COMMUNITY_VERIFICATION_REWARD u2000000) ;; 2 DUST per verification
(define-constant LONG_TERM_COMMITMENT_BONUS u100000000) ;; 100 DUST bonus for 1-year projects

;; Data Variables
(define-data-var next-project-id uint u1)
(define-data-var next-report-id uint u1)
(define-data-var total-supply uint u0)
(define-data-var reward-pool uint u0)
(define-data-var total-projects uint u0)
(define-data-var total-verified-projects uint u0)

;; Token balances
(define-map token-balances principal uint)

;; Allowances for approved spending
(define-map token-allowances { owner: principal, spender: principal } uint)

;; Data Structures
(define-map mitigation-projects
    { project-id: uint }
    {
        project-type: (string-ascii 20), ;; "windbreak", "conservation", "reforestation", "cover-crop"
        location: { latitude: int, longitude: int },
        area-covered: uint, ;; Area in square meters
        estimated-impact: uint, ;; Estimated dust reduction percentage
        implementation-cost: uint, ;; Cost in micro-STX
        start-date: uint,
        completion-date: (optional uint),
        project-owner: principal,
        verification-status: (string-ascii 15), ;; "pending", "verified", "rejected", "completed"
        verifier: (optional principal),
        maintenance-commitment: uint, ;; Months of maintenance commitment
        reward-claimed: bool,
        reward-amount: uint
    }
)

(define-map air-quality-reports
    { report-id: uint }
    {
        reporter: principal,
        location: { latitude: int, longitude: int },
        report-date: uint,
        pm25-reading: uint,
        pm10-reading: uint,
        weather-conditions: (string-ascii 30),
        photo-hash: (optional (string-ascii 64)), ;; IPFS hash of supporting photo
        verification-count: uint,
        reward-claimed: bool,
        verified: bool
    }
)

(define-map project-verifications
    { project-id: uint, verifier: principal }
    {
        verification-date: uint,
        verification-score: uint, ;; 0-100
        comments: (string-ascii 100),
        evidence-provided: bool,
        reward-earned: uint
    }
)

(define-map staking-commitments
    { commitment-id: uint }
    {
        staker: principal,
        project-id: uint,
        stake-amount: uint,
        commitment-duration: uint, ;; Months
        start-block: uint,
        end-block: uint,
        stake-released: bool,
        penalty-applied: bool
    }
)

(define-map community-validators
    { validator: principal }
    {
        reputation-score: uint,
        total-verifications: uint,
        correct-verifications: uint,
        joined-date: uint,
        active: bool
    }
)

(define-map reward-multipliers
    { project-type: (string-ascii 20) }
    { base-multiplier: uint, area-bonus: uint, impact-bonus: uint }
)

;; Private Functions
(define-private (calculate-project-reward (project-type (string-ascii 20)) (area uint) (impact uint) (commitment uint))
    (let (
        (base-reward (if (is-eq project-type "windbreak") WINDBREAK_REWARD
                    (if (is-eq project-type "conservation") SOIL_CONSERVATION_REWARD
                    (if (is-eq project-type "reforestation") WINDBREAK_REWARD
                    AIR_QUALITY_REPORT_REWARD))))
        (area-multiplier (if (>= area u10000) u150 ;; 1+ hectare gets 50% bonus
                        (if (>= area u5000) u125  ;; 0.5+ hectare gets 25% bonus
                        (if (>= area u1000) u110 u100)))) ;; 0.1+ hectare gets 10% bonus
        (impact-multiplier (if (>= impact u50) u150 ;; High impact: 50% bonus
                          (if (>= impact u30) u125  ;; Medium impact: 25% bonus
                          (if (>= impact u15) u110 u100)))) ;; Low impact: 10% bonus
        (commitment-bonus (if (>= commitment u12) LONG_TERM_COMMITMENT_BONUS u0))
        (calculated-reward (/ (* base-reward area-multiplier impact-multiplier) u10000))
    )
    (+ calculated-reward commitment-bonus)
    )
)

(define-private (get-token-balance (account principal))
    (default-to u0 (map-get? token-balances account))
)

(define-private (set-token-balance (account principal) (balance uint))
    (if (> balance u0)
        (map-set token-balances account balance)
        (map-delete token-balances account)
    )
)

(define-private (transfer-tokens (from principal) (to principal) (amount uint))
    (let (
        (from-balance (get-token-balance from))
        (to-balance (get-token-balance to))
    )
    (asserts! (>= from-balance amount) ERR_INSUFFICIENT_FUNDS)
    
    (set-token-balance from (- from-balance amount))
    (set-token-balance to (+ to-balance amount))
    (ok true)
    )
)

(define-private (mint-tokens (to principal) (amount uint))
    (let (
        (current-supply (var-get total-supply))
        (new-supply (+ current-supply amount))
        (current-balance (get-token-balance to))
    )
    (asserts! (<= new-supply MAX_SUPPLY) ERR_INVALID_DATA)
    
    (var-set total-supply new-supply)
    (set-token-balance to (+ current-balance amount))
    (ok amount)
    )
)

;; Public Functions

;; Register a new mitigation project
(define-public (register-project
    (project-type (string-ascii 20))
    (location-lat int)
    (location-lon int)
    (area-covered uint)
    (estimated-impact uint)
    (implementation-cost uint)
    (maintenance-commitment uint)
)
    (let ((project-id (var-get next-project-id)))
    (asserts! (> area-covered u0) ERR_INVALID_DATA)
    (asserts! (<= estimated-impact u100) ERR_INVALID_DATA)
    (asserts! (> maintenance-commitment u0) ERR_INVALID_DATA)
    
    (map-set mitigation-projects
        { project-id: project-id }
        {
            project-type: project-type,
            location: { latitude: location-lat, longitude: location-lon },
            area-covered: area-covered,
            estimated-impact: estimated-impact,
            implementation-cost: implementation-cost,
            start-date: block-height,
            completion-date: none,
            project-owner: tx-sender,
            verification-status: "pending",
            verifier: none,
            maintenance-commitment: maintenance-commitment,
            reward-claimed: false,
            reward-amount: (calculate-project-reward project-type area-covered estimated-impact maintenance-commitment)
        }
    )
    
    (var-set next-project-id (+ project-id u1))
    (var-set total-projects (+ (var-get total-projects) u1))
    (ok project-id)
    )
)

;; Submit air quality report
(define-public (submit-air-quality-report
    (location-lat int)
    (location-lon int)
    (pm25-reading uint)
    (pm10-reading uint)
    (weather-conditions (string-ascii 30))
    (photo-hash (optional (string-ascii 64)))
)
    (let ((report-id (var-get next-report-id)))
    (asserts! (<= pm25-reading u500) ERR_INVALID_DATA)
    (asserts! (<= pm10-reading u1000) ERR_INVALID_DATA)
    
    (map-set air-quality-reports
        { report-id: report-id }
        {
            reporter: tx-sender,
            location: { latitude: location-lat, longitude: location-lon },
            report-date: block-height,
            pm25-reading: pm25-reading,
            pm10-reading: pm10-reading,
            weather-conditions: weather-conditions,
            photo-hash: photo-hash,
            verification-count: u0,
            reward-claimed: false,
            verified: false
        }
    )
    
    (var-set next-report-id (+ report-id u1))
    (ok report-id)
    )
)

;; Verify a mitigation project
(define-public (verify-project (project-id uint) (verification-score uint) (comments (string-ascii 100)) (evidence-provided bool))
    (let (
        (project-data (unwrap! (map-get? mitigation-projects { project-id: project-id }) ERR_PROJECT_NOT_FOUND))
        (validator-data (default-to 
            { reputation-score: u50, total-verifications: u0, correct-verifications: u0, joined-date: block-height, active: true }
            (map-get? community-validators { validator: tx-sender })
        ))
    )
    (asserts! (<= verification-score u100) ERR_INVALID_DATA)
    (asserts! (not (is-eq (get project-owner project-data) tx-sender)) ERR_NOT_AUTHORIZED)
    (asserts! (is-none (map-get? project-verifications { project-id: project-id, verifier: tx-sender })) ERR_ALREADY_CLAIMED)
    
    ;; Record verification
    (map-set project-verifications
        { project-id: project-id, verifier: tx-sender }
        {
            verification-date: block-height,
            verification-score: verification-score,
            comments: comments,
            evidence-provided: evidence-provided,
            reward-earned: COMMUNITY_VERIFICATION_REWARD
        }
    )
    
    ;; Update validator stats
    (map-set community-validators
        { validator: tx-sender }
        (merge validator-data { 
            total-verifications: (+ (get total-verifications validator-data) u1)
        })
    )
    
    ;; Update project status if highly scored
    (if (>= verification-score u80)
        (map-set mitigation-projects
            { project-id: project-id }
            (merge project-data {
                verification-status: "verified",
                verifier: (some tx-sender)
            })
        )
        (ok true)
    )
    
    ;; Mint reward for verifier
    (try! (mint-tokens tx-sender COMMUNITY_VERIFICATION_REWARD))
    
    (ok true)
    )
)

;; Claim project reward
(define-public (claim-project-reward (project-id uint))
    (let ((project-data (unwrap! (map-get? mitigation-projects { project-id: project-id }) ERR_PROJECT_NOT_FOUND)))
    (asserts! (is-eq (get project-owner project-data) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get verification-status project-data) "verified") ERR_PROJECT_NOT_VERIFIED)
    (asserts! (not (get reward-claimed project-data)) ERR_ALREADY_CLAIMED)
    
    ;; Update project status
    (map-set mitigation-projects
        { project-id: project-id }
        (merge project-data { 
            reward-claimed: true,
            verification-status: "completed"
        })
    )
    
    ;; Mint and transfer reward
    (try! (mint-tokens tx-sender (get reward-amount project-data)))
    
    (var-set total-verified-projects (+ (var-get total-verified-projects) u1))
    (ok (get reward-amount project-data))
    )
)

;; Claim air quality report reward
(define-public (claim-report-reward (report-id uint))
    (let ((report-data (unwrap! (map-get? air-quality-reports { report-id: report-id }) ERR_PROJECT_NOT_FOUND)))
    (asserts! (is-eq (get reporter report-data) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (get reward-claimed report-data)) ERR_ALREADY_CLAIMED)
    (asserts! (or (get verified report-data) (>= (get verification-count report-data) u3)) ERR_PROJECT_NOT_VERIFIED)
    
    ;; Update report status
    (map-set air-quality-reports
        { report-id: report-id }
        (merge report-data { reward-claimed: true })
    )
    
    ;; Mint and transfer reward
    (try! (mint-tokens tx-sender AIR_QUALITY_REPORT_REWARD))
    
    (ok AIR_QUALITY_REPORT_REWARD)
    )
)

;; Stake tokens for long-term commitment
(define-public (create-staking-commitment (project-id uint) (stake-amount uint) (commitment-months uint))
    (let ((commitment-id (var-get next-project-id)))
    (asserts! (is-some (map-get? mitigation-projects { project-id: project-id })) ERR_PROJECT_NOT_FOUND)
    (asserts! (>= (get-token-balance tx-sender) stake-amount) ERR_INSUFFICIENT_FUNDS)
    (asserts! (>= commitment-months u6) ERR_INVALID_DATA) ;; Minimum 6 months
    
    ;; Transfer tokens to contract for staking
    (try! (transfer-tokens tx-sender (as-contract tx-sender) stake-amount))
    
    (map-set staking-commitments
        { commitment-id: commitment-id }
        {
            staker: tx-sender,
            project-id: project-id,
            stake-amount: stake-amount,
            commitment-duration: commitment-months,
            start-block: stacks-block-height,
            end-block: (+ stacks-block-height (* commitment-months u144)), ;; ~1 month = 144 blocks
            stake-released: false,
            penalty-applied: false
        }
    )
    
    (ok commitment-id)
    )
)

;; Complete project and mark as finished
(define-public (complete-project (project-id uint))
    (let ((project-data (unwrap! (map-get? mitigation-projects { project-id: project-id }) ERR_PROJECT_NOT_FOUND)))
    (asserts! (is-eq (get project-owner project-data) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get verification-status project-data) "verified") ERR_PROJECT_NOT_VERIFIED)
    
    (map-set mitigation-projects
        { project-id: project-id }
        (merge project-data {
            completion-date: (some stacks-block-height),
            verification-status: "completed"
        })
    )
    
    (ok true)
    )
)

;; Transfer tokens between users
(define-public (transfer (amount uint) (to principal))
    (transfer-tokens tx-sender to amount)
)

;; Approve token allowance
(define-public (approve-tokens (spender principal) (amount uint))
    (map-set token-allowances { owner: tx-sender, spender: spender } amount)
    (ok true)
)

;; Transfer tokens from approved allowance
(define-public (transfer-from (from principal) (to principal) (amount uint))
    (let (
        (allowance (default-to u0 (map-get? token-allowances { owner: from, spender: tx-sender })))
    )
    (asserts! (>= allowance amount) ERR_NOT_AUTHORIZED)
    
    (try! (transfer-tokens from to amount))
    (map-set token-allowances { owner: from, spender: tx-sender } (- allowance amount))
    (ok true)
    )
)

;; Read-only functions

(define-read-only (get-balance (account principal))
    (ok (get-token-balance account))
)

(define-read-only (get-total-supply)
    (ok (var-get total-supply))
)

(define-read-only (get-token-info)
    {
        name: TOKEN_NAME,
        symbol: TOKEN_SYMBOL,
        decimals: TOKEN_DECIMALS,
        total-supply: (var-get total-supply)
    }
)

(define-read-only (get-project-info (project-id uint))
    (map-get? mitigation-projects { project-id: project-id })
)

(define-read-only (get-report-info (report-id uint))
    (map-get? air-quality-reports { report-id: report-id })
)

(define-read-only (get-verification (project-id uint) (verifier principal))
    (map-get? project-verifications { project-id: project-id, verifier: verifier })
)

(define-read-only (get-validator-info (validator principal))
    (map-get? community-validators { validator: validator })
)

(define-read-only (get-system-stats)
    {
        total-supply: (var-get total-supply),
        reward-pool: (var-get reward-pool),
        total-projects: (var-get total-projects),
        verified-projects: (var-get total-verified-projects),
        next-project-id: (var-get next-project-id),
        next-report-id: (var-get next-report-id)
    }
)

(define-read-only (get-allowance (owner principal) (spender principal))
    (ok (default-to u0 (map-get? token-allowances { owner: owner, spender: spender })))
)

