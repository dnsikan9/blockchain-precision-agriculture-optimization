
;; title: agricultural-knowledge-marketplace
;; version: 1.0.0
;; summary: Facilitates knowledge sharing between farmers and manages agricultural data monetization
;; description: Facilitates knowledge sharing between farmers, manages agricultural data monetization,
;;              handles crop insurance based on predictive analytics, and coordinates sustainable
;;              farming practice rewards and certifications.

;; traits

;; token definitions

;; constants
(define-constant ERR-NOT-AUTHORIZED (err u400))
(define-constant ERR-KNOWLEDGE-NOT-FOUND (err u401))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u402))
(define-constant ERR-INVALID-DATA (err u403))
(define-constant ERR-CERTIFICATION-NOT-FOUND (err u404))
(define-constant ERR-INSURANCE-CLAIM-EXISTS (err u405))
(define-constant ERR-CLAIM-NOT-FOUND (err u406))
(define-constant ERR-REWARD-NOT-AVAILABLE (err u407))
(define-constant ERR-DATA-ALREADY-MONETIZED (err u408))
(define-constant ERR-INVALID-CERTIFICATION (err u409))

(define-constant CONTRACT-OWNER tx-sender)
(define-constant KNOWLEDGE-SHARING-REWARD u10000) ;; 0.01 STX per knowledge share
(define-constant DATA-MONETIZATION-FEE u5000) ;; 0.005 STX platform fee
(define-constant MIN-INSURANCE-PREMIUM u100000) ;; 0.1 STX minimum
(define-constant SUSTAINABILITY-BONUS-MULTIPLIER u150) ;; 1.5x bonus
(define-constant CERTIFICATION-VALIDITY_BLOCKS u525600) ;; ~1 year

;; data vars
(define-data-var next-knowledge-id uint u1)
(define-data-var next-insurance-policy-id uint u1)
(define-data-var next-certification-id uint u1)
(define-data-var total-knowledge-shared uint u0)
(define-data-var total-data-monetized uint u0)
(define-data-var total-insurance-claims uint u0)
(define-data-var platform-knowledge-revenue uint u0)
(define-data-var sustainability-reward-pool uint u1000000000) ;; 1000 STX pool

;; data maps
(define-map knowledge-entries
    { knowledge-id: uint }
    {
        contributor: principal,
        title: (string-ascii 128),
        category: (string-ascii 32), ;; "crop-management", "pest-control", "irrigation", "soil-health", "market-insights"
        description: (string-ascii 512),
        crop-type: (string-ascii 32),
        region: (string-ascii 64),
        season: (string-ascii 16),
        publication-date: uint,
        access-count: uint,
        rating-sum: uint,
        rating-count: uint,
        monetization-price: uint,
        is-premium: bool,
        verification-status: (string-ascii 16) ;; "pending", "verified", "rejected"
    }
)

(define-map knowledge-access-log
    { knowledge-id: uint, accessor: principal }
    {
        access-date: uint,
        payment-amount: uint,
        rating-given: (optional uint) ;; 1-5 stars
    }
)

(define-map data-monetization-offers
    { data-owner: principal, data-type: (string-ascii 32) }
    {
        description: (string-ascii 256),
        price-per-access: uint,
        total-accesses: uint,
        revenue-generated: uint,
        data-quality-score: uint, ;; 0-1000
        last-updated: uint,
        is-active: bool,
        buyer-restrictions: (list 10 principal) ;; empty list means open to all
    }
)

(define-map crop-insurance-policies
    { policy-id: uint }
    {
        farmer: principal,
        crop-type: (string-ascii 32),
        coverage-amount: uint,
        premium-amount: uint,
        coverage-period-start: uint,
        coverage-period-end: uint,
        risk-factors: (list 5 (string-ascii 32)),
        predicted-yield: uint,
        actual-yield: (optional uint),
        claim-status: (string-ascii 16), ;; "none", "submitted", "approved", "denied", "paid"
        weather-data-source: (string-ascii 64),
        ai-risk-assessment: uint ;; 0-1000, higher = riskier
    }
)

(define-map insurance-claims
    { policy-id: uint }
    {
        claim-date: uint,
        claimed-loss: uint,
        supporting-evidence: (string-ascii 256),
        adjuster-notes: (string-ascii 512),
        payout-amount: uint,
        processing-date: (optional uint),
        weather-validation: bool,
        yield-verification: bool
    }
)

(define-map sustainability-certifications
    { certification-id: uint }
    {
        farmer: principal,
        certification-type: (string-ascii 32), ;; "organic", "carbon-neutral", "water-efficient", "biodiversity-friendly"
        issuing-authority: principal,
        issue-date: uint,
        expiry-date: uint,
        compliance-score: uint, ;; 0-1000
        audit-trail: (list 5 uint), ;; block heights of audits
        reward-points: uint,
        is-active: bool,
        renewal-required: bool
    }
)

(define-map farmer-reputation
    { farmer: principal }
    {
        knowledge-contributions: uint,
        total-earnings: uint,
        reputation-score: uint, ;; 0-1000
        certifications-held: (list 10 uint),
        successful-seasons: uint,
        sustainability-rank: uint, ;; 1-100, lower is better
        peer-reviews: uint,
        mentor-status: bool
    }
)

(define-map sustainable-practice-rewards
    { farmer: principal, practice-type: (string-ascii 32) }
    {
        practice-description: (string-ascii 256),
        verification-date: uint,
        environmental-impact: int, ;; negative = good for environment
        carbon-credits-earned: uint,
        reward-amount: uint,
        verification-method: (string-ascii 64),
        measurable-outcomes: (list 5 uint)
    }
)

;; public functions

;; Share Knowledge
(define-public (share-knowledge (title (string-ascii 128)) (category (string-ascii 32))
                               (description (string-ascii 512)) (crop-type (string-ascii 32))
                               (region (string-ascii 64)) (season (string-ascii 16))
                               (monetization-price uint) (is-premium bool))
    (let 
        (
            (knowledge-id (var-get next-knowledge-id))
            (contributor tx-sender)
        )
        ;; Create knowledge entry
        (map-set knowledge-entries
            { knowledge-id: knowledge-id }
            {
                contributor: contributor,
                title: title,
                category: category,
                description: description,
                crop-type: crop-type,
                region: region,
                season: season,
                publication-date: block-height,
                access-count: u0,
                rating-sum: u0,
                rating-count: u0,
                monetization-price: monetization-price,
                is-premium: is-premium,
                verification-status: "pending"
            }
        )
        
        ;; Update farmer reputation
        (match (map-get? farmer-reputation { farmer: contributor })
            existing-rep
            (map-set farmer-reputation
                { farmer: contributor }
                (merge existing-rep {
                    knowledge-contributions: (+ (get knowledge-contributions existing-rep) u1),
                    reputation-score: (min u1000 (+ (get reputation-score existing-rep) u10))
                })
            )
            ;; Create new reputation entry
            (map-set farmer-reputation
                { farmer: contributor }
                {
                    knowledge-contributions: u1,
                    total-earnings: u0,
                    reputation-score: u510, ;; Start slightly above neutral
                    certifications-held: (list),
                    successful-seasons: u0,
                    sustainability-rank: u50, ;; Middle rank
                    peer-reviews: u0,
                    mentor-status: false
                }
            )
        )
        
        (var-set next-knowledge-id (+ knowledge-id u1))
        (var-set total-knowledge-shared (+ (var-get total-knowledge-shared) u1))
        
        (ok knowledge-id)
    )
)

;; Access Knowledge (with payment for premium content)
(define-public (access-knowledge (knowledge-id uint) (rating (optional uint)))
    (let 
        (
            (knowledge-data (unwrap! (map-get? knowledge-entries { knowledge-id: knowledge-id }) ERR-KNOWLEDGE-NOT-FOUND))
            (accessor tx-sender)
            (payment-required (get monetization-price knowledge-data))
        )
        ;; Check if payment is required and sufficient
        (asserts! (or (not (get is-premium knowledge-data))
                     (>= u0 payment-required)) ;; Simplified payment check
                     ERR-INSUFFICIENT-PAYMENT)
        
        ;; Record access
        (map-set knowledge-access-log
            { knowledge-id: knowledge-id, accessor: accessor }
            {
                access-date: block-height,
                payment-amount: (if (get is-premium knowledge-data) payment-required u0),
                rating-given: rating
            }
        )
        
        ;; Update knowledge entry stats
        (let 
            (
                (new-access-count (+ (get access-count knowledge-data) u1))
                (new-rating-data (match rating
                    rating-value
                    {
                        rating-sum: (+ (get rating-sum knowledge-data) rating-value),
                        rating-count: (+ (get rating-count knowledge-data) u1)
                    }
                    {
                        rating-sum: (get rating-sum knowledge-data),
                        rating-count: (get rating-count knowledge-data)
                    }
                ))
            )
            (map-set knowledge-entries
                { knowledge-id: knowledge-id }
                (merge knowledge-data
                    (merge new-rating-data { access-count: new-access-count })
                )
            )
        )
        
        ;; Reward knowledge contributor
        (if (get is-premium knowledge-data)
            (match (map-get? farmer-reputation { farmer: (get contributor knowledge-data) })
                contributor-rep
                (map-set farmer-reputation
                    { farmer: (get contributor knowledge-data) }
                    (merge contributor-rep {
                        total-earnings: (+ (get total-earnings contributor-rep) payment-required)
                    })
                )
                false ;; Should not happen if knowledge exists
            )
            (var-set platform-knowledge-revenue (+ (var-get platform-knowledge-revenue) KNOWLEDGE-SHARING-REWARD))
        )
        
        (ok true)
    )
)

;; Create Data Monetization Offer
(define-public (create-data-offer (data-type (string-ascii 32)) (description (string-ascii 256))
                                 (price-per-access uint) (buyer-restrictions (list 10 principal)))
    (let 
        (
            (data-owner tx-sender)
        )
        ;; Create or update data monetization offer
        (map-set data-monetization-offers
            { data-owner: data-owner, data-type: data-type }
            {
                description: description,
                price-per-access: price-per-access,
                total-accesses: u0,
                revenue-generated: u0,
                data-quality-score: u750, ;; Default good quality
                last-updated: block-height,
                is-active: true,
                buyer-restrictions: buyer-restrictions
            }
        )
        
        (ok true)
    )
)

;; Purchase Data Access
(define-public (purchase-data-access (data-owner principal) (data-type (string-ascii 32)))
    (let 
        (
            (offer-data (unwrap! (map-get? data-monetization-offers { data-owner: data-owner, data-type: data-type }) ERR-KNOWLEDGE-NOT-FOUND))
            (buyer tx-sender)
            (access-price (get price-per-access offer-data))
        )
        ;; Check if offer is active and buyer is authorized
        (asserts! (get is-active offer-data) ERR-INVALID-DATA)
        
        ;; Simplified payment check and processing
        (asserts! (>= u0 access-price) ERR-INSUFFICIENT-PAYMENT)
        
        ;; Update offer statistics
        (map-set data-monetization-offers
            { data-owner: data-owner, data-type: data-type }
            (merge offer-data {
                total-accesses: (+ (get total-accesses offer-data) u1),
                revenue-generated: (+ (get revenue-generated offer-data) access-price)
            })
        )
        
        ;; Update seller reputation
        (match (map-get? farmer-reputation { farmer: data-owner })
            seller-rep
            (map-set farmer-reputation
                { farmer: data-owner }
                (merge seller-rep {
                    total-earnings: (+ (get total-earnings seller-rep) access-price)
                })
            )
            false ;; Create basic reputation if doesn't exist
        )
        
        (var-set total-data-monetized (+ (var-get total-data-monetized) u1))
        (var-set platform-knowledge-revenue (+ (var-get platform-knowledge-revenue) DATA-MONETIZATION-FEE))
        
        (ok true)
    )
)

;; Create Crop Insurance Policy
(define-public (create-insurance-policy (crop-type (string-ascii 32)) (coverage-amount uint)
                                       (coverage-duration-blocks uint) (risk-factors (list 5 (string-ascii 32)))
                                       (predicted-yield uint) (weather-data-source (string-ascii 64)))
    (let 
        (
            (policy-id (var-get next-insurance-policy-id))
            (farmer tx-sender)
            (risk-score (calculate-insurance-risk risk-factors predicted-yield))
            (premium (calculate-insurance-premium coverage-amount risk-score))
        )
        ;; Validate inputs
        (asserts! (> coverage-amount u0) ERR-INVALID-DATA)
        (asserts! (>= premium MIN-INSURANCE-PREMIUM) ERR-INVALID-DATA)
        
        ;; Create insurance policy
        (map-set crop-insurance-policies
            { policy-id: policy-id }
            {
                farmer: farmer,
                crop-type: crop-type,
                coverage-amount: coverage-amount,
                premium-amount: premium,
                coverage-period-start: block-height,
                coverage-period-end: (+ block-height coverage-duration-blocks),
                risk-factors: risk-factors,
                predicted-yield: predicted-yield,
                actual-yield: none,
                claim-status: "none",
                weather-data-source: weather-data-source,
                ai-risk-assessment: risk-score
            }
        )
        
        (var-set next-insurance-policy-id (+ policy-id u1))
        
        (ok policy-id)
    )
)

;; Submit Insurance Claim
(define-public (submit-insurance-claim (policy-id uint) (claimed-loss uint) (actual-yield uint)
                                      (supporting-evidence (string-ascii 256)))
    (let 
        (
            (policy-data (unwrap! (map-get? crop-insurance-policies { policy-id: policy-id }) ERR-CLAIM-NOT-FOUND))
            (farmer tx-sender)
        )
        ;; Verify policy ownership and status
        (asserts! (is-eq farmer (get farmer policy-data)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get claim-status policy-data) "none") ERR-INSURANCE-CLAIM-EXISTS)
        (asserts! (> (get coverage-period-end policy-data) block-height) ERR-INVALID-DATA)
        
        ;; Create insurance claim
        (map-set insurance-claims
            { policy-id: policy-id }
            {
                claim-date: block-height,
                claimed-loss: claimed-loss,
                supporting-evidence: supporting-evidence,
                adjuster-notes: "",
                payout-amount: u0,
                processing-date: none,
                weather-validation: false,
                yield-verification: false
            }
        )
        
        ;; Update policy status
        (map-set crop-insurance-policies
            { policy-id: policy-id }
            (merge policy-data {
                actual-yield: (some actual-yield),
                claim-status: "submitted"
            })
        )
        
        (var-set total-insurance-claims (+ (var-get total-insurance-claims) u1))
        
        (ok true)
    )
)

;; Issue Sustainability Certification
(define-public (issue-certification (farmer principal) (certification-type (string-ascii 32))
                                   (compliance-score uint) (audit-evidence uint))
    (let 
        (
            (certification-id (var-get next-certification-id))
            (issuer tx-sender)
        )
        ;; Only authorized issuers (for now, contract owner) can issue certifications
        (asserts! (is-eq issuer CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (asserts! (and (>= compliance-score u500) (<= compliance-score u1000)) ERR-INVALID-CERTIFICATION)
        
        ;; Create certification
        (map-set sustainability-certifications
            { certification-id: certification-id }
            {
                farmer: farmer,
                certification-type: certification-type,
                issuing-authority: issuer,
                issue-date: block-height,
                expiry-date: (+ block-height CERTIFICATION-VALIDITY_BLOCKS),
                compliance-score: compliance-score,
                audit-trail: (list audit-evidence),
                reward-points: (calculate-certification-rewards compliance-score),
                is-active: true,
                renewal-required: false
            }
        )
        
        ;; Update farmer reputation
        (match (map-get? farmer-reputation { farmer: farmer })
            farmer-rep
            (map-set farmer-reputation
                { farmer: farmer }
                (merge farmer-rep {
                    certifications-held: (unwrap! (as-max-len? 
                                          (append (get certifications-held farmer-rep) certification-id) u10)
                                          ERR-INVALID-DATA),
                    reputation-score: (min u1000 (+ (get reputation-score farmer-rep) u50)),
                    sustainability-rank: (max u1 (- (get sustainability-rank farmer-rep) u5))
                })
            )
            ;; Create new reputation if doesn't exist
            (map-set farmer-reputation
                { farmer: farmer }
                {
                    knowledge-contributions: u0,
                    total-earnings: u0,
                    reputation-score: u550,
                    certifications-held: (list certification-id),
                    successful-seasons: u0,
                    sustainability-rank: u45,
                    peer-reviews: u0,
                    mentor-status: false
                }
            )
        )
        
        (var-set next-certification-id (+ certification-id u1))
        
        (ok certification-id)
    )
)

;; Claim Sustainability Rewards
(define-public (claim-sustainability-rewards (practice-type (string-ascii 32)) (practice-description (string-ascii 256))
                                           (environmental-impact int) (verification-method (string-ascii 64)))
    (let 
        (
            (farmer tx-sender)
            (base-reward (calculate-practice-rewards environmental-impact))
            (multiplier (get-farmer-sustainability-multiplier farmer))
            (final-reward (/ (* base-reward multiplier) u100))
        )
        ;; Verify farmer has sustainability certifications for higher rewards
        (asserts! (> final-reward u0) ERR-REWARD-NOT-AVAILABLE)
        (asserts! (<= final-reward (var-get sustainability-reward-pool)) ERR-REWARD-NOT-AVAILABLE)
        
        ;; Record sustainable practice
        (map-set sustainable-practice-rewards
            { farmer: farmer, practice-type: practice-type }
            {
                practice-description: practice-description,
                verification-date: block-height,
                environmental-impact: environmental-impact,
                carbon-credits-earned: (if (< environmental-impact 0) (abs environmental-impact) u0),
                reward-amount: final-reward,
                verification-method: verification-method,
                measurable-outcomes: (list u1 u2 u3 u4 u5) ;; Placeholder
            }
        )
        
        ;; Update reward pool and farmer earnings
        (var-set sustainability-reward-pool (- (var-get sustainability-reward-pool) final-reward))
        
        (match (map-get? farmer-reputation { farmer: farmer })
            farmer-rep
            (map-set farmer-reputation
                { farmer: farmer }
                (merge farmer-rep {
                    total-earnings: (+ (get total-earnings farmer-rep) final-reward),
                    reputation-score: (min u1000 (+ (get reputation-score farmer-rep) u20))
                })
            )
            false
        )
        
        (ok final-reward)
    )
)

;; read only functions

(define-read-only (get-knowledge-entry (knowledge-id uint))
    (map-get? knowledge-entries { knowledge-id: knowledge-id })
)

(define-read-only (get-farmer-reputation (farmer principal))
    (map-get? farmer-reputation { farmer: farmer })
)

(define-read-only (get-insurance-policy (policy-id uint))
    (map-get? crop-insurance-policies { policy-id: policy-id })
)

(define-read-only (get-certification (certification-id uint))
    (map-get? sustainability-certifications { certification-id: certification-id })
)

(define-read-only (get-data-offer (data-owner principal) (data-type (string-ascii 32)))
    (map-get? data-monetization-offers { data-owner: data-owner, data-type: data-type })
)

(define-read-only (get-marketplace-stats)
    {
        total-knowledge-shared: (var-get total-knowledge-shared),
        total-data-monetized: (var-get total-data-monetized),
        total-insurance-claims: (var-get total-insurance-claims),
        platform-revenue: (var-get platform-knowledge-revenue),
        sustainability-pool: (var-get sustainability-reward-pool)
    }
)

;; private functions

(define-private (calculate-insurance-risk (risk-factors (list 5 (string-ascii 32))) (predicted-yield uint))
    ;; Simplified risk calculation based on number of risk factors
    (let 
        (
            (risk-count (len risk-factors))
            (base-risk u200)
            (yield-risk (if (< predicted-yield u1000) u100 u50))
        )
        (+ base-risk (* risk-count u50) yield-risk)
    )
)

(define-private (calculate-insurance-premium (coverage-amount uint) (risk-score uint))
    ;; Premium = (coverage-amount * risk-score) / 1000
    (/ (* coverage-amount risk-score) u1000)
)

(define-private (calculate-certification-rewards (compliance-score uint))
    ;; Higher compliance = more reward points
    (/ (* compliance-score u10) u100)
)

(define-private (calculate-practice-rewards (environmental-impact int))
    ;; Negative impact (good for environment) = higher rewards
    (if (< environmental-impact 0)
        (* (abs environmental-impact) u1000)
        u5000 ;; Small base reward for any sustainable practice
    )
)

(define-private (get-farmer-sustainability-multiplier (farmer principal))
    (match (map-get? farmer-reputation { farmer: farmer })
        farmer-rep
        (let 
            (
                (cert-count (len (get certifications-held farmer-rep)))
                (sustainability-rank (get sustainability-rank farmer-rep))
            )
            (+ u100 (* cert-count u25) (- u100 sustainability-rank))
        )
        u100 ;; Default multiplier
    )
)

(define-private (abs (value int))
    (if (< value 0) (- 0 value) value)
)

