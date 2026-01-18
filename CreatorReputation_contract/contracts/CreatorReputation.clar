;; title: CreatorReputation
;; version: 1.0.0
;; summary: Content creator reputation oracle with engagement authenticity scoring
;; description: Measures engagement authenticity, content quality, and audience retention
;;              with network effect scoring multipliers for content creators

;; ========================================
;; CONSTANTS
;; ========================================

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-CREATOR-NOT-FOUND (err u101))
(define-constant ERR-CREATOR-EXISTS (err u102))
(define-constant ERR-INVALID-SCORE (err u103))
(define-constant ERR-ORACLE-NOT-FOUND (err u104))
(define-constant ERR-ORACLE-EXISTS (err u105))
(define-constant ERR-INVALID-WEIGHT (err u106))
(define-constant ERR-SELF-ENDORSEMENT (err u107))
(define-constant ERR-ALREADY-ENDORSED (err u108))
(define-constant ERR-NOT-ENDORSED (err u109))
(define-constant ERR-INVALID-MULTIPLIER (err u110))

;; Score bounds (0-1000 scale, representing 0.0-100.0%)
(define-constant MIN-SCORE u0)
(define-constant MAX-SCORE u1000)

;; Network effect multiplier bounds (100 = 1.0x, 500 = 5.0x)
(define-constant MIN-MULTIPLIER u100)
(define-constant MAX-MULTIPLIER u500)

;; Base multiplier (1.0x = 100)
(define-constant BASE-MULTIPLIER u100)

;; Thresholds for network effect tiers
(define-constant TIER-1-ENDORSEMENTS u5)   ;; 1.2x multiplier
(define-constant TIER-2-ENDORSEMENTS u15)  ;; 1.5x multiplier
(define-constant TIER-3-ENDORSEMENTS u30)  ;; 2.0x multiplier
(define-constant TIER-4-ENDORSEMENTS u50)  ;; 3.0x multiplier
(define-constant TIER-5-ENDORSEMENTS u100) ;; 5.0x multiplier

;; ========================================
;; DATA VARIABLES
;; ========================================

;; Total number of registered creators
(define-data-var total-creators uint u0)

;; Total number of registered oracles
(define-data-var total-oracles uint u0)

;; Global average reputation score (scaled by 100)
(define-data-var global-average-score uint u0)

;; ========================================
;; DATA MAPS
;; ========================================

;; Creator profile and reputation data
(define-map creators
  { creator: principal }
  {
    registered-at: uint,
    engagement-score: uint,      ;; Authenticity of engagement (0-1000)
    quality-score: uint,         ;; Content quality rating (0-1000)
    retention-score: uint,       ;; Audience retention metric (0-1000)
    composite-score: uint,       ;; Weighted average of all scores (0-1000)
    network-multiplier: uint,    ;; Network effect multiplier (100-500)
    final-reputation: uint,      ;; composite-score * network-multiplier / 100
    endorsement-count: uint,     ;; Number of endorsements received
    total-updates: uint,         ;; Number of score updates
    active: bool
  }
)

;; Authorized oracles that can update scores
(define-map oracles
  { oracle: principal }
  {
    registered-at: uint,
    engagement-weight: uint,    ;; Weight for engagement score (0-100)
    quality-weight: uint,       ;; Weight for quality score (0-100)
    retention-weight: uint,     ;; Weight for retention score (0-100)
    updates-made: uint,
    active: bool
  }
)

;; Track endorsements between creators
(define-map endorsements
  { endorser: principal, endorsed: principal }
  { timestamp: uint }
)

;; Track endorsement counts for network effect calculation
(define-map endorsement-counts
  { creator: principal }
  { count: uint }
)

;; Historical score snapshots for trend analysis
(define-map score-history
  { creator: principal, update-id: uint }
  {
    engagement-score: uint,
    quality-score: uint,
    retention-score: uint,
    composite-score: uint,
    timestamp: uint
  }
)

;; ========================================
;; PRIVATE FUNCTIONS
;; ========================================

;; Calculate weighted composite score
(define-private (calculate-composite-score
  (engagement uint)
  (quality uint)
  (retention uint)
  (eng-weight uint)
  (qual-weight uint)
  (ret-weight uint))
  (let (
    (total-weight (+ eng-weight (+ qual-weight ret-weight)))
    (weighted-sum (+ (* engagement eng-weight)
                     (+ (* quality qual-weight)
                        (* retention ret-weight))))
  )
    (if (> total-weight u0)
      (/ weighted-sum total-weight)
      u0
    )
  )
)

;; Calculate network effect multiplier based on endorsement count
(define-private (calculate-network-multiplier (endorsement-count uint))
  (if (>= endorsement-count TIER-5-ENDORSEMENTS)
    u500  ;; 5.0x
    (if (>= endorsement-count TIER-4-ENDORSEMENTS)
      u300  ;; 3.0x
      (if (>= endorsement-count TIER-3-ENDORSEMENTS)
        u200  ;; 2.0x
        (if (>= endorsement-count TIER-2-ENDORSEMENTS)
          u150  ;; 1.5x
          (if (>= endorsement-count TIER-1-ENDORSEMENTS)
            u120  ;; 1.2x
            u100  ;; 1.0x base
          )
        )
      )
    )
  )
)

;; Calculate final reputation with network multiplier
(define-private (calculate-final-reputation (composite uint) (multiplier uint))
  (/ (* composite multiplier) u100)
)

;; Validate score is within bounds
(define-private (is-valid-score (score uint))
  (and (>= score MIN-SCORE) (<= score MAX-SCORE))
)

;; Validate weight is within bounds (0-100)
(define-private (is-valid-weight (weight uint))
  (<= weight u100)
)

;; ========================================
;; PUBLIC FUNCTIONS - ADMIN
;; ========================================

;; Register a new oracle (admin only)
(define-public (register-oracle
  (oracle-address principal)
  (eng-weight uint)
  (qual-weight uint)
  (ret-weight uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-none (map-get? oracles { oracle: oracle-address })) ERR-ORACLE-EXISTS)
    (asserts! (is-valid-weight eng-weight) ERR-INVALID-WEIGHT)
    (asserts! (is-valid-weight qual-weight) ERR-INVALID-WEIGHT)
    (asserts! (is-valid-weight ret-weight) ERR-INVALID-WEIGHT)
    (asserts! (is-eq (+ eng-weight (+ qual-weight ret-weight)) u100) ERR-INVALID-WEIGHT)

    (map-set oracles
      { oracle: oracle-address }
      {
        registered-at: stacks-block-height,
        engagement-weight: eng-weight,
        quality-weight: qual-weight,
        retention-weight: ret-weight,
        updates-made: u0,
        active: true
      }
    )
    (var-set total-oracles (+ (var-get total-oracles) u1))
    (ok true)
  )
)

;; Deactivate an oracle (admin only)
(define-public (deactivate-oracle (oracle-address principal))
  (let ((oracle-data (unwrap! (map-get? oracles { oracle: oracle-address }) ERR-ORACLE-NOT-FOUND)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (map-set oracles
      { oracle: oracle-address }
      (merge oracle-data { active: false })
    )
    (ok true)
  )
)

;; Update oracle weights (admin only)
(define-public (update-oracle-weights
  (oracle-address principal)
  (eng-weight uint)
  (qual-weight uint)
  (ret-weight uint))
  (let ((oracle-data (unwrap! (map-get? oracles { oracle: oracle-address }) ERR-ORACLE-NOT-FOUND)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-weight eng-weight) ERR-INVALID-WEIGHT)
    (asserts! (is-valid-weight qual-weight) ERR-INVALID-WEIGHT)
    (asserts! (is-valid-weight ret-weight) ERR-INVALID-WEIGHT)
    (asserts! (is-eq (+ eng-weight (+ qual-weight ret-weight)) u100) ERR-INVALID-WEIGHT)

    (map-set oracles
      { oracle: oracle-address }
      (merge oracle-data {
        engagement-weight: eng-weight,
        quality-weight: qual-weight,
        retention-weight: ret-weight
      })
    )
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - CREATOR MANAGEMENT
;; ========================================

;; Register as a content creator
(define-public (register-creator)
  (begin
    (asserts! (is-none (map-get? creators { creator: tx-sender })) ERR-CREATOR-EXISTS)

    (map-set creators
      { creator: tx-sender }
      {
        registered-at: stacks-block-height,
        engagement-score: u0,
        quality-score: u0,
        retention-score: u0,
        composite-score: u0,
        network-multiplier: BASE-MULTIPLIER,
        final-reputation: u0,
        endorsement-count: u0,
        total-updates: u0,
        active: true
      }
    )
    (map-set endorsement-counts { creator: tx-sender } { count: u0 })
    (var-set total-creators (+ (var-get total-creators) u1))
    (ok true)
  )
)

;; Deactivate creator profile (creator only)
(define-public (deactivate-creator)
  (let ((creator-data (unwrap! (map-get? creators { creator: tx-sender }) ERR-CREATOR-NOT-FOUND)))
    (map-set creators
      { creator: tx-sender }
      (merge creator-data { active: false })
    )
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - ORACLE UPDATES
;; ========================================

;; Update creator reputation scores (oracle only)
(define-public (update-creator-scores
  (creator-address principal)
  (engagement uint)
  (quality uint)
  (retention uint))
  (let (
    (oracle-data (unwrap! (map-get? oracles { oracle: tx-sender }) ERR-ORACLE-NOT-FOUND))
    (creator-data (unwrap! (map-get? creators { creator: creator-address }) ERR-CREATOR-NOT-FOUND))
    (new-composite (calculate-composite-score
                     engagement quality retention
                     (get engagement-weight oracle-data)
                     (get quality-weight oracle-data)
                     (get retention-weight oracle-data)))
    (current-multiplier (get network-multiplier creator-data))
    (new-final (calculate-final-reputation new-composite current-multiplier))
    (update-id (get total-updates creator-data))
  )
    (asserts! (get active oracle-data) ERR-NOT-AUTHORIZED)
    (asserts! (get active creator-data) ERR-CREATOR-NOT-FOUND)
    (asserts! (is-valid-score engagement) ERR-INVALID-SCORE)
    (asserts! (is-valid-score quality) ERR-INVALID-SCORE)
    (asserts! (is-valid-score retention) ERR-INVALID-SCORE)

    ;; Store historical snapshot
    (map-set score-history
      { creator: creator-address, update-id: update-id }
      {
        engagement-score: engagement,
        quality-score: quality,
        retention-score: retention,
        composite-score: new-composite,
        timestamp: stacks-block-height
      }
    )

    ;; Update creator scores
    (map-set creators
      { creator: creator-address }
      (merge creator-data {
        engagement-score: engagement,
        quality-score: quality,
        retention-score: retention,
        composite-score: new-composite,
        final-reputation: new-final,
        total-updates: (+ update-id u1)
      })
    )

    ;; Update oracle stats
    (map-set oracles
      { oracle: tx-sender }
      (merge oracle-data { updates-made: (+ (get updates-made oracle-data) u1) })
    )

    (ok new-final)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - ENDORSEMENTS
;; ========================================

;; Endorse another creator (creator only)
(define-public (endorse-creator (endorsed-address principal))
  (let (
    (endorser-data (unwrap! (map-get? creators { creator: tx-sender }) ERR-CREATOR-NOT-FOUND))
    (endorsed-data (unwrap! (map-get? creators { creator: endorsed-address }) ERR-CREATOR-NOT-FOUND))
    (current-count-data (default-to { count: u0 } (map-get? endorsement-counts { creator: endorsed-address })))
    (new-count (+ (get count current-count-data) u1))
    (new-multiplier (calculate-network-multiplier new-count))
    (new-final (calculate-final-reputation (get composite-score endorsed-data) new-multiplier))
  )
    (asserts! (get active endorser-data) ERR-NOT-AUTHORIZED)
    (asserts! (get active endorsed-data) ERR-CREATOR-NOT-FOUND)
    (asserts! (not (is-eq tx-sender endorsed-address)) ERR-SELF-ENDORSEMENT)
    (asserts! (is-none (map-get? endorsements { endorser: tx-sender, endorsed: endorsed-address })) ERR-ALREADY-ENDORSED)

    ;; Record endorsement
    (map-set endorsements
      { endorser: tx-sender, endorsed: endorsed-address }
      { timestamp: stacks-block-height }
    )

    ;; Update endorsement count
    (map-set endorsement-counts
      { creator: endorsed-address }
      { count: new-count }
    )

    ;; Update endorsed creator with new multiplier and final reputation
    (map-set creators
      { creator: endorsed-address }
      (merge endorsed-data {
        endorsement-count: new-count,
        network-multiplier: new-multiplier,
        final-reputation: new-final
      })
    )

    (ok new-multiplier)
  )
)

;; Remove endorsement (endorser only)
(define-public (remove-endorsement (endorsed-address principal))
  (let (
    (endorser-data (unwrap! (map-get? creators { creator: tx-sender }) ERR-CREATOR-NOT-FOUND))
    (endorsed-data (unwrap! (map-get? creators { creator: endorsed-address }) ERR-CREATOR-NOT-FOUND))
    (endorsement-data (unwrap! (map-get? endorsements { endorser: tx-sender, endorsed: endorsed-address }) ERR-NOT-ENDORSED))
    (current-count-data (unwrap! (map-get? endorsement-counts { creator: endorsed-address }) ERR-CREATOR-NOT-FOUND))
    (new-count (if (> (get count current-count-data) u0)
                 (- (get count current-count-data) u1)
                 u0))
    (new-multiplier (calculate-network-multiplier new-count))
    (new-final (calculate-final-reputation (get composite-score endorsed-data) new-multiplier))
  )
    ;; Remove endorsement record
    (map-delete endorsements { endorser: tx-sender, endorsed: endorsed-address })

    ;; Update endorsement count
    (map-set endorsement-counts
      { creator: endorsed-address }
      { count: new-count }
    )

    ;; Update endorsed creator
    (map-set creators
      { creator: endorsed-address }
      (merge endorsed-data {
        endorsement-count: new-count,
        network-multiplier: new-multiplier,
        final-reputation: new-final
      })
    )

    (ok new-multiplier)
  )
)

;; ========================================
;; READ-ONLY FUNCTIONS
;; ========================================

;; Get creator full profile
(define-read-only (get-creator-profile (creator-address principal))
  (map-get? creators { creator: creator-address })
)

;; Get creator's final reputation score
(define-read-only (get-creator-reputation (creator-address principal))
  (match (map-get? creators { creator: creator-address })
    creator-data (some (get final-reputation creator-data))
    none
  )
)

;; Get creator's composite score (without network multiplier)
(define-read-only (get-creator-composite-score (creator-address principal))
  (match (map-get? creators { creator: creator-address })
    creator-data (some (get composite-score creator-data))
    none
  )
)

;; Get creator's network multiplier
(define-read-only (get-creator-multiplier (creator-address principal))
  (match (map-get? creators { creator: creator-address })
    creator-data (some (get network-multiplier creator-data))
    none
  )
)

;; Get individual score components
(define-read-only (get-creator-score-breakdown (creator-address principal))
  (match (map-get? creators { creator: creator-address })
    creator-data (some {
      engagement: (get engagement-score creator-data),
      quality: (get quality-score creator-data),
      retention: (get retention-score creator-data)
    })
    none
  )
)

;; Get oracle information
(define-read-only (get-oracle-info (oracle-address principal))
  (map-get? oracles { oracle: oracle-address })
)

;; Check if address is registered oracle
(define-read-only (is-oracle (address principal))
  (match (map-get? oracles { oracle: address })
    oracle-data (get active oracle-data)
    false
  )
)

;; Check if address is registered creator
(define-read-only (is-creator (address principal))
  (match (map-get? creators { creator: address })
    creator-data (get active creator-data)
    false
  )
)

;; Get endorsement status between two creators
(define-read-only (get-endorsement-status (endorser principal) (endorsed principal))
  (is-some (map-get? endorsements { endorser: endorser, endorsed: endorsed }))
)

;; Get creator's endorsement count
(define-read-only (get-endorsement-count (creator-address principal))
  (match (map-get? endorsement-counts { creator: creator-address })
    count-data (get count count-data)
    u0
  )
)

;; Get historical score snapshot
(define-read-only (get-score-history (creator-address principal) (update-id uint))
  (map-get? score-history { creator: creator-address, update-id: update-id })
)

;; Get total number of registered creators
(define-read-only (get-total-creators)
  (var-get total-creators)
)

;; Get total number of registered oracles
(define-read-only (get-total-oracles)
  (var-get total-oracles)
)

;; Get contract owner
(define-read-only (get-contract-owner)
  CONTRACT-OWNER
)

;; Calculate what network multiplier would be for given endorsement count
(define-read-only (preview-network-multiplier (endorsement-count uint))
  (calculate-network-multiplier endorsement-count)
)

;; Calculate what final reputation would be for given composite and multiplier
(define-read-only (preview-final-reputation (composite uint) (multiplier uint))
  (calculate-final-reputation composite multiplier)
)
