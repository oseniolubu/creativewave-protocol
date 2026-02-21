;; CreativeWave - Creative Authenticity and Cultural Impact Platform
;; Clarity Version 2 / Epoch 2.1
;;
;; Three-layer architecture:
;;   Genesis Layer    - cryptographic fingerprinting of creative works
;;   Collaboration Layer - contributor tracking and revenue sharing
;;   Impact Layer     - cultural influence and social impact measurement

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-WORK-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-SHARE (err u103))
(define-constant ERR-INVALID-AMOUNT (err u104))
(define-constant ERR-COLLABORATOR-NOT-FOUND (err u105))
(define-constant ERR-PARTNER-NOT-FOUND (err u106))

;; Revenue share basis points (100 = 1%)
(define-constant BASIS-POINTS u10000)

;; ============================================================
;; DATA MAPS AND VARS
;; ============================================================

;; Sequential ID counter for creative works
(define-data-var next-work-id uint u1)

;; Genesis Layer: core creative work record
(define-map creative-works
  { work-id: uint }
  {
    creator: principal,
    title: (string-utf8 256),
    content-hash: (buff 32),       ;; SHA-256 fingerprint of the creative work
    waveform-signature: (buff 64), ;; Creative Resonance Protocol signature
    parent-work-id: (optional uint), ;; derivative work lineage
    created-at: uint,              ;; block height at creation
    is-active: bool
  }
)

;; Collaboration Layer: contributor shares (basis points out of 10000)
(define-map collaborators
  { work-id: uint, collaborator: principal }
  { share-bps: uint, accumulated-rewards: uint }
)

;; List of collaborators per work (up to 10)
(define-map work-collaborator-list
  { work-id: uint }
  { collaborators: (list 10 principal) }
)

;; Impact Layer: cultural and social impact metrics
(define-map impact-metrics
  { work-id: uint }
  {
    influence-score: uint,      ;; aggregate influence across derivative works
    derivative-count: uint,     ;; number of works derived from this one
    mental-health-score: uint,  ;; verified mental health impact (0-100)
    education-score: uint,      ;; verified education impact (0-100)
    community-score: uint,      ;; verified community cohesion impact (0-100)
    social-impact-rewards: uint ;; STX (in micro-STX) earned via Social Impact Mining
  }
)

;; Registered impact partners (oracles authorized to submit verified metrics)
(define-map impact-partners
  { partner: principal }
  { name: (string-utf8 64), is-active: bool }
)

;; Style influence: tracks which works influenced a given work
(define-map style-influences
  { influenced-work-id: uint, source-work-id: uint }
  { influence-weight: uint } ;; 1-100
)

;; Accumulated micro-payments owed to creators for style influence
(define-map style-royalties
  { work-id: uint }
  { pending-royalties: uint }
)

;; ============================================================
;; PRIVATE HELPERS
;; ============================================================

(define-private (is-owner) (is-eq tx-sender CONTRACT-OWNER))

(define-private (work-exists (work-id uint))
  (is-some (map-get? creative-works { work-id: work-id }))
)

(define-private (get-collaborators-or-empty (work-id uint))
  (default-to
    { collaborators: (list) }
    (map-get? work-collaborator-list { work-id: work-id })
  )
)

;; ============================================================
;; GENESIS LAYER - Work Registration
;; ============================================================

;; Register a new creative work
(define-public (register-work
    (title (string-utf8 256))
    (content-hash (buff 32))
    (waveform-signature (buff 64))
    (parent-work-id (optional uint)))
  (let
    (
      (work-id (var-get next-work-id))
    )
    ;; Validate parent exists if specified
    (match parent-work-id
      pid (asserts! (work-exists pid) ERR-WORK-NOT-FOUND)
      true
    )
    ;; Store the creative work
    (map-set creative-works
      { work-id: work-id }
      {
        creator: tx-sender,
        title: title,
        content-hash: content-hash,
        waveform-signature: waveform-signature,
        parent-work-id: parent-work-id,
        created-at: block-height,
        is-active: true
      }
    )
    ;; Initialize impact metrics
    (map-set impact-metrics
      { work-id: work-id }
      {
        influence-score: u0,
        derivative-count: u0,
        mental-health-score: u0,
        education-score: u0,
        community-score: u0,
        social-impact-rewards: u0
      }
    )
    ;; Initialize royalties
    (map-set style-royalties { work-id: work-id } { pending-royalties: u0 })
    ;; If derivative, increment parent derivative count
    (match parent-work-id
      pid (match (map-get? impact-metrics { work-id: pid })
        parent-metrics (map-set impact-metrics
          { work-id: pid }
          (merge parent-metrics
            { derivative-count: (+ (get derivative-count parent-metrics) u1) }
          )
        )
        true
      )
      true
    )
    ;; Add creator as default collaborator with full share
    (map-set collaborators
      { work-id: work-id, collaborator: tx-sender }
      { share-bps: BASIS-POINTS, accumulated-rewards: u0 }
    )
    (map-set work-collaborator-list
      { work-id: work-id }
      { collaborators: (list tx-sender) }
    )
    (var-set next-work-id (+ work-id u1))
    (ok work-id)
  )
)

;; Update the waveform signature (Creative Resonance Protocol evolution)
(define-public (update-waveform (work-id uint) (new-signature (buff 64)))
  (let ((work (unwrap! (map-get? creative-works { work-id: work-id }) ERR-WORK-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get creator work)) ERR-NOT-AUTHORIZED)
    (map-set creative-works { work-id: work-id }
      (merge work { waveform-signature: new-signature })
    )
    (ok true)
  )
)

;; ============================================================
;; COLLABORATION LAYER - Contributor Management and Revenue Share
;; ============================================================

;; Add or update a collaborator's share. Shares across all collaborators must
;; remain within bounds -- this simplified version allows the creator to set
;; individual shares; full reconciliation is left to off-chain tooling.
(define-public (set-collaborator-share
    (work-id uint)
    (collaborator principal)
    (share-bps uint))
  (let
    (
      (work (unwrap! (map-get? creative-works { work-id: work-id }) ERR-WORK-NOT-FOUND))
      (existing (map-get? collaborators { work-id: work-id, collaborator: collaborator }))
      (existing-data (default-to { share-bps: u0, accumulated-rewards: u0 } existing))
      (prev-rewards (get accumulated-rewards existing-data))
    )
    (asserts! (is-eq tx-sender (get creator work)) ERR-NOT-AUTHORIZED)
    (asserts! (<= share-bps BASIS-POINTS) ERR-INVALID-SHARE)
    ;; If new collaborator, append principal to the work's collaborator list
    (if (is-none existing)
      (let ((clist (get collaborators (get-collaborators-or-empty work-id))))
        (map-set work-collaborator-list
          { work-id: work-id }
          { collaborators: (unwrap-panic (as-max-len? (append clist collaborator) u10)) }
        )
      )
      true
    )
    ;; Set or update the collaborator's share, preserving any accumulated rewards
    (map-set collaborators
      { work-id: work-id, collaborator: collaborator }
      { share-bps: share-bps, accumulated-rewards: prev-rewards }
    )
    (ok true)
  )
)

;; Distribute STX to all collaborators of a work proportionally
(define-public (distribute-revenue (work-id uint) (amount uint))
  (let
    (
      (work (unwrap! (map-get? creative-works { work-id: work-id }) ERR-WORK-NOT-FOUND))
      (clist (get collaborators (get-collaborators-or-empty work-id)))
    )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    ;; Transfer STX from caller into contract escrow
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    ;; Use fold to iterate collaborators, carrying {work-id, total} as accumulator
    (fold credit-collaborator-reward clist { work-id: work-id, total: amount })
    (ok true)
  )
)

;; Internal fold helper: credit one collaborator and pass accumulator through unchanged.
;; Clarity fold signature: (f item accumulator) -> accumulator
(define-private (credit-collaborator-reward
    (collaborator principal)
    (acc { work-id: uint, total: uint }))
  (let
    (
      (work-id (get work-id acc))
      (total (get total acc))
      (collab-data (default-to
        { share-bps: u0, accumulated-rewards: u0 }
        (map-get? collaborators { work-id: work-id, collaborator: collaborator })
      ))
      (share (/ (* total (get share-bps collab-data)) BASIS-POINTS))
    )
    (map-set collaborators
      { work-id: work-id, collaborator: collaborator }
      (merge collab-data
        { accumulated-rewards: (+ (get accumulated-rewards collab-data) share) }
      )
    )
    ;; Return accumulator unchanged so fold can continue
    acc
  )
)

;; Collaborator withdraws their accumulated rewards
(define-public (withdraw-rewards (work-id uint))
  (let
    (
      (caller tx-sender)
      (collab-data (unwrap! (map-get? collaborators { work-id: work-id, collaborator: caller })
        ERR-COLLABORATOR-NOT-FOUND))
      (amount (get accumulated-rewards collab-data))
    )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (map-set collaborators
      { work-id: work-id, collaborator: caller }
      (merge collab-data { accumulated-rewards: u0 })
    )
    ;; as-contract makes tx-sender the contract; send to caller (original tx-sender)
    (as-contract (stx-transfer? amount tx-sender caller))
  )
)

;; ============================================================
;; IMPACT LAYER - Social Impact Mining and Influence Tracking
;; ============================================================

;; Register an authorized impact partner (oracle)
(define-public (register-impact-partner (partner principal) (name (string-utf8 64)))
  (begin
    (asserts! (is-owner) ERR-NOT-AUTHORIZED)
    (map-set impact-partners { partner: partner } { name: name, is-active: true })
    (ok true)
  )
)

;; Deactivate an impact partner
(define-public (deactivate-impact-partner (partner principal))
  (begin
    (asserts! (is-owner) ERR-NOT-AUTHORIZED)
    (let ((p (unwrap! (map-get? impact-partners { partner: partner }) ERR-PARTNER-NOT-FOUND)))
      (map-set impact-partners { partner: partner } (merge p { is-active: false }))
      (ok true)
    )
  )
)

;; Impact partner submits verified social impact scores for a work
(define-public (submit-impact-scores
    (work-id uint)
    (mental-health-score uint)
    (education-score uint)
    (community-score uint))
  (let
    (
      (partner-data (unwrap! (map-get? impact-partners { partner: tx-sender }) ERR-NOT-AUTHORIZED))
      (metrics (unwrap! (map-get? impact-metrics { work-id: work-id }) ERR-WORK-NOT-FOUND))
    )
    (asserts! (get is-active partner-data) ERR-NOT-AUTHORIZED)
    (asserts! (<= mental-health-score u100) ERR-INVALID-AMOUNT)
    (asserts! (<= education-score u100) ERR-INVALID-AMOUNT)
    (asserts! (<= community-score u100) ERR-INVALID-AMOUNT)
    ;; Compute social impact reward: 1 micro-STX per combined score point
    (let
      (
        (combined-score (+ mental-health-score (+ education-score community-score)))
        (reward combined-score) ;; placeholder: 1 uSTX per score point
      )
      (map-set impact-metrics { work-id: work-id }
        (merge metrics
          {
            mental-health-score: mental-health-score,
            education-score: education-score,
            community-score: community-score,
            social-impact-rewards: (+ (get social-impact-rewards metrics) reward)
          }
        )
      )
      (ok reward)
    )
  )
)

;; Record a style influence relationship between works
(define-public (record-style-influence
    (influenced-work-id uint)
    (source-work-id uint)
    (influence-weight uint))
  (let
    (
      (influenced (unwrap! (map-get? creative-works { work-id: influenced-work-id }) ERR-WORK-NOT-FOUND))
      (source-metrics (unwrap! (map-get? impact-metrics { work-id: source-work-id }) ERR-WORK-NOT-FOUND))
    )
    ;; Only the creator of the influenced work records the influence
    (asserts! (is-eq tx-sender (get creator influenced)) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= influence-weight u1) (<= influence-weight u100)) ERR-INVALID-AMOUNT)
    (map-set style-influences
      { influenced-work-id: influenced-work-id, source-work-id: source-work-id }
      { influence-weight: influence-weight }
    )
    ;; Update source work influence score
    (map-set impact-metrics { work-id: source-work-id }
      (merge source-metrics
        { influence-score: (+ (get influence-score source-metrics) influence-weight) }
      )
    )
    ;; Accrue a micro-payment to the source work
    (let ((royalties (default-to { pending-royalties: u0 }
            (map-get? style-royalties { work-id: source-work-id }))))
      (map-set style-royalties { work-id: source-work-id }
        { pending-royalties: (+ (get pending-royalties royalties) influence-weight) }
      )
    )
    (ok true)
  )
)

;; Creator claims pending style royalties for their work
(define-public (claim-style-royalties (work-id uint))
  (let
    (
      (work (unwrap! (map-get? creative-works { work-id: work-id }) ERR-WORK-NOT-FOUND))
      (royalties (unwrap! (map-get? style-royalties { work-id: work-id }) ERR-WORK-NOT-FOUND))
      (amount (get pending-royalties royalties))
      ;; Capture creator now; inside as-contract tx-sender becomes the contract
      (creator (get creator work))
    )
    (asserts! (is-eq tx-sender creator) ERR-NOT-AUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (map-set style-royalties { work-id: work-id } { pending-royalties: u0 })
    ;; as-contract sets tx-sender to contract principal; recipient is captured creator
    (as-contract (stx-transfer? amount tx-sender creator))
  )
)

;; ============================================================
;; READ-ONLY FUNCTIONS
;; ============================================================

(define-read-only (get-work (work-id uint))
  (map-get? creative-works { work-id: work-id })
)

(define-read-only (get-impact-metrics (work-id uint))
  (map-get? impact-metrics { work-id: work-id })
)

(define-read-only (get-collaborator (work-id uint) (collaborator principal))
  (map-get? collaborators { work-id: work-id, collaborator: collaborator })
)

(define-read-only (get-work-collaborators (work-id uint))
  (get-collaborators-or-empty work-id)
)

(define-read-only (get-style-royalties (work-id uint))
  (map-get? style-royalties { work-id: work-id })
)

(define-read-only (get-style-influence (influenced-work-id uint) (source-work-id uint))
  (map-get? style-influences
    { influenced-work-id: influenced-work-id, source-work-id: source-work-id }
  )
)

(define-read-only (get-next-work-id)
  (var-get next-work-id)
)
