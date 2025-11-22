;; title: CauseVote
;; version: 1.0.0
;; summary: Community-driven charity voting platform
;; description: Enables transparent cause prioritization and donation distribution with escrow-locked fund release mechanics

;; ============================================
;; Constants
;; ============================================

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-already-voted (err u104))
(define-constant err-voting-closed (err u105))
(define-constant err-voting-active (err u106))
(define-constant err-insufficient-funds (err u107))
(define-constant err-unauthorized (err u108))
(define-constant err-invalid-status (err u109))

;; Cause status constants
(define-constant status-active u1)
(define-constant status-closed u2)
(define-constant status-funded u3)

;; ============================================
;; Data Variables
;; ============================================

(define-data-var cause-nonce uint u0)
(define-data-var campaign-nonce uint u0)
(define-data-var total-platform-donations uint u0)

;; ============================================
;; Data Maps
;; ============================================

;; Cause tracking
(define-map causes
    uint
    {
        name: (string-ascii 100),
        description: (string-ascii 500),
        beneficiary: principal,
        creator: principal,
        status: uint,
        total-votes: uint,
        total-donations: uint,
        created-at: uint
    }
)

;; Voter tracking per cause
(define-map votes
    { cause-id: uint, voter: principal }
    { weight: uint, voted-at: uint }
)

;; Campaign tracking for donation collection
(define-map campaigns
    uint
    {
        cause-id: uint,
        goal: uint,
        raised: uint,
        start-block: uint,
        end-block: uint,
        is-active: bool
    }
)

;; Donation tracking
(define-map donations
    { campaign-id: uint, donor: principal }
    { amount: uint, donated-at: uint }
)

;; Escrow balance per campaign
(define-map escrow-balances
    uint
    uint
)

;; User donation totals
(define-map user-total-donations
    principal
    uint
)

;; ============================================
;; Read-Only Functions
;; ============================================

(define-read-only (get-cause (cause-id uint))
    (map-get? causes cause-id)
)

(define-read-only (get-campaign (campaign-id uint))
    (map-get? campaigns campaign-id)
)

(define-read-only (get-vote (cause-id uint) (voter principal))
    (map-get? votes { cause-id: cause-id, voter: voter })
)

(define-read-only (get-donation (campaign-id uint) (donor principal))
    (map-get? donations { campaign-id: campaign-id, donor: donor })
)

(define-read-only (get-escrow-balance (campaign-id uint))
    (default-to u0 (map-get? escrow-balances campaign-id))
)

(define-read-only (get-user-total-donations (user principal))
    (default-to u0 (map-get? user-total-donations user))
)

(define-read-only (get-total-platform-donations)
    (var-get total-platform-donations)
)

(define-read-only (get-cause-nonce)
    (var-get cause-nonce)
)

(define-read-only (get-campaign-nonce)
    (var-get campaign-nonce)
)

(define-read-only (has-voted (cause-id uint) (voter principal))
    (is-some (map-get? votes { cause-id: cause-id, voter: voter }))
)

;; ============================================
;; Public Functions - Cause Management
;; ============================================

(define-public (create-cause (name (string-ascii 100)) (description (string-ascii 500)) (beneficiary principal))
    (let
        (
            (cause-id (+ (var-get cause-nonce) u1))
        )
        (asserts! (> (len name) u0) err-invalid-amount)
        (asserts! (> (len description) u0) err-invalid-amount)

        (map-set causes cause-id {
            name: name,
            description: description,
            beneficiary: beneficiary,
            creator: tx-sender,
            status: status-active,
            total-votes: u0,
            total-donations: u0,
            created-at: stacks-block-height
        })

        (var-set cause-nonce cause-id)
        (ok cause-id)
    )
)

(define-public (close-cause (cause-id uint))
    (let
        (
            (cause (unwrap! (map-get? causes cause-id) err-not-found))
        )
        (asserts! (or (is-eq tx-sender (get creator cause)) (is-eq tx-sender contract-owner)) err-unauthorized)
        (asserts! (is-eq (get status cause) status-active) err-invalid-status)

        (map-set causes cause-id (merge cause { status: status-closed }))
        (ok true)
    )
)

;; ============================================
;; Public Functions - Voting
;; ============================================

(define-public (vote-for-cause (cause-id uint) (weight uint))
    (let
        (
            (cause (unwrap! (map-get? causes cause-id) err-not-found))
        )
        (asserts! (is-eq (get status cause) status-active) err-voting-closed)
        (asserts! (is-none (map-get? votes { cause-id: cause-id, voter: tx-sender })) err-already-voted)
        (asserts! (> weight u0) err-invalid-amount)

        ;; Record vote
        (map-set votes
            { cause-id: cause-id, voter: tx-sender }
            { weight: weight, voted-at: stacks-block-height }
        )

        ;; Update cause vote count
        (map-set causes cause-id
            (merge cause { total-votes: (+ (get total-votes cause) weight) })
        )

        (ok true)
    )
)

;; ============================================
;; Public Functions - Campaign Management
;; ============================================

(define-public (create-campaign (cause-id uint) (goal uint) (duration-blocks uint))
    (let
        (
            (cause (unwrap! (map-get? causes cause-id) err-not-found))
            (campaign-id (+ (var-get campaign-nonce) u1))
        )
        (asserts! (or (is-eq tx-sender (get creator cause)) (is-eq tx-sender contract-owner)) err-unauthorized)
        (asserts! (is-eq (get status cause) status-active) err-voting-closed)
        (asserts! (> goal u0) err-invalid-amount)
        (asserts! (> duration-blocks u0) err-invalid-amount)

        (map-set campaigns campaign-id {
            cause-id: cause-id,
            goal: goal,
            raised: u0,
            start-block: stacks-block-height,
            end-block: (+ stacks-block-height duration-blocks),
            is-active: true
        })

        (map-set escrow-balances campaign-id u0)
        (var-set campaign-nonce campaign-id)
        (ok campaign-id)
    )
)

(define-public (close-campaign (campaign-id uint))
    (let
        (
            (campaign (unwrap! (map-get? campaigns campaign-id) err-not-found))
            (cause (unwrap! (map-get? causes (get cause-id campaign)) err-not-found))
        )
        (asserts! (or (is-eq tx-sender (get creator cause)) (is-eq tx-sender contract-owner)) err-unauthorized)
        (asserts! (get is-active campaign) err-voting-closed)

        (map-set campaigns campaign-id (merge campaign { is-active: false }))
        (ok true)
    )
)

;; ============================================
;; Public Functions - Donations
;; ============================================

(define-public (donate-to-campaign (campaign-id uint) (amount uint))
    (let
        (
            (campaign (unwrap! (map-get? campaigns campaign-id) err-not-found))
            (cause (unwrap! (map-get? causes (get cause-id campaign)) err-not-found))
            (current-donation (default-to { amount: u0, donated-at: u0 }
                (map-get? donations { campaign-id: campaign-id, donor: tx-sender })))
            (current-escrow (get-escrow-balance campaign-id))
            (user-donations (get-user-total-donations tx-sender))
        )
        (asserts! (get is-active campaign) err-voting-closed)
        (asserts! (<= stacks-block-height (get end-block campaign)) err-voting-closed)
        (asserts! (> amount u0) err-invalid-amount)

        ;; Transfer STX to contract (escrow)
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))

        ;; Update donation record
        (map-set donations
            { campaign-id: campaign-id, donor: tx-sender }
            {
                amount: (+ (get amount current-donation) amount),
                donated-at: stacks-block-height
            }
        )

        ;; Update escrow balance
        (map-set escrow-balances campaign-id (+ current-escrow amount))

        ;; Update campaign raised amount
        (map-set campaigns campaign-id
            (merge campaign { raised: (+ (get raised campaign) amount) })
        )

        ;; Update cause total donations
        (map-set causes (get cause-id campaign)
            (merge cause { total-donations: (+ (get total-donations cause) amount) })
        )

        ;; Update user total donations
        (map-set user-total-donations tx-sender (+ user-donations amount))

        ;; Update platform total
        (var-set total-platform-donations (+ (var-get total-platform-donations) amount))

        (ok true)
    )
)

;; ============================================
;; Public Functions - Fund Release
;; ============================================

(define-public (release-funds (campaign-id uint))
    (let
        (
            (campaign (unwrap! (map-get? campaigns campaign-id) err-not-found))
            (cause (unwrap! (map-get? causes (get cause-id campaign)) err-not-found))
            (escrow-amount (get-escrow-balance campaign-id))
        )
        ;; Only cause creator or contract owner can release funds
        (asserts! (or (is-eq tx-sender (get creator cause)) (is-eq tx-sender contract-owner)) err-unauthorized)
        (asserts! (> escrow-amount u0) err-insufficient-funds)

        ;; Transfer funds from escrow to beneficiary
        (try! (as-contract (stx-transfer? escrow-amount tx-sender (get beneficiary cause))))

        ;; Clear escrow balance
        (map-set escrow-balances campaign-id u0)

        ;; Update cause status to funded
        (map-set causes (get cause-id campaign)
            (merge cause { status: status-funded })
        )

        (ok escrow-amount)
    )
)

;; ============================================
;; Public Functions - Refunds
;; ============================================

(define-public (refund-donation (campaign-id uint))
    (let
        (
            (campaign (unwrap! (map-get? campaigns campaign-id) err-not-found))
            (cause (unwrap! (map-get? causes (get cause-id campaign)) err-not-found))
            (donation (unwrap! (map-get? donations { campaign-id: campaign-id, donor: tx-sender }) err-not-found))
            (refund-amount (get amount donation))
            (current-escrow (get-escrow-balance campaign-id))
            (user-donations (get-user-total-donations tx-sender))
        )
        ;; Can only refund if campaign is closed and cause is not funded
        (asserts! (not (get is-active campaign)) err-voting-active)
        (asserts! (not (is-eq (get status cause) status-funded)) err-invalid-status)
        (asserts! (>= current-escrow refund-amount) err-insufficient-funds)

        ;; Transfer refund from escrow to donor
        (try! (as-contract (stx-transfer? refund-amount tx-sender tx-sender)))

        ;; Remove donation record
        (map-delete donations { campaign-id: campaign-id, donor: tx-sender })

        ;; Update escrow balance
        (map-set escrow-balances campaign-id (- current-escrow refund-amount))

        ;; Update campaign raised amount
        (map-set campaigns campaign-id
            (merge campaign { raised: (- (get raised campaign) refund-amount) })
        )

        ;; Update cause total donations
        (map-set causes (get cause-id campaign)
            (merge cause { total-donations: (- (get total-donations cause) refund-amount) })
        )

        ;; Update user total donations
        (map-set user-total-donations tx-sender (- user-donations refund-amount))

        ;; Update platform total
        (var-set total-platform-donations (- (var-get total-platform-donations) refund-amount))

        (ok refund-amount)
    )
)
