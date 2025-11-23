(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INVALID_STATE (err u102))
(define-constant ERR_INSUFFICIENT_FUNDS (err u103))
(define-constant ERR_ALREADY_EXISTS (err u104))
(define-constant ERR_EXPIRED (err u105))
(define-constant ERR_INVALID_AMOUNT (err u106))
(define-constant ERR_INVALID_THRESHOLD (err u107))
(define-constant ERR_ALREADY_APPROVED (err u108))
(define-constant ERR_NOT_APPROVER (err u109))

(define-constant CONTRACT_OWNER tx-sender)

(define-data-var next-escrow-id uint u1)
(define-data-var platform-fee-rate uint u250)

(define-map escrows
    uint
    {
        buyer: principal,
        seller: principal,
        amount: uint,
        delivery-deadline: uint,
        status: (string-ascii 20),
        created-at: uint,
        item-description: (string-ascii 500),
    }
)

(define-map escrow-disputes
    uint
    {
        initiated-by: principal,
        reason: (string-ascii 500),
        created-at: uint,
        resolved: bool,
    }
)

(define-map escrow-activity
    uint
    {
        last-status: (string-ascii 20),
        last-updated-at: uint,
        last-updated-by: principal,
    }
)

(define-map user-ratings
    principal
    {
        total-score: uint,
        total-transactions: uint,
    }
)

(define-map seller-balances
    principal
    uint
)

(define-map multisig-escrows
    uint
    {
        approvers: (list 10 principal),
        required-approvals: uint,
        current-approvals: uint,
    }
)

(define-map escrow-approvals
    {
        escrow-id: uint,
        approver: principal,
    }
    bool
)

(define-map escrow-notes
    {
        escrow-id: uint,
        author: principal,
    }
    {
        note: (string-ascii 500),
        last-updated-at: uint,
    }
)

(define-private (get-platform-fee (amount uint))
    (/ (* amount (var-get platform-fee-rate)) u10000)
)

(define-private (transfer-stx
        (amount uint)
        (sender principal)
        (recipient principal)
    )
    (stx-transfer? amount sender recipient)
)

(define-private (is-contract-owner)
    (is-eq tx-sender CONTRACT_OWNER)
)

(define-private (is-buyer-or-seller (escrow-id uint))
    (match (map-get? escrows escrow-id)
        escrow-data (or
            (is-eq tx-sender (get buyer escrow-data))
            (is-eq tx-sender (get seller escrow-data))
        )
        false
    )
)

(define-private (update-user-rating
        (user principal)
        (rating uint)
    )
    (let ((current-rating (default-to {
            total-score: u0,
            total-transactions: u0,
        }
            (map-get? user-ratings user)
        )))
        (map-set user-ratings user {
            total-score: (+ (get total-score current-rating) rating),
            total-transactions: (+ (get total-transactions current-rating) u1),
        })
    )
)

(define-private (set-escrow-activity
        (escrow-id uint)
        (status (string-ascii 20))
        (actor principal)
    )
    (map-set escrow-activity escrow-id {
        last-status: status,
        last-updated-at: stacks-block-height,
        last-updated-by: actor,
    })
)

(define-private (calculate-average-rating (user principal))
    (match (map-get? user-ratings user)
        rating-data (if (> (get total-transactions rating-data) u0)
            (/ (get total-score rating-data) (get total-transactions rating-data))
            u0
        )
        u0
    )
)

(define-public (create-escrow
        (seller principal)
        (delivery-deadline uint)
        (item-description (string-ascii 500))
    )
    (let (
            (escrow-id (var-get next-escrow-id))
            (amount (stx-get-balance tx-sender))
        )
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (asserts! (> delivery-deadline stacks-block-height) ERR_INVALID_STATE)
        (asserts! (not (is-eq tx-sender seller)) ERR_INVALID_STATE)

        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))

        (map-set escrows escrow-id {
            buyer: tx-sender,
            seller: seller,
            amount: amount,
            delivery-deadline: delivery-deadline,
            status: "pending",
            created-at: stacks-block-height,
            item-description: item-description,
        })

        (set-escrow-activity escrow-id "pending" tx-sender)

        (var-set next-escrow-id (+ escrow-id u1))
        (ok escrow-id)
    )
)

(define-public (create-escrow-with-amount
        (seller principal)
        (delivery-deadline uint)
        (item-description (string-ascii 500))
        (amount uint)
    )
    (let (
            (escrow-id (var-get next-escrow-id))
            (balance (stx-get-balance tx-sender))
        )
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (asserts! (<= amount balance) ERR_INSUFFICIENT_FUNDS)
        (asserts! (> delivery-deadline stacks-block-height) ERR_INVALID_STATE)
        (asserts! (not (is-eq tx-sender seller)) ERR_INVALID_STATE)

        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))

        (map-set escrows escrow-id {
            buyer: tx-sender,
            seller: seller,
            amount: amount,
            delivery-deadline: delivery-deadline,
            status: "pending",
            created-at: stacks-block-height,
            item-description: item-description,
        })

        (set-escrow-activity escrow-id "pending" tx-sender)

        (var-set next-escrow-id (+ escrow-id u1))
        (ok escrow-id)
    )
)

(define-public (create-multisig-escrow
        (seller principal)
        (delivery-deadline uint)
        (item-description (string-ascii 500))
        (approvers (list 10 principal))
        (required-approvals uint)
    )
    (let (
            (escrow-id (var-get next-escrow-id))
            (amount (stx-get-balance tx-sender))
            (approver-count (len approvers))
        )
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (asserts! (> delivery-deadline stacks-block-height) ERR_INVALID_STATE)
        (asserts! (not (is-eq tx-sender seller)) ERR_INVALID_STATE)
        (asserts! (> approver-count u0) ERR_INVALID_THRESHOLD)
        (asserts! (<= required-approvals approver-count) ERR_INVALID_THRESHOLD)
        (asserts! (> required-approvals u0) ERR_INVALID_THRESHOLD)

        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))

        (map-set escrows escrow-id {
            buyer: tx-sender,
            seller: seller,
            amount: amount,
            delivery-deadline: delivery-deadline,
            status: "multisig",
            created-at: stacks-block-height,
            item-description: item-description,
        })

        (set-escrow-activity escrow-id "multisig" tx-sender)

        (map-set multisig-escrows escrow-id {
            approvers: approvers,
            required-approvals: required-approvals,
            current-approvals: u0,
        })

        (var-set next-escrow-id (+ escrow-id u1))
        (ok escrow-id)
    )
)

(define-public (accept-escrow (escrow-id uint))
    (match (map-get? escrows escrow-id)
        escrow-data (begin
            (asserts! (is-eq tx-sender (get seller escrow-data)) ERR_UNAUTHORIZED)
            (asserts! (is-eq (get status escrow-data) "pending")
                ERR_INVALID_STATE
            )

            (map-set escrows escrow-id (merge escrow-data { status: "accepted" }))
            (set-escrow-activity escrow-id "accepted" tx-sender)
            (ok true)
        )
        ERR_NOT_FOUND
    )
)

(define-public (approve-multisig-release (escrow-id uint))
    (match (map-get? escrows escrow-id)
        escrow-data (match (map-get? multisig-escrows escrow-id)
            multisig-data (let (
                    (approval-key {
                        escrow-id: escrow-id,
                        approver: tx-sender,
                    })
                    (approvers (get approvers multisig-data))
                    (required-approvals (get required-approvals multisig-data))
                    (current-approvals (get current-approvals multisig-data))
                )
                (asserts! (is-eq (get status escrow-data) "multisig")
                    ERR_INVALID_STATE
                )
                (asserts! (is-some (index-of approvers tx-sender))
                    ERR_NOT_APPROVER
                )
                (asserts! (is-none (map-get? escrow-approvals approval-key))
                    ERR_ALREADY_APPROVED
                )

                (map-set escrow-approvals approval-key true)
                (let ((new-approval-count (+ current-approvals u1)))
                    (map-set multisig-escrows escrow-id
                        (merge multisig-data { current-approvals: new-approval-count })
                    )

                    (if (>= new-approval-count required-approvals)
                        (try! (execute-multisig-release escrow-id))
                        false
                    )
                    (ok true)
                )
            )
            ERR_NOT_FOUND
        )
        ERR_NOT_FOUND
    )
)

(define-private (execute-multisig-release (escrow-id uint))
    (match (map-get? escrows escrow-id)
        escrow-data (let (
                (amount (get amount escrow-data))
                (platform-fee (get-platform-fee amount))
                (seller-amount (- amount platform-fee))
                (seller (get seller escrow-data))
            )
            (try! (as-contract (stx-transfer? seller-amount tx-sender seller)))
            (try! (as-contract (stx-transfer? platform-fee tx-sender CONTRACT_OWNER)))

            (map-set escrows escrow-id
                (merge escrow-data { status: "completed" })
            )
            (set-escrow-activity escrow-id "completed" tx-sender)
            (ok true)
        )
        ERR_NOT_FOUND
    )
)

(define-public (mark-shipped (escrow-id uint))
    (match (map-get? escrows escrow-id)
        escrow-data (begin
            (asserts! (is-eq tx-sender (get seller escrow-data)) ERR_UNAUTHORIZED)
            (asserts! (is-eq (get status escrow-data) "accepted")
                ERR_INVALID_STATE
            )

            (map-set escrows escrow-id (merge escrow-data { status: "shipped" }))
            (set-escrow-activity escrow-id "shipped" tx-sender)
            (ok true)
        )
        ERR_NOT_FOUND
    )
)

(define-public (confirm-delivery
        (escrow-id uint)
        (seller-rating uint)
    )
    (match (map-get? escrows escrow-id)
        escrow-data (let (
                (amount (get amount escrow-data))
                (platform-fee (get-platform-fee amount))
                (seller-amount (- amount platform-fee))
                (seller (get seller escrow-data))
            )
            (asserts! (is-eq tx-sender (get buyer escrow-data)) ERR_UNAUTHORIZED)
            (asserts! (is-eq (get status escrow-data) "shipped")
                ERR_INVALID_STATE
            )
            (asserts! (<= seller-rating u5) ERR_INVALID_STATE)
            (asserts! (>= seller-rating u1) ERR_INVALID_STATE)

            (try! (as-contract (stx-transfer? seller-amount tx-sender seller)))
            (try! (as-contract (stx-transfer? platform-fee tx-sender CONTRACT_OWNER)))

            (update-user-rating seller seller-rating)

            (map-set escrows escrow-id
                (merge escrow-data { status: "completed" })
            )
            (set-escrow-activity escrow-id "completed" tx-sender)
            (ok true)
        )
        ERR_NOT_FOUND
    )
)

(define-public (initiate-dispute
        (escrow-id uint)
        (reason (string-ascii 500))
    )
    (match (map-get? escrows escrow-id)
        escrow-data (begin
            (asserts! (is-buyer-or-seller escrow-id) ERR_UNAUTHORIZED)
            (asserts!
                (or
                    (is-eq (get status escrow-data) "accepted")
                    (is-eq (get status escrow-data) "shipped")
                )
                ERR_INVALID_STATE
            )
            (asserts! (is-none (map-get? escrow-disputes escrow-id))
                ERR_ALREADY_EXISTS
            )

            (map-set escrow-disputes escrow-id {
                initiated-by: tx-sender,
                reason: reason,
                created-at: stacks-block-height,
                resolved: false,
            })

            (map-set escrows escrow-id (merge escrow-data { status: "disputed" }))
            (set-escrow-activity escrow-id "disputed" tx-sender)
            (ok true)
        )
        ERR_NOT_FOUND
    )
)

(define-public (resolve-dispute
        (escrow-id uint)
        (refund-buyer bool)
    )
    (match (map-get? escrows escrow-id)
        escrow-data (match (map-get? escrow-disputes escrow-id)
            dispute-data (let (
                    (amount (get amount escrow-data))
                    (buyer (get buyer escrow-data))
                    (seller (get seller escrow-data))
                )
                (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
                (asserts! (is-eq (get status escrow-data) "disputed")
                    ERR_INVALID_STATE
                )
                (asserts! (not (get resolved dispute-data)) ERR_INVALID_STATE)

                (if refund-buyer
                    (try! (as-contract (stx-transfer? amount tx-sender buyer)))
                    (try! (as-contract (stx-transfer? amount tx-sender seller)))
                )

                (map-set escrow-disputes escrow-id
                    (merge dispute-data { resolved: true })
                )

                (map-set escrows escrow-id
                    (merge escrow-data { status: "resolved" })
                )
                (set-escrow-activity escrow-id "resolved" tx-sender)
                (ok true)
            )
            ERR_NOT_FOUND
        )
        ERR_NOT_FOUND
    )
)

(define-public (cancel-escrow (escrow-id uint))
    (match (map-get? escrows escrow-id)
        escrow-data (let (
                (amount (get amount escrow-data))
                (buyer (get buyer escrow-data))
            )
            (asserts! (is-eq tx-sender buyer) ERR_UNAUTHORIZED)
            (asserts! (is-eq (get status escrow-data) "pending")
                ERR_INVALID_STATE
            )

            (try! (as-contract (stx-transfer? amount tx-sender buyer)))

            (map-set escrows escrow-id
                (merge escrow-data { status: "cancelled" })
            )
            (set-escrow-activity escrow-id "cancelled" tx-sender)
            (ok true)
        )
        ERR_NOT_FOUND
    )
)

(define-public (auto-release-expired (escrow-id uint))
    (match (map-get? escrows escrow-id)
        escrow-data (let (
                (amount (get amount escrow-data))
                (buyer (get buyer escrow-data))
                (deadline (get delivery-deadline escrow-data))
            )
            (asserts! (> stacks-block-height deadline) ERR_INVALID_STATE)
            (asserts! (is-eq (get status escrow-data) "shipped")
                ERR_INVALID_STATE
            )

            (try! (as-contract (stx-transfer? amount tx-sender buyer)))

            (map-set escrows escrow-id (merge escrow-data { status: "expired" }))
            (set-escrow-activity escrow-id "expired" tx-sender)
            (ok true)
        )
        ERR_NOT_FOUND
    )
)

(define-public (update-platform-fee (new-rate uint))
    (begin
        (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
        (asserts! (<= new-rate u1000) ERR_INVALID_STATE)
        (var-set platform-fee-rate new-rate)
        (ok true)
    )
)

(define-public (withdraw-seller-balance)
    (let ((balance (default-to u0 (map-get? seller-balances tx-sender))))
        (asserts! (> balance u0) ERR_INSUFFICIENT_FUNDS)

        (try! (stx-transfer? balance (as-contract tx-sender) tx-sender))
        (map-delete seller-balances tx-sender)
        (ok balance)
    )
)

(define-public (emergency-withdraw (escrow-id uint))
    (match (map-get? escrows escrow-id)
        escrow-data (let (
                (amount (get amount escrow-data))
                (buyer (get buyer escrow-data))
            )
            (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
            (asserts! (not (is-eq (get status escrow-data) "completed"))
                ERR_INVALID_STATE
            )

            (try! (as-contract (stx-transfer? amount tx-sender buyer)))

            (map-set escrows escrow-id
                (merge escrow-data { status: "emergency_withdrawn" })
            )
            (set-escrow-activity escrow-id "emergency_withdrawn" tx-sender)
            (ok true)
        )
        ERR_NOT_FOUND
    )
)

(define-read-only (get-escrow (escrow-id uint))
    (map-get? escrows escrow-id)
)

(define-read-only (get-dispute (escrow-id uint))
    (map-get? escrow-disputes escrow-id)
)

(define-read-only (get-user-rating (user principal))
    (calculate-average-rating user)
)

(define-read-only (get-user-stats (user principal))
    (map-get? user-ratings user)
)

(define-read-only (get-platform-fee-rate)
    (var-get platform-fee-rate)
)

(define-read-only (get-next-escrow-id)
    (var-get next-escrow-id)
)

(define-read-only (get-seller-balance (seller principal))
    (default-to u0 (map-get? seller-balances seller))
)

(define-read-only (is-escrow-expired (escrow-id uint))
    (match (map-get? escrows escrow-id)
        escrow-data (> stacks-block-height (get delivery-deadline escrow-data))
        false
    )
)

(define-read-only (can-auto-release (escrow-id uint))
    (match (map-get? escrows escrow-id)
        escrow-data (and
            (> stacks-block-height (get delivery-deadline escrow-data))
            (is-eq (get status escrow-data) "shipped")
        )
        false
    )
)

(define-read-only (get-escrow-value (escrow-id uint))
    (match (map-get? escrows escrow-id)
        escrow-data (some (get amount escrow-data))
        none
    )
)

(define-read-only (calculate-platform-fee (amount uint))
    (get-platform-fee amount)
)

(define-read-only (get-contract-balance)
    (stx-get-balance (as-contract tx-sender))
)

(define-public (rate-transaction
        (escrow-id uint)
        (other-party principal)
        (rating uint)
    )
    (match (map-get? escrows escrow-id)
        escrow-data (begin
            (asserts! (is-buyer-or-seller escrow-id) ERR_UNAUTHORIZED)
            (asserts! (is-eq (get status escrow-data) "completed")
                ERR_INVALID_STATE
            )
            (asserts! (<= rating u5) ERR_INVALID_STATE)
            (asserts! (>= rating u1) ERR_INVALID_STATE)
            (asserts!
                (or
                    (is-eq other-party (get buyer escrow-data))
                    (is-eq other-party (get seller escrow-data))
                )
                ERR_UNAUTHORIZED
            )
            (asserts! (not (is-eq tx-sender other-party)) ERR_INVALID_STATE)

            (update-user-rating other-party rating)
            (ok true)
        )
        ERR_NOT_FOUND
    )
)

(define-public (extend-deadline
        (escrow-id uint)
        (new-deadline uint)
    )
    (match (map-get? escrows escrow-id)
        escrow-data (begin
            (asserts! (is-eq tx-sender (get seller escrow-data)) ERR_UNAUTHORIZED)
            (asserts!
                (or
                    (is-eq (get status escrow-data) "accepted")
                    (is-eq (get status escrow-data) "shipped")
                )
                ERR_INVALID_STATE
            )
            (asserts! (> new-deadline (get delivery-deadline escrow-data))
                ERR_INVALID_STATE
            )

            (map-set escrows escrow-id
                (merge escrow-data { delivery-deadline: new-deadline })
            )
            (set-escrow-activity escrow-id (get status escrow-data) tx-sender)
            (ok true)
        )
        ERR_NOT_FOUND
    )
)

(define-public (partial-refund
        (escrow-id uint)
        (refund-amount uint)
    )
    (match (map-get? escrows escrow-id)
        escrow-data (let (
                (total-amount (get amount escrow-data))
                (buyer (get buyer escrow-data))
                (remaining-amount (- total-amount refund-amount))
            )
            (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
            (asserts! (not (is-eq (get status escrow-data) "completed"))
                ERR_INVALID_STATE
            )
            (asserts! (< refund-amount total-amount) ERR_INVALID_AMOUNT)

            (try! (as-contract (stx-transfer? refund-amount tx-sender buyer)))

            (map-set escrows escrow-id
                (merge escrow-data { amount: remaining-amount })
            )
            (set-escrow-activity escrow-id (get status escrow-data) tx-sender)
            (ok true)
        )
        ERR_NOT_FOUND
    )
)

(define-public (set-escrow-note
        (escrow-id uint)
        (note (string-ascii 500))
    )
    (match (map-get? escrows escrow-id)
        escrow-data (begin
            (asserts! (is-buyer-or-seller escrow-id) ERR_UNAUTHORIZED)
            (map-set escrow-notes
                {
                    escrow-id: escrow-id,
                    author: tx-sender,
                }
                {
                    note: note,
                    last-updated-at: stacks-block-height,
                }
            )
            (ok true)
        )
        ERR_NOT_FOUND
    )
)

(define-read-only (get-escrow-summary (escrow-id uint))
    (match (map-get? escrows escrow-id)
        escrow-data (some {
            escrow-id: escrow-id,
            buyer: (get buyer escrow-data),
            seller: (get seller escrow-data),
            amount: (get amount escrow-data),
            status: (get status escrow-data),
            delivery-deadline: (get delivery-deadline escrow-data),
            is-expired: (> stacks-block-height (get delivery-deadline escrow-data)),
            platform-fee: (get-platform-fee (get amount escrow-data)),
        })
        none
    )
)

(define-read-only (get-escrow-notes (escrow-id uint))
    (match (map-get? escrows escrow-id)
        escrow-data (let (
                (buyer (get buyer escrow-data))
                (seller (get seller escrow-data))
                (buyer-note (map-get? escrow-notes {
                    escrow-id: escrow-id,
                    author: buyer,
                }))
                (seller-note (map-get? escrow-notes {
                    escrow-id: escrow-id,
                    author: seller,
                }))
            )
            (some {
                buyer-note: buyer-note,
                seller-note: seller-note,
            })
        )
        none
    )
)

(define-read-only (get-multisig-info (escrow-id uint))
    (map-get? multisig-escrows escrow-id)
)

(define-read-only (get-escrow-activity (escrow-id uint))
    (map-get? escrow-activity escrow-id)
)

(define-read-only (has-approved
        (escrow-id uint)
        (approver principal)
    )
    (is-some (map-get? escrow-approvals {
        escrow-id: escrow-id,
        approver: approver,
    }))
)

(define-read-only (get-multisig-progress (escrow-id uint))
    (match (map-get? multisig-escrows escrow-id)
        multisig-data (some {
            current-approvals: (get current-approvals multisig-data),
            required-approvals: (get required-approvals multisig-data),
            approvers: (get approvers multisig-data),
            is-ready: (>= (get current-approvals multisig-data)
                (get required-approvals multisig-data)
            ),
        })
        none
    )
)

(define-read-only (is-valid-approver
        (escrow-id uint)
        (approver principal)
    )
    (match (map-get? multisig-escrows escrow-id)
        multisig-data (is-some (index-of (get approvers multisig-data) approver))
        false
    )
)
