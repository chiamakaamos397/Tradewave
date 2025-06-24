

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INVALID_AMOUNT (err u101))
(define-constant ERR_SHIPMENT_NOT_FOUND (err u102))
(define-constant ERR_ALREADY_EXISTS (err u103))
(define-constant ERR_INSUFFICIENT_FUNDS (err u104))
(define-constant ERR_INVALID_STATUS (err u105))
(define-constant ERR_CLAIM_EXPIRED (err u106))
(define-constant ERR_NOT_MEMBER (err u107))

(define-data-var next-shipment-id uint u1)
(define-data-var next-member-id uint u1)
(define-data-var insurance-pool uint u0)
(define-data-var total-members uint u0)

(define-map members principal {
    id: uint,
    business-name: (string-ascii 50),
    reputation-score: uint,
    total-trades: uint,
    joined-at: uint,
    is-active: bool
})

(define-map shipments uint {
    id: uint,
    sender: principal,
    receiver: principal,
    description: (string-ascii 100),
    value: uint,
    insurance-amount: uint,
    status: (string-ascii 20),
    created-at: uint,
    delivered-at: (optional uint),
    tracking-hash: (string-ascii 64)
})

(define-map trade-agreements uint {
    shipment-id: uint,
    terms: (string-ascii 200),
    agreed-by-sender: bool,
    agreed-by-receiver: bool,
    created-at: uint
})

(define-map insurance-claims uint {
    shipment-id: uint,
    claimant: principal,
    amount: uint,
    reason: (string-ascii 100),
    status: (string-ascii 20),
    created-at: uint,
    resolved-at: (optional uint)
})

(define-map member-balances principal uint)

(define-public (register-member (business-name (string-ascii 50)))
    (let ((member-id (var-get next-member-id))
          (caller tx-sender))
        (asserts! (is-none (map-get? members caller)) ERR_ALREADY_EXISTS)
        (map-set members caller {
            id: member-id,
            business-name: business-name,
            reputation-score: u100,
            total-trades: u0,
            joined-at: stacks-block-height,
            is-active: true
        })
        (var-set next-member-id (+ member-id u1))
        (var-set total-members (+ (var-get total-members) u1))
        (ok member-id)))

(define-public (create-shipment (receiver principal) (description (string-ascii 100)) (value uint) (insurance-amount uint) (tracking-hash (string-ascii 64)))
    (let ((shipment-id (var-get next-shipment-id))
          (sender tx-sender))
        (asserts! (is-some (map-get? members sender)) ERR_NOT_MEMBER)
        (asserts! (is-some (map-get? members receiver)) ERR_NOT_MEMBER)
        (asserts! (> value u0) ERR_INVALID_AMOUNT)
        (asserts! (> insurance-amount u0) ERR_INVALID_AMOUNT)
        (try! (stx-transfer? insurance-amount sender (as-contract tx-sender)))
        (map-set shipments shipment-id {
            id: shipment-id,
            sender: sender,
            receiver: receiver,
            description: description,
            value: value,
            insurance-amount: insurance-amount,
            status: "created",
            created-at: stacks-block-height,
            delivered-at: none,
            tracking-hash: tracking-hash
        })
        (var-set next-shipment-id (+ shipment-id u1))
        (var-set insurance-pool (+ (var-get insurance-pool) insurance-amount))
        (ok shipment-id)))

(define-public (create-trade-agreement (shipment-id uint) (terms (string-ascii 200)))
    (let ((shipment (unwrap! (map-get? shipments shipment-id) ERR_SHIPMENT_NOT_FOUND))
          (caller tx-sender))
        (asserts! (or (is-eq caller (get sender shipment)) (is-eq caller (get receiver shipment))) ERR_NOT_AUTHORIZED)
        (map-set trade-agreements shipment-id {
            shipment-id: shipment-id,
            terms: terms,
            agreed-by-sender: (is-eq caller (get sender shipment)),
            agreed-by-receiver: (is-eq caller (get receiver shipment)),
            created-at: stacks-block-height
        })
        (ok true)))

(define-public (agree-to-terms (shipment-id uint))
    (let ((agreement (unwrap! (map-get? trade-agreements shipment-id) ERR_SHIPMENT_NOT_FOUND))
          (shipment (unwrap! (map-get? shipments shipment-id) ERR_SHIPMENT_NOT_FOUND))
          (caller tx-sender))
        (asserts! (or (is-eq caller (get sender shipment)) (is-eq caller (get receiver shipment))) ERR_NOT_AUTHORIZED)
        (map-set trade-agreements shipment-id
            (merge agreement {
                agreed-by-sender: (or (get agreed-by-sender agreement) (is-eq caller (get sender shipment))),
                agreed-by-receiver: (or (get agreed-by-receiver agreement) (is-eq caller (get receiver shipment)))
            }))
        (ok true)))

(define-public (update-shipment-status (shipment-id uint) (new-status (string-ascii 20)))
    (let ((shipment (unwrap! (map-get? shipments shipment-id) ERR_SHIPMENT_NOT_FOUND))
          (caller tx-sender))
        (asserts! (or (is-eq caller (get sender shipment)) (is-eq caller (get receiver shipment))) ERR_NOT_AUTHORIZED)
        (map-set shipments shipment-id
            (merge shipment {
                status: new-status,
                delivered-at: (if (is-eq new-status "delivered") (some stacks-block-height) (get delivered-at shipment))
            }))
        (if (is-eq new-status "delivered")
            (begin
                (try! (update-member-reputation (get sender shipment) u10))
                (try! (update-member-reputation (get receiver shipment) u5))
                (try! (as-contract (stx-transfer? (get insurance-amount shipment) tx-sender (get sender shipment))))
                (var-set insurance-pool (- (var-get insurance-pool) (get insurance-amount shipment)))
                (ok true))
            (ok true))))

(define-public (file-insurance-claim (shipment-id uint) (amount uint) (reason (string-ascii 100)))
    (let ((shipment (unwrap! (map-get? shipments shipment-id) ERR_SHIPMENT_NOT_FOUND))
          (caller tx-sender))
        (asserts! (or (is-eq caller (get sender shipment)) (is-eq caller (get receiver shipment))) ERR_NOT_AUTHORIZED)
        (asserts! (<= amount (get insurance-amount shipment)) ERR_INVALID_AMOUNT)
        (asserts! (< (+ (get created-at shipment) u144) stacks-block-height) ERR_CLAIM_EXPIRED)
        (map-set insurance-claims shipment-id {
            shipment-id: shipment-id,
            claimant: caller,
            amount: amount,
            reason: reason,
            status: "pending",
            created-at: stacks-block-height,
            resolved-at: none
        })
        (ok true)))

(define-public (resolve-claim (shipment-id uint) (approved bool))
    (let ((claim (unwrap! (map-get? insurance-claims shipment-id) ERR_SHIPMENT_NOT_FOUND)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (if approved
            (begin
                (try! (as-contract (stx-transfer? (get amount claim) tx-sender (get claimant claim))))
                (var-set insurance-pool (- (var-get insurance-pool) (get amount claim)))
                (map-set insurance-claims shipment-id
                    (merge claim {
                        status: "approved",
                        resolved-at: (some stacks-block-height)
                    })))
            (map-set insurance-claims shipment-id
                (merge claim {
                    status: "rejected",
                    resolved-at: (some stacks-block-height)
                })))
        (ok approved)))

(define-public (contribute-to-pool (amount uint))
    (begin
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (var-set insurance-pool (+ (var-get insurance-pool) amount))
        (ok true)))

(define-private (update-member-reputation (member principal) (points uint))
    (let ((member-data (unwrap! (map-get? members member) ERR_NOT_MEMBER)))
        (map-set members member
            (merge member-data {
                reputation-score: (+ (get reputation-score member-data) points),
                total-trades: (+ (get total-trades member-data) u1)
            }))
        (ok true)))

(define-read-only (get-member (member principal))
    (map-get? members member))

(define-read-only (get-shipment (shipment-id uint))
    (map-get? shipments shipment-id))

(define-read-only (get-trade-agreement (shipment-id uint))
    (map-get? trade-agreements shipment-id))

(define-read-only (get-insurance-claim (shipment-id uint))
    (map-get? insurance-claims shipment-id))

(define-read-only (get-insurance-pool-balance)
    (var-get insurance-pool))

(define-read-only (get-total-members)
    (var-get total-members))

(define-read-only (get-contract-stats)
    {
        total-members: (var-get total-members),
        insurance-pool: (var-get insurance-pool),
        next-shipment-id: (var-get next-shipment-id),
        next-member-id: (var-get next-member-id)
    })