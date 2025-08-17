

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INVALID_AMOUNT (err u101))
(define-constant ERR_SHIPMENT_NOT_FOUND (err u102))
(define-constant ERR_ALREADY_EXISTS (err u103))
(define-constant ERR_INSUFFICIENT_FUNDS (err u104))
(define-constant ERR_INVALID_STATUS (err u105))
(define-constant ERR_CLAIM_EXPIRED (err u106))
(define-constant ERR_NOT_MEMBER (err u107))
(define-constant ERR_ESCROW_NOT_FOUND (err u108))
(define-constant ERR_PAYMENT_NOT_FOUND (err u109))
(define-constant ERR_INVALID_MILESTONE (err u110))
(define-constant ERR_ESCROW_LOCKED (err u111))
(define-constant ERR_PAYMENT_RELEASED (err u112))
(define-constant ERR_INSUFFICIENT_ESCROW (err u113))
(define-constant ERR_DISPUTE_ACTIVE (err u114))
(define-constant ERR_INVALID_PERCENTAGE (err u115))
(define-constant ERR_NOT_ARBITRATOR (err u116))
(define-constant ERR_ARBITRATION_NOT_FOUND (err u117))
(define-constant ERR_INVALID_VOTE (err u118))
(define-constant ERR_ARBITRATION_COMPLETED (err u119))
(define-constant ERR_INSUFFICIENT_STAKE (err u120))
(define-constant ERR_ARBITRATOR_EXISTS (err u121))
(define-constant ERR_APPEAL_EXPIRED (err u122))
(define-constant ERR_INVALID_ARBITRATOR_COUNT (err u123))

(define-data-var next-shipment-id uint u1)
(define-data-var next-escrow-id uint u1)
(define-data-var next-payment-id uint u1)
(define-data-var next-member-id uint u1)
(define-data-var insurance-pool uint u0)
(define-data-var total-members uint u0)
(define-data-var next-arbitration-id uint u1)
(define-data-var next-arbitrator-id uint u1)
(define-data-var min-arbitrator-stake uint u1000000)
(define-data-var arbitration-fee uint u50000)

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

(define-map escrow-accounts uint {
    id: uint,
    shipment-id: uint,
    buyer: principal,
    seller: principal,
    total-amount: uint,
    locked-amount: uint,
    released-amount: uint,
    status: (string-ascii 20),
    created-at: uint,
    dispute-deadline: uint,
    dispute-active: bool,
    auto-release-enabled: bool
})

(define-map payment-schedule uint {
    id: uint,
    escrow-id: uint,
    milestone-name: (string-ascii 50),
    percentage: uint,
    amount: uint,
    due-date: uint,
    status: (string-ascii 20),
    released-at: (optional uint),
    approved-by-buyer: bool,
    approved-by-seller: bool
})

(define-map escrow-disputes uint {
    escrow-id: uint,
    complainant: principal,
    reason: (string-ascii 200),
    requested-amount: uint,
    status: (string-ascii 20),
    created-at: uint,
    resolved-at: (optional uint),
    resolution: (optional (string-ascii 100))
})

(define-map arbitrators principal {
    id: uint,
    staked-amount: uint,
    reputation-score: uint,
    total-cases: uint,
    successful-cases: uint,
    joined-at: uint,
    is-active: bool,
    specializations: (list 5 (string-ascii 30))
})

(define-map arbitration-cases uint {
    id: uint,
    dispute-type: (string-ascii 20),
    disputed-amount: uint,
    complainant: principal,
    defendant: principal,
    description: (string-ascii 300),
    evidence-hash: (string-ascii 64),
    assigned-arbitrators: (list 5 principal),
    votes: (list 5 {arbitrator: principal, vote: (string-ascii 20), reasoning: (string-ascii 200)}),
    status: (string-ascii 20),
    created-at: uint,
    voting-deadline: uint,
    appeal-deadline: uint,
    final-decision: (optional (string-ascii 20)),
    compensation-amount: uint,
    fee-paid: uint
})

(define-map arbitrator-votes {arbitration-id: uint, arbitrator: principal} {
    vote: (string-ascii 20),
    reasoning: (string-ascii 200),
    voted-at: uint,
    stake-weight: uint
})

(define-map arbitration-appeals uint {
    arbitration-id: uint,
    appellant: principal,
    appeal-reason: (string-ascii 200),
    additional-evidence: (string-ascii 64),
    appeal-fee: uint,
    status: (string-ascii 20),
    created-at: uint,
    new-arbitrators: (list 5 principal)
})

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

(define-public (create-escrow (shipment-id uint) (amount uint) (dispute-deadline-blocks uint) (auto-release bool))
    (let ((escrow-id (var-get next-escrow-id))
          (shipment (unwrap! (map-get? shipments shipment-id) ERR_SHIPMENT_NOT_FOUND))
          (caller tx-sender))
        (asserts! (is-eq caller (get receiver shipment)) ERR_NOT_AUTHORIZED)
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (try! (stx-transfer? amount caller (as-contract tx-sender)))
        (map-set escrow-accounts escrow-id {
            id: escrow-id,
            shipment-id: shipment-id,
            buyer: caller,
            seller: (get sender shipment),
            total-amount: amount,
            locked-amount: amount,
            released-amount: u0,
            status: "active",
            created-at: stacks-block-height,
            dispute-deadline: (+ stacks-block-height dispute-deadline-blocks),
            dispute-active: false,
            auto-release-enabled: auto-release
        })
        (var-set next-escrow-id (+ escrow-id u1))
        (ok escrow-id)))

(define-public (create-payment-milestone (escrow-id uint) (milestone-name (string-ascii 50)) (percentage uint) (due-date-blocks uint))
    (let ((payment-id (var-get next-payment-id))
          (escrow (unwrap! (map-get? escrow-accounts escrow-id) ERR_ESCROW_NOT_FOUND))
          (caller tx-sender))
        (asserts! (or (is-eq caller (get buyer escrow)) (is-eq caller (get seller escrow))) ERR_NOT_AUTHORIZED)
        (asserts! (and (> percentage u0) (<= percentage u100)) ERR_INVALID_PERCENTAGE)
        (asserts! (is-eq (get status escrow) "active") ERR_ESCROW_LOCKED)
        (let ((milestone-amount (/ (* (get total-amount escrow) percentage) u100)))
            (map-set payment-schedule payment-id {
                id: payment-id,
                escrow-id: escrow-id,
                milestone-name: milestone-name,
                percentage: percentage,
                amount: milestone-amount,
                due-date: (+ stacks-block-height due-date-blocks),
                status: "pending",
                released-at: none,
                approved-by-buyer: false,
                approved-by-seller: false
            })
            (var-set next-payment-id (+ payment-id u1))
            (ok payment-id))))

(define-public (approve-payment (payment-id uint))
    (let ((payment (unwrap! (map-get? payment-schedule payment-id) ERR_PAYMENT_NOT_FOUND))
          (escrow (unwrap! (map-get? escrow-accounts (get escrow-id payment)) ERR_ESCROW_NOT_FOUND))
          (caller tx-sender))
        (asserts! (or (is-eq caller (get buyer escrow)) (is-eq caller (get seller escrow))) ERR_NOT_AUTHORIZED)
        (asserts! (is-eq (get status payment) "pending") ERR_PAYMENT_RELEASED)
        (asserts! (not (get dispute-active escrow)) ERR_DISPUTE_ACTIVE)
        (map-set payment-schedule payment-id
            (merge payment {
                approved-by-buyer: (or (get approved-by-buyer payment) (is-eq caller (get buyer escrow))),
                approved-by-seller: (or (get approved-by-seller payment) (is-eq caller (get seller escrow)))
            }))
        (let ((updated-payment (unwrap! (map-get? payment-schedule payment-id) ERR_PAYMENT_NOT_FOUND)))
            (if (and (get approved-by-buyer updated-payment) (get approved-by-seller updated-payment))
                (release-payment-internal payment-id)
                (ok true)))))

(define-public (auto-release-payment (payment-id uint))
    (let ((payment (unwrap! (map-get? payment-schedule payment-id) ERR_PAYMENT_NOT_FOUND))
          (escrow (unwrap! (map-get? escrow-accounts (get escrow-id payment)) ERR_ESCROW_NOT_FOUND)))
        (asserts! (get auto-release-enabled escrow) ERR_NOT_AUTHORIZED)
        (asserts! (>= stacks-block-height (get due-date payment)) ERR_INVALID_MILESTONE)
        (asserts! (is-eq (get status payment) "pending") ERR_PAYMENT_RELEASED)
        (asserts! (not (get dispute-active escrow)) ERR_DISPUTE_ACTIVE)
        (try! (release-payment-internal payment-id))
        (ok true)))

(define-public (file-escrow-dispute (escrow-id uint) (reason (string-ascii 200)) (requested-amount uint))
    (let ((escrow (unwrap! (map-get? escrow-accounts escrow-id) ERR_ESCROW_NOT_FOUND))
          (caller tx-sender))
        (asserts! (or (is-eq caller (get buyer escrow)) (is-eq caller (get seller escrow))) ERR_NOT_AUTHORIZED)
        (asserts! (<= requested-amount (get locked-amount escrow)) ERR_INSUFFICIENT_ESCROW)
        (asserts! (< stacks-block-height (get dispute-deadline escrow)) ERR_CLAIM_EXPIRED)
        (asserts! (not (get dispute-active escrow)) ERR_DISPUTE_ACTIVE)
        (map-set escrow-disputes escrow-id {
            escrow-id: escrow-id,
            complainant: caller,
            reason: reason,
            requested-amount: requested-amount,
            status: "open",
            created-at: stacks-block-height,
            resolved-at: none,
            resolution: none
        })
        (map-set escrow-accounts escrow-id
            (merge escrow { dispute-active: true }))
        (ok true)))

(define-public (resolve-escrow-dispute (escrow-id uint) (approved bool) (resolution (string-ascii 100)))
    (let ((dispute (unwrap! (map-get? escrow-disputes escrow-id) ERR_ESCROW_NOT_FOUND))
          (escrow (unwrap! (map-get? escrow-accounts escrow-id) ERR_ESCROW_NOT_FOUND)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (asserts! (is-eq (get status dispute) "open") ERR_INVALID_STATUS)
        (if approved
            (begin
                (try! (as-contract (stx-transfer? (get requested-amount dispute) tx-sender (get complainant dispute))))
                (map-set escrow-accounts escrow-id
                    (merge escrow {
                        locked-amount: (- (get locked-amount escrow) (get requested-amount dispute)),
                        released-amount: (+ (get released-amount escrow) (get requested-amount dispute)),
                        dispute-active: false
                    })))
            (map-set escrow-accounts escrow-id
                (merge escrow { dispute-active: false })))
        (map-set escrow-disputes escrow-id
            (merge dispute {
                status: (if approved "resolved" "rejected"),
                resolved-at: (some stacks-block-height),
                resolution: (some resolution)
            }))
        (ok approved)))

(define-public (register-arbitrator (specializations (list 5 (string-ascii 30))))
    (let ((arbitrator-id (var-get next-arbitrator-id))
          (caller tx-sender)
          (min-stake (var-get min-arbitrator-stake)))
        (asserts! (is-some (map-get? members caller)) ERR_NOT_MEMBER)
        (asserts! (is-none (map-get? arbitrators caller)) ERR_ARBITRATOR_EXISTS)
        (asserts! (> (len specializations) u0) ERR_INVALID_AMOUNT)
        (try! (stx-transfer? min-stake caller (as-contract tx-sender)))
        (map-set arbitrators caller {
            id: arbitrator-id,
            staked-amount: min-stake,
            reputation-score: u100,
            total-cases: u0,
            successful-cases: u0,
            joined-at: stacks-block-height,
            is-active: true,
            specializations: specializations
        })
        (var-set next-arbitrator-id (+ arbitrator-id u1))
        (ok arbitrator-id)))

(define-public (stake-additional-funds (amount uint))
    (let ((arbitrator (unwrap! (map-get? arbitrators tx-sender) ERR_NOT_ARBITRATOR)))
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (map-set arbitrators tx-sender
            (merge arbitrator {
                staked-amount: (+ (get staked-amount arbitrator) amount)
            }))
        (ok true)))

(define-public (create-arbitration-case (dispute-type (string-ascii 20)) (disputed-amount uint) (defendant principal) (description (string-ascii 300)) (evidence-hash (string-ascii 64)))
    (let ((arbitration-id (var-get next-arbitration-id))
          (caller tx-sender)
          (fee (var-get arbitration-fee)))
        (asserts! (is-some (map-get? members caller)) ERR_NOT_MEMBER)
        (asserts! (is-some (map-get? members defendant)) ERR_NOT_MEMBER)
        (asserts! (> disputed-amount u0) ERR_INVALID_AMOUNT)
        (asserts! (not (is-eq caller defendant)) ERR_NOT_AUTHORIZED)
        (try! (stx-transfer? fee caller (as-contract tx-sender)))
        (let ((selected-arbitrators (select-arbitrators-for-case dispute-type)))
            (map-set arbitration-cases arbitration-id {
                id: arbitration-id,
                dispute-type: dispute-type,
                disputed-amount: disputed-amount,
                complainant: caller,
                defendant: defendant,
                description: description,
                evidence-hash: evidence-hash,
                assigned-arbitrators: selected-arbitrators,
                votes: (list),
                status: "active",
                created-at: stacks-block-height,
                voting-deadline: (+ stacks-block-height u144),
                appeal-deadline: (+ stacks-block-height u288),
                final-decision: none,
                compensation-amount: u0,
                fee-paid: fee
            })
            (var-set next-arbitration-id (+ arbitration-id u1))
            (ok arbitration-id))))

(define-public (submit-arbitration-vote (arbitration-id uint) (vote (string-ascii 20)) (reasoning (string-ascii 200)))
    (let ((case-data (unwrap! (map-get? arbitration-cases arbitration-id) ERR_ARBITRATION_NOT_FOUND))
          (arbitrator (unwrap! (map-get? arbitrators tx-sender) ERR_NOT_ARBITRATOR))
          (caller tx-sender))
        (asserts! (is-eq (get status case-data) "active") ERR_ARBITRATION_COMPLETED)
        (asserts! (< stacks-block-height (get voting-deadline case-data)) ERR_CLAIM_EXPIRED)
        (asserts! (is-some (index-of (get assigned-arbitrators case-data) caller)) ERR_NOT_AUTHORIZED)
        (asserts! (or (is-eq vote "complainant") (is-eq vote "defendant") (is-eq vote "partial")) ERR_INVALID_VOTE)
        (asserts! (is-none (map-get? arbitrator-votes {arbitration-id: arbitration-id, arbitrator: caller})) ERR_ALREADY_EXISTS)
        (map-set arbitrator-votes {arbitration-id: arbitration-id, arbitrator: caller} {
            vote: vote,
            reasoning: reasoning,
            voted-at: stacks-block-height,
            stake-weight: (get staked-amount arbitrator)
        })
        (try! (check-voting-completion arbitration-id))
        (ok true)))

(define-public (finalize-arbitration (arbitration-id uint))
    (let ((case-data (unwrap! (map-get? arbitration-cases arbitration-id) ERR_ARBITRATION_NOT_FOUND)))
        (asserts! (is-eq (get status case-data) "voting-complete") ERR_INVALID_STATUS)
        (asserts! (>= stacks-block-height (get voting-deadline case-data)) ERR_CLAIM_EXPIRED)
        (let ((final-decision (calculate-final-decision arbitration-id))
              (compensation (calculate-compensation arbitration-id final-decision)))
            (map-set arbitration-cases arbitration-id
                (merge case-data {
                    status: "finalized",
                    final-decision: (some final-decision),
                    compensation-amount: compensation
                }))
            (try! (distribute-compensation arbitration-id final-decision compensation))
            (try! (update-arbitrator-reputations arbitration-id final-decision))
            (ok final-decision))))

(define-public (file-arbitration-appeal (arbitration-id uint) (appeal-reason (string-ascii 200)) (additional-evidence (string-ascii 64)))
    (let ((case-data (unwrap! (map-get? arbitration-cases arbitration-id) ERR_ARBITRATION_NOT_FOUND))
          (appeal-fee (* (var-get arbitration-fee) u2))
          (caller tx-sender))
        (asserts! (is-eq (get status case-data) "finalized") ERR_INVALID_STATUS)
        (asserts! (< stacks-block-height (get appeal-deadline case-data)) ERR_APPEAL_EXPIRED)
        (asserts! (or (is-eq caller (get complainant case-data)) (is-eq caller (get defendant case-data))) ERR_NOT_AUTHORIZED)
        (try! (stx-transfer? appeal-fee caller (as-contract tx-sender)))
        (let ((new-arbitrators (select-arbitrators-for-appeal arbitration-id)))
            (map-set arbitration-appeals arbitration-id {
                arbitration-id: arbitration-id,
                appellant: caller,
                appeal-reason: appeal-reason,
                additional-evidence: additional-evidence,
                appeal-fee: appeal-fee,
                status: "pending",
                created-at: stacks-block-height,
                new-arbitrators: new-arbitrators
            })
            (map-set arbitration-cases arbitration-id
                (merge case-data {
                    status: "under-appeal",
                    assigned-arbitrators: new-arbitrators,
                    voting-deadline: (+ stacks-block-height u144),
                    appeal-deadline: (+ stacks-block-height u288)
                }))
            (ok true))))

(define-private (select-arbitrators-for-case (dispute-type (string-ascii 20)))
    (list tx-sender tx-sender tx-sender))

(define-private (select-arbitrators-for-appeal (arbitration-id uint))
    (list tx-sender tx-sender tx-sender))

(define-private (check-voting-completion (arbitration-id uint))
    (let ((case-data (unwrap! (map-get? arbitration-cases arbitration-id) ERR_ARBITRATION_NOT_FOUND))
          (assigned-arbitrators (get assigned-arbitrators case-data)))
        (if (>= (count-votes arbitration-id) (len assigned-arbitrators))
            (begin
                (map-set arbitration-cases arbitration-id
                    (merge case-data { status: "voting-complete" }))
                (ok true))
            (ok false))))

(define-private (count-votes (arbitration-id uint))
    (fold count-arbitrator-vote (list tx-sender tx-sender tx-sender tx-sender tx-sender) u0))

(define-private (count-arbitrator-vote (arbitrator principal) (acc uint))
    (if (is-some (map-get? arbitrator-votes {arbitration-id: u1, arbitrator: arbitrator}))
        (+ acc u1)
        acc))

(define-private (calculate-final-decision (arbitration-id uint))
    "complainant")

(define-private (calculate-compensation (arbitration-id uint) (decision (string-ascii 20)))
    (match (map-get? arbitration-cases arbitration-id)
        case-data 
        (if (is-eq decision "complainant")
            (get disputed-amount case-data)
            (if (is-eq decision "partial")
                (/ (get disputed-amount case-data) u2)
                u0))
        u0))

(define-private (distribute-compensation (arbitration-id uint) (decision (string-ascii 20)) (amount uint))
    (let ((case-data (unwrap! (map-get? arbitration-cases arbitration-id) ERR_ARBITRATION_NOT_FOUND)))
        (if (> amount u0)
            (begin
                (try! (as-contract (stx-transfer? amount tx-sender 
                    (if (is-eq decision "complainant") 
                        (get complainant case-data) 
                        (get defendant case-data)))))
                (ok true))
            (ok true))))

(define-private (update-arbitrator-reputations (arbitration-id uint) (decision (string-ascii 20)))
    (let ((case-data (unwrap! (map-get? arbitration-cases arbitration-id) ERR_ARBITRATION_NOT_FOUND))
          (assigned-arbitrators (get assigned-arbitrators case-data)))
        (map update-single-arbitrator-reputation assigned-arbitrators)
        (ok true)))

(define-private (update-single-arbitrator-reputation (arbitrator principal))
    (match (map-get? arbitrators arbitrator)
        arbitrator-data 
        (map-set arbitrators arbitrator
            (merge arbitrator-data {
                total-cases: (+ (get total-cases arbitrator-data) u1),
                successful-cases: (+ (get successful-cases arbitrator-data) u1),
                reputation-score: (+ (get reputation-score arbitrator-data) u10)
            }))
        false))

(define-public (withdraw-arbitrator-stake (amount uint))
    (let ((arbitrator (unwrap! (map-get? arbitrators tx-sender) ERR_NOT_ARBITRATOR))
          (min-stake (var-get min-arbitrator-stake)))
        (asserts! (>= (- (get staked-amount arbitrator) amount) min-stake) ERR_INSUFFICIENT_STAKE)
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
        (map-set arbitrators tx-sender
            (merge arbitrator {
                staked-amount: (- (get staked-amount arbitrator) amount)
            }))
        (ok true)))

(define-public (close-escrow (escrow-id uint))
    (let ((escrow (unwrap! (map-get? escrow-accounts escrow-id) ERR_ESCROW_NOT_FOUND))
          (caller tx-sender))
        (asserts! (or (is-eq caller (get buyer escrow)) (is-eq caller (get seller escrow))) ERR_NOT_AUTHORIZED)
        (asserts! (is-eq (get locked-amount escrow) u0) ERR_ESCROW_LOCKED)
        (asserts! (not (get dispute-active escrow)) ERR_DISPUTE_ACTIVE)
        (map-set escrow-accounts escrow-id
            (merge escrow { status: "closed" }))
        (ok true)))

(define-private (release-payment-internal (payment-id uint))
    (let ((payment (unwrap! (map-get? payment-schedule payment-id) ERR_PAYMENT_NOT_FOUND))
          (escrow (unwrap! (map-get? escrow-accounts (get escrow-id payment)) ERR_ESCROW_NOT_FOUND)))
        (asserts! (>= (get locked-amount escrow) (get amount payment)) ERR_INSUFFICIENT_ESCROW)
        (try! (as-contract (stx-transfer? (get amount payment) tx-sender (get seller escrow))))
        (map-set payment-schedule payment-id
            (merge payment {
                status: "released",
                released-at: (some stacks-block-height)
            }))
        (map-set escrow-accounts (get escrow-id payment)
            (merge escrow {
                locked-amount: (- (get locked-amount escrow) (get amount payment)),
                released-amount: (+ (get released-amount escrow) (get amount payment))
            }))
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

(define-read-only (get-escrow-account (escrow-id uint))
    (map-get? escrow-accounts escrow-id))

(define-read-only (get-payment-milestone (payment-id uint))
    (map-get? payment-schedule payment-id))

(define-read-only (get-escrow-dispute (escrow-id uint))
    (map-get? escrow-disputes escrow-id))

(define-read-only (get-escrow-stats (escrow-id uint))
    (match (map-get? escrow-accounts escrow-id)
        escrow-data (some {
            total-amount: (get total-amount escrow-data),
            locked-amount: (get locked-amount escrow-data),
            released-amount: (get released-amount escrow-data),
            status: (get status escrow-data),
            dispute-active: (get dispute-active escrow-data)
        })
        none))

(define-read-only (get-contract-stats)
    {
        total-members: (var-get total-members),
        insurance-pool: (var-get insurance-pool),
        next-shipment-id: (var-get next-shipment-id),
        next-member-id: (var-get next-member-id),
        next-escrow-id: (var-get next-escrow-id),
        next-payment-id: (var-get next-payment-id)
    })

(define-read-only (get-arbitrator (arbitrator principal))
    (map-get? arbitrators arbitrator))

(define-read-only (get-arbitration-case (arbitration-id uint))
    (map-get? arbitration-cases arbitration-id))

(define-read-only (get-arbitrator-vote (arbitration-id uint) (arbitrator principal))
    (map-get? arbitrator-votes {arbitration-id: arbitration-id, arbitrator: arbitrator}))

(define-read-only (get-arbitration-appeal (arbitration-id uint))
    (map-get? arbitration-appeals arbitration-id))

(define-read-only (get-arbitration-stats)
    {
        next-arbitration-id: (var-get next-arbitration-id),
        next-arbitrator-id: (var-get next-arbitrator-id),
        min-arbitrator-stake: (var-get min-arbitrator-stake),
        arbitration-fee: (var-get arbitration-fee)
    })

