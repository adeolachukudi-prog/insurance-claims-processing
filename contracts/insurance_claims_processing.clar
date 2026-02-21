;; title: insurance_claims_processing
;; version: 1.0.0
;; summary: Smart contract for Insurance Claims Processing

(define-constant contract-owner tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-STATUS (err u400))
(define-constant ERR-CLAIM-EXISTS (err u409))
(define-constant ERR-INSUFFICIENT-BALANCE (err u402))
(define-constant ERR-INVALID-AMOUNT (err u403))

(define-data-var next-claim-id uint u0)
(define-data-var total-claims-processed uint u0)
(define-data-var total-claims-paid uint u0)
(define-data-var contract-balance uint u0)

(define-map claims
  { claim-id: uint }
  {
    claimant: principal,
    policy-number: (string-ascii 32),
    claim-amount: uint,
    status: (string-ascii 16),
    created-at: uint,
    updated-at: uint,
    description: (string-ascii 256),
    claim-hash: (buff 32)
  }
)

(define-map claim-approvals
  { claim-id: uint }
  {
    approver: principal,
    approval-status: (string-ascii 16),
    approval-notes: (string-ascii 256),
    approved-at: uint
  }
)

(define-map claimant-history
  { claimant: principal }
  {
    total-claims-filed: uint,
    total-amount-claimed: uint,
    total-amount-paid: uint,
    last-claim-id: uint
  }
)

(define-map policy-claims
  { policy-number: (string-ascii 32) }
  {
    total-claims: uint,
    active-claims: uint,
    total-paid: uint
  }
)

(define-read-only (get-claim (claim-id uint))
  (map-get? claims { claim-id: claim-id })
)

(define-read-only (get-claim-approval (claim-id uint))
  (map-get? claim-approvals { claim-id: claim-id })
)

(define-read-only (get-claimant-history (claimant principal))
  (map-get? claimant-history { claimant: claimant })
)

(define-read-only (get-policy-stats (policy-number (string-ascii 32)))
  (map-get? policy-claims { policy-number: policy-number })
)

(define-read-only (get-next-claim-id)
  (var-get next-claim-id)
)

(define-read-only (get-contract-stats)
  {
    total-claims-processed: (var-get total-claims-processed),
    total-claims-paid: (var-get total-claims-paid),
    contract-balance: (var-get contract-balance)
  }
)

(define-public (file-claim
  (policy-number (string-ascii 32))
  (claim-amount uint)
  (description (string-ascii 256))
  (claim-hash (buff 32))
)
  (let
    (
      (claim-id (var-get next-claim-id))
      (current-height burn-block-height)
    )
    (asserts! (> claim-amount u0) ERR-INVALID-AMOUNT)

    (map-set claims
      { claim-id: claim-id }
      {
        claimant: tx-sender,
        policy-number: policy-number,
        claim-amount: claim-amount,
        status: "PENDING",
        created-at: current-height,
        updated-at: current-height,
        description: description,
        claim-hash: claim-hash
      }
    )

    (map-set claimant-history
      { claimant: tx-sender }
      {
        total-claims-filed: (+ (default-to u0 (get total-claims-filed (map-get? claimant-history { claimant: tx-sender }))) u1),
        total-amount-claimed: (+ (default-to u0 (get total-amount-claimed (map-get? claimant-history { claimant: tx-sender }))) claim-amount),
        total-amount-paid: (default-to u0 (get total-amount-paid (map-get? claimant-history { claimant: tx-sender }))),
        last-claim-id: claim-id
      }
    )

    (map-set policy-claims
      { policy-number: policy-number }
      {
        total-claims: (+ (default-to u0 (get total-claims (map-get? policy-claims { policy-number: policy-number }))) u1),
        active-claims: (+ (default-to u0 (get active-claims (map-get? policy-claims { policy-number: policy-number }))) u1),
        total-paid: (default-to u0 (get total-paid (map-get? policy-claims { policy-number: policy-number })))
      }
    )

    (var-set next-claim-id (+ claim-id u1))
    (ok claim-id)
  )
)

(define-public (approve-claim
  (claim-id uint)
  (approval-status (string-ascii 16))
  (approval-notes (string-ascii 256))
)
  (let
    (
      (claim (unwrap! (map-get? claims { claim-id: claim-id }) ERR-NOT-FOUND))
      (current-height burn-block-height)
    )
    (asserts! (is-eq tx-sender contract-owner) ERR-UNAUTHORIZED)
    (asserts! (or (is-eq approval-status "APPROVED") (is-eq approval-status "REJECTED")) ERR-INVALID-STATUS)

    (map-set claim-approvals
      { claim-id: claim-id }
      {
        approver: tx-sender,
        approval-status: approval-status,
        approval-notes: approval-notes,
        approved-at: current-height
      }
    )

    (map-set claims
      { claim-id: claim-id }
      (merge claim { status: approval-status, updated-at: current-height })
    )

    (ok true)
  )
)

(define-public (process-payment
  (claim-id uint)
  (payment-amount uint)
)
  (let
    (
      (claim (unwrap! (map-get? claims { claim-id: claim-id }) ERR-NOT-FOUND))
      (approval (unwrap! (map-get? claim-approvals { claim-id: claim-id }) ERR-NOT-FOUND))
      (current-height burn-block-height)
      (current-balance (var-get contract-balance))
    )
    (asserts! (is-eq tx-sender contract-owner) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get approval-status approval) "APPROVED") ERR-INVALID-STATUS)
    (asserts! (is-eq (get status claim) "APPROVED") ERR-INVALID-STATUS)
    (asserts! (<= payment-amount current-balance) ERR-INSUFFICIENT-BALANCE)
    (asserts! (> payment-amount u0) ERR-INVALID-AMOUNT)

    (map-set claims
      { claim-id: claim-id }
      (merge claim { status: "PAID", updated-at: current-height })
    )

    (var-set contract-balance (- current-balance payment-amount))
    (var-set total-claims-paid (+ (var-get total-claims-paid) payment-amount))
    (var-set total-claims-processed (+ (var-get total-claims-processed) u1))

    (map-set claimant-history
      { claimant: (get claimant claim) }
      {
        total-claims-filed: (default-to u0 (get total-claims-filed (map-get? claimant-history { claimant: (get claimant claim) }))),
        total-amount-claimed: (default-to u0 (get total-amount-claimed (map-get? claimant-history { claimant: (get claimant claim) }))),
        total-amount-paid: (+ (default-to u0 (get total-amount-paid (map-get? claimant-history { claimant: (get claimant claim) }))) payment-amount),
        last-claim-id: (default-to u0 (get last-claim-id (map-get? claimant-history { claimant: (get claimant claim) })))
      }
    )

    (map-set policy-claims
      { policy-number: (get policy-number claim) }
      {
        total-claims: (default-to u0 (get total-claims (map-get? policy-claims { policy-number: (get policy-number claim) }))),
        active-claims: (- (default-to u0 (get active-claims (map-get? policy-claims { policy-number: (get policy-number claim) }))) u1),
        total-paid: (+ (default-to u0 (get total-paid (map-get? policy-claims { policy-number: (get policy-number claim) }))) payment-amount)
      }
    )

    (ok true)
  )
)

(define-public (deposit-funds (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) ERR-UNAUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (var-set contract-balance (+ (var-get contract-balance) amount))
    (ok true)
  )
)
