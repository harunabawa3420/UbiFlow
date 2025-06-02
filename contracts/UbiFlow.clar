(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-REGISTERED (err u101))
(define-constant ERR-NOT-REGISTERED (err u102))
(define-constant ERR-COOLDOWN-ACTIVE (err u103))
(define-constant ERR-INSUFFICIENT-FUNDS (err u104))
(define-constant ERR-INVALID-AMOUNT (err u105))

(define-constant GRANT-AMOUNT u1000)
(define-constant COOLDOWN-BLOCKS u144)
(define-constant ADMIN-ROLE u1)
(define-constant VALIDATOR-ROLE u2)

(define-data-var contract-owner principal tx-sender)
(define-data-var treasury-balance uint u0)
(define-data-var total-distributed uint u0)
(define-data-var beneficiary-count uint u0)

(define-map Beneficiaries
  principal
  {
    registered: bool,
    last-claim: uint,
    total-claimed: uint,
    status: bool
  }
)

(define-map Roles
  {role: uint, account: principal}
  bool
)

(define-public (initialize)
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (ok true)))

(define-public (set-role (role uint) (account principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (ok (map-set Roles {role: role, account: account} true))))

(define-public (register-beneficiary (beneficiary principal))
  (begin
    (asserts! (is-authorized-validator tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-none (map-get? Beneficiaries beneficiary)) ERR-ALREADY-REGISTERED)
    (map-set Beneficiaries
      beneficiary
      {
        registered: true,
        last-claim: u0,
        total-claimed: u0,
        status: true
      })
    (var-set beneficiary-count (+ (var-get beneficiary-count) u1))
    (ok true)))

(define-public (deactivate-beneficiary (beneficiary principal))
  (begin
    (asserts! (is-authorized-validator tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? Beneficiaries beneficiary)) ERR-NOT-REGISTERED)
    (map-set Beneficiaries
      beneficiary
      (merge (unwrap-panic (map-get? Beneficiaries beneficiary))
        {status: false}))
    (ok true)))

(define-public (claim-grant)
  (let (
    (beneficiary-data (unwrap! (map-get? Beneficiaries tx-sender) ERR-NOT-REGISTERED))
    (current-block stacks-block-height)
    )
    (asserts! (get status beneficiary-data) ERR-NOT-AUTHORIZED)
    (asserts! (>= current-block (+ (get last-claim beneficiary-data) COOLDOWN-BLOCKS)) ERR-COOLDOWN-ACTIVE)
    (asserts! (>= (var-get treasury-balance) GRANT-AMOUNT) ERR-INSUFFICIENT-FUNDS)
    (map-set Beneficiaries
      tx-sender
      (merge beneficiary-data {
        last-claim: current-block,
        total-claimed: (+ (get total-claimed beneficiary-data) GRANT-AMOUNT)
      }))
    (var-set treasury-balance (- (var-get treasury-balance) GRANT-AMOUNT))
    (var-set total-distributed (+ (var-get total-distributed) GRANT-AMOUNT))
    (as-contract
      (stx-transfer? GRANT-AMOUNT (as-contract tx-sender) tx-sender))
  ))

(define-public (fund-treasury (amount uint))
  (begin
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set treasury-balance (+ (var-get treasury-balance) amount))
    (ok true)))

(define-read-only (get-beneficiary-info (beneficiary principal))
  (map-get? Beneficiaries beneficiary))

(define-read-only (get-treasury-balance)
  (ok (var-get treasury-balance)))

(define-read-only (get-total-distributed)
  (ok (var-get total-distributed)))

(define-read-only (get-beneficiary-count)
  (ok (var-get beneficiary-count)))

(define-read-only (is-authorized-validator (account principal))
  (default-to
    false
    (map-get? Roles {role: VALIDATOR-ROLE, account: account})))

(define-read-only (can-claim (beneficiary principal))
  (match (map-get? Beneficiaries beneficiary)
    beneficiary-data (ok (and
      (get status beneficiary-data)
      (>= stacks-block-height (+ (get last-claim beneficiary-data) COOLDOWN-BLOCKS))))
    ERR-NOT-REGISTERED))