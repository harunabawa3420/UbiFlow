(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-REGISTERED (err u101))
(define-constant ERR-NOT-REGISTERED (err u102))
(define-constant ERR-COOLDOWN-ACTIVE (err u103))
(define-constant ERR-INSUFFICIENT-FUNDS (err u104))
(define-constant ERR-INVALID-AMOUNT (err u105))
(define-constant ERR-TRANSACTION-NOT-FOUND (err u106))
(define-constant ERR-INVALID-PERIOD (err u107))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u108))

(define-constant GRANT-AMOUNT u1000)
(define-constant COOLDOWN-BLOCKS u144)
(define-constant ADMIN-ROLE u1)
(define-constant VALIDATOR-ROLE u2)
(define-constant TRANSACTION-CLAIM u1)
(define-constant TRANSACTION-FUNDING u2)
(define-constant TRANSACTION-REGISTRATION u3)
(define-constant TRANSACTION-DEACTIVATION u4)

(define-data-var contract-owner principal tx-sender)
(define-data-var treasury-balance uint u0)
(define-data-var total-distributed uint u0)
(define-data-var beneficiary-count uint u0)
(define-data-var transaction-counter uint u0)
(define-data-var analytics-period-start uint u0)
(define-data-var period-claim-count uint u0)
(define-data-var period-funding-amount uint u0)
(define-data-var period-new-beneficiaries uint u0)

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

(define-map TransactionHistory
  uint
  {
    transaction-type: uint,
    principal-involved: principal,
    amount: uint,
    block-height: uint,
    timestamp: uint
  }
)

(define-map DailyAnalytics
  uint
  {
    date-key: uint,
    claims-count: uint,
    total-claimed: uint,
    funding-received: uint,
    active-beneficiaries: uint,
    new-registrations: uint
  }
)

(define-map BeneficiaryAnalytics
  principal
  {
    total-transactions: uint,
    average-claim-interval: uint,
    first-claim-block: uint,
    last-activity-block: uint,
    claim-frequency-score: uint
  }
)

(define-map SystemMetrics
  uint
  {
    period-start: uint,
    period-end: uint,
    total-claims: uint,
    total-funding: uint,
    average-claim-amount: uint,
    beneficiary-growth-rate: uint,
    treasury-utilization-rate: uint
  }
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
    (var-set period-new-beneficiaries (+ (var-get period-new-beneficiaries) u1))
    (unwrap-panic (record-transaction TRANSACTION-REGISTRATION beneficiary u0))
    (unwrap-panic (update-beneficiary-analytics beneficiary))
    (ok true)))

(define-public (deactivate-beneficiary (beneficiary principal))
  (begin
    (asserts! (is-authorized-validator tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? Beneficiaries beneficiary)) ERR-NOT-REGISTERED)
    (map-set Beneficiaries
      beneficiary
      (merge (unwrap-panic (map-get? Beneficiaries beneficiary))
        {status: false}))
    (unwrap-panic (record-transaction TRANSACTION-DEACTIVATION beneficiary u0))
    (unwrap-panic (update-beneficiary-analytics beneficiary))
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
    (var-set period-claim-count (+ (var-get period-claim-count) u1))
    (unwrap-panic (record-transaction TRANSACTION-CLAIM tx-sender GRANT-AMOUNT))
    (unwrap-panic (update-beneficiary-analytics tx-sender))
    (unwrap-panic (update-daily-analytics))
    (as-contract
      (stx-transfer? GRANT-AMOUNT (as-contract tx-sender) tx-sender))
  ))

(define-public (fund-treasury (amount uint))
  (begin
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set treasury-balance (+ (var-get treasury-balance) amount))
    (var-set period-funding-amount (+ (var-get period-funding-amount) amount))
    (unwrap-panic (record-transaction TRANSACTION-FUNDING tx-sender amount))
    (unwrap-panic (update-daily-analytics))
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

(define-private (record-transaction (tx-type uint) (principal-involved principal) (amount uint))
  (let (
    (tx-id (+ (var-get transaction-counter) u1))
    (current-block stacks-block-height)
    )
    (map-set TransactionHistory
      tx-id
      {
        transaction-type: tx-type,
        principal-involved: principal-involved,
        amount: amount,
        block-height: current-block,
        timestamp: current-block
      })
    (var-set transaction-counter tx-id)
    (ok tx-id)))

(define-private (update-beneficiary-analytics (beneficiary principal))
  (let (
    (beneficiary-data (unwrap-panic (map-get? Beneficiaries beneficiary)))
    (current-analytics (default-to 
      {
        total-transactions: u0,
        average-claim-interval: u0,
        first-claim-block: u0,
        last-activity-block: u0,
        claim-frequency-score: u0
      } 
      (map-get? BeneficiaryAnalytics beneficiary)))
    (current-block stacks-block-height)
    (new-total-transactions (+ (get total-transactions current-analytics) u1))
    (first-claim (if (is-eq (get first-claim-block current-analytics) u0) 
                   current-block 
                   (get first-claim-block current-analytics)))
    (interval (if (> (get last-activity-block current-analytics) u0)
                (- current-block (get last-activity-block current-analytics))
                u0))
    (new-average-interval (if (> new-total-transactions u1)
                           (/ (+ (* (get average-claim-interval current-analytics) 
                                   (- new-total-transactions u1)) interval) 
                              new-total-transactions)
                           u0))
    (frequency-score (if (> current-block first-claim)
                       (/ (* new-total-transactions u1000) (- current-block first-claim))
                       u0))
    )
    (map-set BeneficiaryAnalytics
      beneficiary
      {
        total-transactions: new-total-transactions,
        average-claim-interval: new-average-interval,
        first-claim-block: first-claim,
        last-activity-block: current-block,
        claim-frequency-score: frequency-score
      })
    (ok true)))

(define-private (update-daily-analytics)
  (let (
    (current-block stacks-block-height)
    (date-key (/ current-block u144))
    (existing-analytics (default-to
      {
        date-key: date-key,
        claims-count: u0,
        total-claimed: u0,
        funding-received: u0,
        active-beneficiaries: u0,
        new-registrations: u0
      }
      (map-get? DailyAnalytics date-key)))
    )
    (map-set DailyAnalytics
      date-key
      (merge existing-analytics {
        claims-count: (+ (get claims-count existing-analytics) u1),
        total-claimed: (+ (get total-claimed existing-analytics) GRANT-AMOUNT),
        active-beneficiaries: (var-get beneficiary-count)
      }))
    (ok true)))

(define-public (initialize-analytics-period)
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (var-set analytics-period-start stacks-block-height)
    (var-set period-claim-count u0)
    (var-set period-funding-amount u0)
    (var-set period-new-beneficiaries u0)
    (ok true)))

(define-public (generate-system-metrics (period-id uint))
  (let (
    (period-start (var-get analytics-period-start))
    (period-end stacks-block-height)
    (total-claims (var-get period-claim-count))
    (total-funding (var-get period-funding-amount))
    (average-claim (if (> total-claims u0) (/ (var-get total-distributed) total-claims) u0))
    (beneficiary-growth (var-get period-new-beneficiaries))
    (treasury-utilization (if (> total-funding u0) 
                            (/ (* (var-get total-distributed) u100) total-funding) 
                            u0))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (map-set SystemMetrics
      period-id
      {
        period-start: period-start,
        period-end: period-end,
        total-claims: total-claims,
        total-funding: total-funding,
        average-claim-amount: average-claim,
        beneficiary-growth-rate: beneficiary-growth,
        treasury-utilization-rate: treasury-utilization
      })
    (ok true)))

(define-read-only (get-transaction-history (tx-id uint))
  (map-get? TransactionHistory tx-id))

(define-read-only (get-beneficiary-analytics (beneficiary principal))
  (map-get? BeneficiaryAnalytics beneficiary))

(define-read-only (get-daily-analytics (date-key uint))
  (map-get? DailyAnalytics date-key))

(define-read-only (get-system-metrics (period-id uint))
  (map-get? SystemMetrics period-id))

(define-read-only (get-transaction-count)
  (ok (var-get transaction-counter)))

(define-read-only (get-current-period-stats)
  (ok {
    period-start: (var-get analytics-period-start),
    claim-count: (var-get period-claim-count),
    funding-amount: (var-get period-funding-amount),
    new-beneficiaries: (var-get period-new-beneficiaries)
  }))

(define-read-only (get-beneficiary-performance (beneficiary principal))
  (match (map-get? BeneficiaryAnalytics beneficiary)
    analytics (ok {
      efficiency-score: (get claim-frequency-score analytics),
      participation-rate: (if (> (get total-transactions analytics) u0) u100 u0),
      avg-claim-interval: (get average-claim-interval analytics),
      last-activity: (get last-activity-block analytics)
    })
    ERR-NOT-REGISTERED))

(define-read-only (search-transactions-by-principal (principal-target principal) (limit uint))
  (let (
    (total-txs (var-get transaction-counter))
    )
    (if (> total-txs u0)
      (ok (get results (filter-transactions-by-principal principal-target limit total-txs)))
      (ok (list)))))

(define-private (filter-transactions-by-principal (principal-target principal) (limit uint) (max-tx uint))
  (let (
    (search-limit (if (> limit u10) u10 limit))
    )
    (fold check-transaction-principal 
          (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10)
          {principal-target: principal-target, results: (list), max-tx: max-tx, found: u0, limit: search-limit})))

(define-private (check-transaction-principal (counter uint) (context {principal-target: principal, results: (list 10 uint), max-tx: uint, found: uint, limit: uint}))
  (let (
    (current-tx-id (- (get max-tx context) (- counter u1)))
    (target-principal (get principal-target context))
    (current-results (get results context))
    (found-count (get found context))
    (search-limit (get limit context))
    (tx-data (map-get? TransactionHistory current-tx-id))
    )
    (if (and (< found-count search-limit) 
             (> current-tx-id u0)
             (is-some tx-data) 
             (is-eq (get principal-involved (unwrap-panic tx-data)) target-principal))
      {
        principal-target: target-principal, 
        results: (unwrap-panic (as-max-len? (append current-results current-tx-id) u10)), 
        max-tx: (get max-tx context), 
        found: (+ found-count u1),
        limit: search-limit
      }
      context)))

(define-read-only (get-analytics-summary)
  (ok {
    total-transactions: (var-get transaction-counter),
    total-beneficiaries: (var-get beneficiary-count),
    total-distributed: (var-get total-distributed),
    treasury-balance: (var-get treasury-balance),
    current-period-claims: (var-get period-claim-count),
    current-period-funding: (var-get period-funding-amount)
  }))