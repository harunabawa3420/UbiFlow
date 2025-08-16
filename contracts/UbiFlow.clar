(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-REGISTERED (err u101))
(define-constant ERR-NOT-REGISTERED (err u102))
(define-constant ERR-COOLDOWN-ACTIVE (err u103))
(define-constant ERR-INSUFFICIENT-FUNDS (err u104))
(define-constant ERR-INVALID-AMOUNT (err u105))
(define-constant ERR-TRANSACTION-NOT-FOUND (err u106))
(define-constant ERR-INVALID-PERIOD (err u107))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u108))
(define-constant ERR-POOL-NOT-FOUND (err u109))
(define-constant ERR-POOL-INACTIVE (err u110))
(define-constant ERR-POOL-INSUFFICIENT-FUNDS (err u111))
(define-constant ERR-BENEFICIARY-NOT-ELIGIBLE (err u112))
(define-constant ERR-POOL-ALREADY-EXISTS (err u113))

(define-constant GRANT-AMOUNT u1000)
(define-constant COOLDOWN-BLOCKS u144)
(define-constant ADMIN-ROLE u1)
(define-constant VALIDATOR-ROLE u2)
(define-constant TRANSACTION-CLAIM u1)
(define-constant TRANSACTION-FUNDING u2)
(define-constant TRANSACTION-REGISTRATION u3)
(define-constant TRANSACTION-DEACTIVATION u4)
(define-constant TRANSACTION-POOL-CLAIM u5)
(define-constant TRANSACTION-POOL-FUNDING u6)

(define-constant POOL-STATUS-ACTIVE u1)
(define-constant POOL-STATUS-INACTIVE u2)
(define-constant POOL-STATUS-SUSPENDED u3)

(define-constant POOL-TYPE-STANDARD u1)
(define-constant POOL-TYPE-EMERGENCY u2)
(define-constant POOL-TYPE-PREMIUM u3)

(define-data-var contract-owner principal tx-sender)
(define-data-var pool-counter uint u0)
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

(define-map RewardPools
  uint
  {
    pool-name: (string-ascii 64),
    pool-type: uint,
    grant-amount: uint,
    cooldown-blocks: uint,
    balance: uint,
    status: uint,
    total-distributed: uint,
    beneficiary-count: uint,
    created-at: uint,
    eligibility-criteria: uint,
    min-transactions: uint,
    min-claim-interval: uint
  }
)

(define-map PoolBeneficiaries
  {pool-id: uint, beneficiary: principal}
  {
    enrolled: bool,
    last-claim: uint,
    total-claimed: uint,
    eligibility-score: uint,
    enrollment-date: uint
  }
)

(define-map PoolAnalytics
  uint
  {
    total-claims: uint,
    total-funding: uint,
    average-claim-amount: uint,
    active-beneficiaries: uint,
    last-updated: uint,
    utilization-rate: uint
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

(define-public (create-reward-pool (pool-name (string-ascii 64)) (pool-type uint) (grant-amount uint) (cooldown-blocks uint) (eligibility-criteria uint) (min-transactions uint) (min-claim-interval uint))
  (let (
    (pool-id (+ (var-get pool-counter) u1))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (> grant-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (> cooldown-blocks u0) ERR-INVALID-PERIOD)
    (asserts! (is-none (map-get? RewardPools pool-id)) ERR-POOL-ALREADY-EXISTS)
    (map-set RewardPools
      pool-id
      {
        pool-name: pool-name,
        pool-type: pool-type,
        grant-amount: grant-amount,
        cooldown-blocks: cooldown-blocks,
        balance: u0,
        status: POOL-STATUS-ACTIVE,
        total-distributed: u0,
        beneficiary-count: u0,
        created-at: stacks-block-height,
        eligibility-criteria: eligibility-criteria,
        min-transactions: min-transactions,
        min-claim-interval: min-claim-interval
      })
    (map-set PoolAnalytics
      pool-id
      {
        total-claims: u0,
        total-funding: u0,
        average-claim-amount: u0,
        active-beneficiaries: u0,
        last-updated: stacks-block-height,
        utilization-rate: u0
      })
    (var-set pool-counter pool-id)
    (ok pool-id)))

(define-public (fund-reward-pool (pool-id uint) (amount uint))
  (let (
    (pool-data (unwrap! (map-get? RewardPools pool-id) ERR-POOL-NOT-FOUND))
    )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (is-eq (get status pool-data) POOL-STATUS-ACTIVE) ERR-POOL-INACTIVE)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set RewardPools
      pool-id
      (merge pool-data {
        balance: (+ (get balance pool-data) amount)
      }))
    (unwrap-panic (update-pool-analytics pool-id amount u0 u0))
    (unwrap-panic (record-transaction TRANSACTION-POOL-FUNDING tx-sender amount))
    (ok true)))

(define-public (enroll-beneficiary-in-pool (pool-id uint) (beneficiary principal))
  (let (
    (pool-data (unwrap! (map-get? RewardPools pool-id) ERR-POOL-NOT-FOUND))
    (beneficiary-data (unwrap! (map-get? Beneficiaries beneficiary) ERR-NOT-REGISTERED))
    (analytics (default-to 
      {
        total-transactions: u0,
        average-claim-interval: u0,
        first-claim-block: u0,
        last-activity-block: u0,
        claim-frequency-score: u0
      } 
      (map-get? BeneficiaryAnalytics beneficiary)))
    (eligibility-score (calculate-eligibility-score analytics pool-data))
    )
    (asserts! (is-authorized-validator tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status pool-data) POOL-STATUS-ACTIVE) ERR-POOL-INACTIVE)
    (asserts! (get status beneficiary-data) ERR-NOT-AUTHORIZED)
    (asserts! (>= eligibility-score (get eligibility-criteria pool-data)) ERR-BENEFICIARY-NOT-ELIGIBLE)
    (asserts! (is-none (map-get? PoolBeneficiaries {pool-id: pool-id, beneficiary: beneficiary})) ERR-ALREADY-REGISTERED)
    (map-set PoolBeneficiaries
      {pool-id: pool-id, beneficiary: beneficiary}
      {
        enrolled: true,
        last-claim: u0,
        total-claimed: u0,
        eligibility-score: eligibility-score,
        enrollment-date: stacks-block-height
      })
    (map-set RewardPools
      pool-id
      (merge pool-data {
        beneficiary-count: (+ (get beneficiary-count pool-data) u1)
      }))
    (unwrap-panic (update-pool-analytics pool-id u0 u0 u1))
    (ok true)))

(define-public (claim-from-pool (pool-id uint))
  (let (
    (pool-data (unwrap! (map-get? RewardPools pool-id) ERR-POOL-NOT-FOUND))
    (beneficiary-pool-data (unwrap! (map-get? PoolBeneficiaries {pool-id: pool-id, beneficiary: tx-sender}) ERR-BENEFICIARY-NOT-ELIGIBLE))
    (current-block stacks-block-height)
    (grant-amount (get grant-amount pool-data))
    )
    (asserts! (get enrolled beneficiary-pool-data) ERR-BENEFICIARY-NOT-ELIGIBLE)
    (asserts! (is-eq (get status pool-data) POOL-STATUS-ACTIVE) ERR-POOL-INACTIVE)
    (asserts! (>= current-block (+ (get last-claim beneficiary-pool-data) (get cooldown-blocks pool-data))) ERR-COOLDOWN-ACTIVE)
    (asserts! (>= (get balance pool-data) grant-amount) ERR-POOL-INSUFFICIENT-FUNDS)
    (map-set PoolBeneficiaries
      {pool-id: pool-id, beneficiary: tx-sender}
      (merge beneficiary-pool-data {
        last-claim: current-block,
        total-claimed: (+ (get total-claimed beneficiary-pool-data) grant-amount)
      }))
    (map-set RewardPools
      pool-id
      (merge pool-data {
        balance: (- (get balance pool-data) grant-amount),
        total-distributed: (+ (get total-distributed pool-data) grant-amount)
      }))
    (unwrap-panic (update-pool-analytics pool-id u0 grant-amount u0))
    (unwrap-panic (record-transaction TRANSACTION-POOL-CLAIM tx-sender grant-amount))
    (as-contract
      (stx-transfer? grant-amount (as-contract tx-sender) tx-sender))))

(define-public (toggle-pool-status (pool-id uint) (new-status uint))
  (let (
    (pool-data (unwrap! (map-get? RewardPools pool-id) ERR-POOL-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (map-set RewardPools
      pool-id
      (merge pool-data {
        status: new-status
      }))
    (ok true)))

(define-private (calculate-eligibility-score (analytics {total-transactions: uint, average-claim-interval: uint, first-claim-block: uint, last-activity-block: uint, claim-frequency-score: uint}) (pool-data {pool-name: (string-ascii 64), pool-type: uint, grant-amount: uint, cooldown-blocks: uint, balance: uint, status: uint, total-distributed: uint, beneficiary-count: uint, created-at: uint, eligibility-criteria: uint, min-transactions: uint, min-claim-interval: uint}))
  (let (
    (transaction-score (if (>= (get total-transactions analytics) (get min-transactions pool-data)) u50 u0))
    (interval-score (if (>= (get average-claim-interval analytics) (get min-claim-interval pool-data)) u30 u0))
    (frequency-score (if (> (get claim-frequency-score analytics) u0) u20 u0))
    )
    (+ transaction-score interval-score frequency-score)))

(define-private (update-pool-analytics (pool-id uint) (funding-amount uint) (claim-amount uint) (beneficiary-change uint))
  (let (
    (current-analytics (default-to
      {
        total-claims: u0,
        total-funding: u0,
        average-claim-amount: u0,
        active-beneficiaries: u0,
        last-updated: u0,
        utilization-rate: u0
      }
      (map-get? PoolAnalytics pool-id)))
    (pool-data (unwrap-panic (map-get? RewardPools pool-id)))
    (new-total-claims (if (> claim-amount u0) (+ (get total-claims current-analytics) u1) (get total-claims current-analytics)))
    (new-total-funding (+ (get total-funding current-analytics) funding-amount))
    (new-average (if (> new-total-claims u0) (/ (+ (get total-distributed pool-data) claim-amount) new-total-claims) u0))
    (new-utilization (if (> (get balance pool-data) u0) (/ (* (get total-distributed pool-data) u100) (+ (get balance pool-data) (get total-distributed pool-data))) u0))
    )
    (map-set PoolAnalytics
      pool-id
      {
        total-claims: new-total-claims,
        total-funding: new-total-funding,
        average-claim-amount: new-average,
        active-beneficiaries: (+ (get active-beneficiaries current-analytics) beneficiary-change),
        last-updated: stacks-block-height,
        utilization-rate: new-utilization
      })
    (ok true)))

(define-read-only (get-reward-pool (pool-id uint))
  (map-get? RewardPools pool-id))

(define-read-only (get-pool-beneficiary-info (pool-id uint) (beneficiary principal))
  (map-get? PoolBeneficiaries {pool-id: pool-id, beneficiary: beneficiary}))

(define-read-only (get-pool-analytics (pool-id uint))
  (map-get? PoolAnalytics pool-id))

(define-read-only (can-claim-from-pool (pool-id uint) (beneficiary principal))
  (match (map-get? RewardPools pool-id)
    pool-data (match (map-get? PoolBeneficiaries {pool-id: pool-id, beneficiary: beneficiary})
      beneficiary-data (ok (and
        (get enrolled beneficiary-data)
        (is-eq (get status pool-data) POOL-STATUS-ACTIVE)
        (>= stacks-block-height (+ (get last-claim beneficiary-data) (get cooldown-blocks pool-data)))
        (>= (get balance pool-data) (get grant-amount pool-data))))
      ERR-BENEFICIARY-NOT-ELIGIBLE)
    ERR-POOL-NOT-FOUND))

(define-read-only (get-pool-count)
  (ok (var-get pool-counter)))

(define-read-only (get-pools-summary)
  (ok {
    total-pools: (var-get pool-counter),
    active-pools: (get-active-pools-count),
    total-pool-funds: (get-total-pool-funds)
  }))

(define-read-only (get-active-pools-count)
  (let (
    (pool-count (var-get pool-counter))
    )
    (if (> pool-count u0)
      (fold count-active-pools (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10) u0)
      u0)))

(define-private (count-active-pools (pool-id uint) (acc uint))
  (let (
    (pool-data (map-get? RewardPools pool-id))
    )
    (if (and (is-some pool-data) (is-eq (get status (unwrap-panic pool-data)) POOL-STATUS-ACTIVE))
      (+ acc u1)
      acc)))

(define-read-only (get-total-pool-funds)
  (let (
    (pool-count (var-get pool-counter))
    )
    (if (> pool-count u0)
      (fold sum-pool-balances (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10) u0)
      u0)))

(define-private (sum-pool-balances (pool-id uint) (acc uint))
  (let (
    (pool-data (map-get? RewardPools pool-id))
    )
    (if (is-some pool-data)
      (+ acc (get balance (unwrap-panic pool-data)))
      acc)))





