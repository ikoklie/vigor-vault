;; Vigor Vault - Decentralized Wellness Information Exchange
;; A blockchain-based ecosystem for secure wellness insights trading

;; Core data tracking mechanisms
(define-map participant-insight-holdings principal uint)
(define-map participant-token-holdings principal uint)
(define-map insights-listed-for-exchange {participant: principal} {quantity: uint, valuation: uint})

;; System configuration variables
(define-data-var insight-baseline-value uint u200)
(define-data-var participant-insight-ceiling uint u5000)
(define-data-var vault-transaction-fee uint u5)
(define-data-var surrender-compensation-rate uint u80)
(define-data-var system-capacity-threshold uint u100000)
(define-data-var current-insight-inventory uint u0)

;; Critical constants
(define-constant vault-administrator tx-sender)
(define-constant error-privileged-operation (err u100))
(define-constant error-insufficient-insights (err u101))
(define-constant error-invalid-valuation (err u102))
(define-constant error-invalid-quantity (err u103))
(define-constant error-invalid-rate (err u104))
(define-constant error-transfer-execution-failure (err u105))
(define-constant error-self-transaction-denied (err u106))
(define-constant error-threshold-exceeded (err u107))
(define-constant error-invalid-threshold (err u108))

;; Supplementary data structures
(define-map wellness-subscription-offerings {provider: principal} {cycle-price: uint, insights-per-cycle: uint, maximum-cycles: uint, status-active: bool})
(define-map active-wellness-subscriptions {subscriber: principal, provider: principal} {cycles-purchased: uint, cycles-remaining: uint, insights-per-cycle: uint})
(define-map reserved-subscription-insights principal uint)
(define-map exchange-ledger {acquirer: principal, provider: principal} {quantity: uint, timestamp: uint, valuation: uint})
(define-map insight-quality-concerns {provider: principal} {incidents: uint})
(define-map diurnal-exchange-frequency {cycle: uint} uint)
(define-map diurnal-exchange-volume {cycle: uint} uint)
(define-map participant-exchange-frequency principal uint)
(define-map ecosystem-performance-metrics {identifier: uint} {cumulative-exchanges: uint, cumulative-volume: uint, engaged-participants: uint})
(define-map sanctioned-facilitators principal bool)
(define-map insight-access-permissions {proprietor: principal, accessor: principal} {quantity: uint, termination: uint, invalidated: bool})
(define-map reserved-shared-insights {proprietor: principal, accessor: principal} uint)
(define-map permission-chronology {proprietor: principal, accessor: principal, timestamp: uint} {quantity: uint, duration: uint, granted-at: uint})
(define-map provider-credibility principal {evaluation-count: uint, evaluation-aggregate: uint, composite-score: uint})
(define-map exchange-evaluations {acquirer: principal, provider: principal, exchange-identifier: uint} {score: uint, timestamp: uint})
(define-map provider-classification principal uint)

;; Private utility functions

;; Calculate transaction fee for ecosystem sustainability
(define-private (derive-transaction-fee (quantity uint))
  (/ (* quantity (var-get vault-transaction-fee)) u100))

;; Calculate compensation for surrendered insights
(define-private (calculate-compensation-value (quantity uint))
  (/ (* quantity (var-get insight-baseline-value) (var-get surrender-compensation-rate)) u100))

;; Maintain accurate ecosystem insight inventory
(define-private (adjust-insight-inventory (delta int))
  (let (
    (present-inventory (var-get current-insight-inventory))
    (adjusted-inventory (if (< delta 0)
                     (if (>= present-inventory (to-uint (- 0 delta)))
                         (- present-inventory (to-uint (- 0 delta)))
                         u0)
                     (+ present-inventory (to-uint delta))))
  )
    (asserts! (<= adjusted-inventory (var-get system-capacity-threshold)) error-threshold-exceeded)
    (var-set current-insight-inventory adjusted-inventory)
    (ok true)))

;; Core ecosystem interactions

;; Introduce wellness insights to the exchange
(define-public (register-insights-for-exchange (quantity uint) (valuation uint))
  (let (
    (present-holdings (default-to u0 (map-get? participant-insight-holdings tx-sender)))
    (currently-listed (get quantity (default-to {quantity: u0, valuation: u0} (map-get? insights-listed-for-exchange {participant: tx-sender}))))
    (total-listed (+ quantity currently-listed))
  )
    (asserts! (> quantity u0) error-invalid-quantity)
    (asserts! (> valuation u0) error-invalid-valuation)
    (asserts! (>= present-holdings total-listed) error-insufficient-insights)
    (try! (adjust-insight-inventory (to-int quantity)))
    (map-set insights-listed-for-exchange {participant: tx-sender} {quantity: total-listed, valuation: valuation})
    (ok true)))

;; Withdraw wellness insights from exchange availability
(define-public (withdraw-insights-from-exchange (quantity uint))
  (let (
    (currently-listed (get quantity (default-to {quantity: u0, valuation: u0} (map-get? insights-listed-for-exchange {participant: tx-sender}))))
  )
    (asserts! (>= currently-listed quantity) error-insufficient-insights)
    (try! (adjust-insight-inventory (to-int (- quantity))))
    (map-set insights-listed-for-exchange {participant: tx-sender} 
             {quantity: (- currently-listed quantity), valuation: (get valuation (default-to {quantity: u0, valuation: u0} (map-get? insights-listed-for-exchange {participant: tx-sender})))})
    (ok true)))

;; Acquire wellness insights from another participant
(define-public (acquire-participant-insights (provider principal) (quantity uint))
  (let (
    (offering-details (default-to {quantity: u0, valuation: u0} (map-get? insights-listed-for-exchange {participant: provider})))
    (insight-acquisition-cost (* quantity (get valuation offering-details)))
    (ecosystem-fee (derive-transaction-fee insight-acquisition-cost))
    (total-expenditure (+ insight-acquisition-cost ecosystem-fee))
    (provider-holdings (default-to u0 (map-get? participant-insight-holdings provider)))
    (acquirer-balance (default-to u0 (map-get? participant-token-holdings tx-sender)))
    (provider-balance (default-to u0 (map-get? participant-token-holdings provider)))
    (administrator-balance (default-to u0 (map-get? participant-token-holdings vault-administrator)))
  )
    (asserts! (not (is-eq tx-sender provider)) error-self-transaction-denied)
    (asserts! (> quantity u0) error-invalid-quantity)
    (asserts! (>= (get quantity offering-details) quantity) error-insufficient-insights)
    (asserts! (>= provider-holdings quantity) error-insufficient-insights)
    (asserts! (>= acquirer-balance total-expenditure) error-insufficient-insights)

    ;; Adjust provider's insight inventory
    (map-set participant-insight-holdings provider (- provider-holdings quantity))
    (map-set insights-listed-for-exchange {participant: provider} 
             {quantity: (- (get quantity offering-details) quantity), valuation: (get valuation offering-details)})

    ;; Update token balances for all parties
    (map-set participant-token-holdings tx-sender (- acquirer-balance total-expenditure))
    (map-set participant-insight-holdings tx-sender (+ (default-to u0 (map-get? participant-insight-holdings tx-sender)) quantity))

    ;; Distribute tokens to provider and administrator
    (map-set participant-token-holdings provider (+ provider-balance insight-acquisition-cost))
    (map-set participant-token-holdings vault-administrator (+ administrator-balance ecosystem-fee))

    (ok true)))

;; Process insight surrender for compensation
(define-public (surrender-insights (quantity uint))
  (let (
    (participant-holdings (default-to u0 (map-get? participant-insight-holdings tx-sender)))
    (compensation-amount (calculate-compensation-value quantity))
    (vault-token-reserves (default-to u0 (map-get? participant-token-holdings vault-administrator)))
  )
    (asserts! (> quantity u0) error-invalid-quantity)
    (asserts! (>= participant-holdings quantity) error-insufficient-insights)
    (asserts! (>= vault-token-reserves compensation-amount) error-transfer-execution-failure)

    ;; Update participant's insight balance
    (map-set participant-insight-holdings tx-sender (- participant-holdings quantity))

    ;; Process token compensation
    (map-set participant-token-holdings tx-sender (+ (default-to u0 (map-get? participant-token-holdings tx-sender)) compensation-amount))
    (map-set participant-token-holdings vault-administrator (- vault-token-reserves compensation-amount))

    ;; Return surrendered insights to administrator
    (map-set participant-insight-holdings vault-administrator (+ (default-to u0 (map-get? participant-insight-holdings vault-administrator)) quantity))

    ;; Adjust ecosystem inventory tracking
    (try! (adjust-insight-inventory (to-int (- quantity))))

    (ok true)))

;; Ecosystem governance and administrative functions
;; Updates critical system parameters for ecosystem health
(define-public (recalibrate-ecosystem-parameters (new-transaction-fee uint) (new-compensation-rate uint) (new-participant-ceiling uint) (new-system-threshold uint))
  (begin
    ;; Restricted to administrative privileges
    (asserts! (is-eq tx-sender vault-administrator) error-privileged-operation)
    ;; Parameter validation for ecosystem stability
    (asserts! (<= new-transaction-fee u30) error-invalid-rate) ;; Maximum 30% transaction fee
    (asserts! (<= new-compensation-rate u100) error-invalid-rate) ;; Maximum 100% compensation rate
    (asserts! (>= new-participant-ceiling u1000) error-invalid-threshold) ;; Minimum participant ceiling is 1000
    (asserts! (>= new-system-threshold (var-get current-insight-inventory)) error-invalid-threshold) ;; System threshold must accommodate current inventory

    ;; Update ecosystem parameters simultaneously
    (var-set vault-transaction-fee new-transaction-fee)
    (var-set surrender-compensation-rate new-compensation-rate)
    (var-set participant-insight-ceiling new-participant-ceiling)
    (var-set system-capacity-threshold new-system-threshold)

    (ok true)))

;; Direct insight transfer between participants
;; Enables peer-to-peer insight ownership transfer
(define-public (transfer-participant-insights (recipient principal) (quantity uint) (facilitation-cost uint))
  (let (
    (originator tx-sender)
    (originator-holdings (default-to u0 (map-get? participant-insight-holdings originator)))
    (recipient-holdings (default-to u0 (map-get? participant-insight-holdings recipient)))
    (updated-recipient-holdings (+ recipient-holdings quantity))
    (ecosystem-fee (derive-transaction-fee facilitation-cost))
    (originator-token-balance (default-to u0 (map-get? participant-token-holdings originator)))
    (recipient-token-balance (default-to u0 (map-get? participant-token-holdings recipient)))
    (administrator-balance (default-to u0 (map-get? participant-token-holdings vault-administrator)))
  )
    ;; Validate transfer parameters
    (asserts! (not (is-eq originator recipient)) error-self-transaction-denied)
    (asserts! (> quantity u0) error-invalid-quantity)
    (asserts! (>= originator-holdings quantity) error-insufficient-insights)
    (asserts! (<= updated-recipient-holdings (var-get participant-insight-ceiling)) error-threshold-exceeded)
    (asserts! (>= recipient-token-balance facilitation-cost) error-insufficient-insights)

    ;; Adjust insight balances for participants
    (map-set participant-insight-holdings originator (- originator-holdings quantity))
    (map-set participant-insight-holdings recipient updated-recipient-holdings)

    ;; Process token transfers
    (map-set participant-token-holdings recipient (- recipient-token-balance facilitation-cost))
    (map-set participant-token-holdings originator (+ originator-token-balance (- facilitation-cost ecosystem-fee)))
    (map-set participant-token-holdings vault-administrator (+ administrator-balance ecosystem-fee))

    (ok true)))

;; Register new insights in the ecosystem
;; Establishes initial participant insight holdings
(define-public (contribute-wellness-insights (quantity uint))
  (let (
    (participant tx-sender)
    (current-holdings (default-to u0 (map-get? participant-insight-holdings participant)))
    (updated-holdings (+ current-holdings quantity))
  )
    (asserts! (> quantity u0) error-invalid-quantity)
    (asserts! (<= updated-holdings (var-get participant-insight-ceiling)) error-threshold-exceeded)
    ;; Record participant's contribution
    (map-set participant-insight-holdings participant updated-holdings)
    ;; Update ecosystem inventory tracking
    (try! (adjust-insight-inventory (to-int quantity)))
    (ok true)))

;; Subscription-based access to wellness insights
;; Creates structured recurring insight access programs

;; Establish insight subscription program
(define-public (create-insight-subscription-program (cycle-price uint) (insights-per-cycle uint) (maximum-cycles uint))
  (let (
    (provider tx-sender)
    (provider-insight-holdings (default-to u0 (map-get? participant-insight-holdings provider)))
    (total-required-insights (* insights-per-cycle maximum-cycles))
  )
    ;; Validate program parameters
    (asserts! (> cycle-price u0) error-invalid-valuation)
    (asserts! (> insights-per-cycle u0) error-invalid-quantity)
    (asserts! (> maximum-cycles u0) error-invalid-threshold)
    (asserts! (>= provider-insight-holdings insights-per-cycle) error-insufficient-insights)

    ;; Register the subscription program
    (map-set wellness-subscription-offerings 
             {provider: provider} 
             {cycle-price: cycle-price, 
              insights-per-cycle: insights-per-cycle, 
              maximum-cycles: maximum-cycles,
              status-active: true})

    ;; Reserve initial insights for program operation
    (try! (adjust-insight-inventory (to-int insights-per-cycle)))
    (map-set reserved-subscription-insights provider insights-per-cycle)

    (ok true)))

;; Enroll in provider's insight subscription program
(define-public (enroll-in-insight-program (provider principal) (cycles uint))
  (let (
    (subscriber tx-sender)
    (program-details (default-to {cycle-price: u0, insights-per-cycle: u0, maximum-cycles: u0, status-active: false} 
                  (map-get? wellness-subscription-offerings {provider: provider})))
    (cycle-cost (get cycle-price program-details))
    (cycle-insights (get insights-per-cycle program-details))
    (maximum-program-cycles (get maximum-cycles program-details))
    (program-active (get status-active program-details))
    (total-enrollment-cost (* cycle-cost cycles))
    (total-insights-access (* cycle-insights cycles))
    (subscriber-balance (default-to u0 (map-get? participant-token-holdings subscriber)))
    (ecosystem-fee (derive-transaction-fee total-enrollment-cost))
    (provider-payment (- total-enrollment-cost ecosystem-fee))
    (provider-balance (default-to u0 (map-get? participant-token-holdings provider)))
    (administrator-balance (default-to u0 (map-get? participant-token-holdings vault-administrator)))
  )
    ;; Validate enrollment request
    (asserts! (not (is-eq subscriber provider)) error-self-transaction-denied)
    (asserts! program-active error-transfer-execution-failure)
    (asserts! (> cycles u0) error-invalid-quantity) 
    (asserts! (<= cycles maximum-program-cycles) error-threshold-exceeded)
    (asserts! (>= subscriber-balance total-enrollment-cost) error-insufficient-insights)

    ;; Process insight access and payments
    (map-set participant-insight-holdings subscriber (+ (default-to u0 (map-get? participant-insight-holdings subscriber)) total-insights-access))
    (map-set participant-insight-holdings provider (- (default-to u0 (map-get? participant-insight-holdings provider)) total-insights-access))

    ;; Update financial positions
    (map-set participant-token-holdings subscriber (- subscriber-balance total-enrollment-cost))
    (map-set participant-token-holdings provider (+ provider-balance provider-payment))
    (map-set participant-token-holdings vault-administrator (+ administrator-balance ecosystem-fee))

    ;; Document subscription details
    (map-insert active-wellness-subscriptions 
                {subscriber: subscriber, provider: provider} 
                {cycles-purchased: cycles, 
                 cycles-remaining: cycles, 
                 insights-per-cycle: cycle-insights})

    (ok true)))

;; Quality assurance for insight integrity
;; Administrative verification of insight quality standards
(define-public (verify-insight-quality (provider principal) (subscriber principal) (remediation-amount uint))
  (let (
    (verification-requestor tx-sender)
    (provider-balance (default-to u0 (map-get? participant-token-holdings provider)))
    (subscriber-balance (default-to u0 (map-get? participant-token-holdings subscriber)))
    (subscriber-insights (default-to u0 (map-get? participant-insight-holdings subscriber)))
    (transaction-record (default-to {quantity: u0, timestamp: u0, valuation: u0} 
                 (map-get? exchange-ledger {acquirer: subscriber, provider: provider})))
    (transaction-quantity (get quantity transaction-record))
  )
    ;; Administrative privilege check
    (asserts! (is-eq verification-requestor vault-administrator) error-privileged-operation)
    (asserts! (> remediation-amount u0) error-invalid-quantity)
    (asserts! (<= remediation-amount transaction-quantity) error-threshold-exceeded)
    (asserts! (>= provider-balance remediation-amount) error-insufficient-insights)

    ;; Process quality remediation
    (map-set participant-token-holdings provider (- provider-balance remediation-amount))

    (ok true)))

;; Ecosystem analytics collection
;; Track vital metrics for ecosystem health monitoring
(define-public (document-ecosystem-metrics (provider principal) (acquirer principal) (insight-quantity uint) (valuation uint))
  (let (
    (current-time (unwrap-panic (get-block-info? time u0)))
    (daily-exchanges (default-to u0 (map-get? diurnal-exchange-frequency {cycle: (/ current-time u86400)})))
    (daily-volume (default-to u0 (map-get? diurnal-exchange-volume {cycle: (/ current-time u86400)})))
    (provider-exchange-count (default-to u0 (map-get? participant-exchange-frequency provider)))
    (acquirer-exchange-count (default-to u0 (map-get? participant-exchange-frequency acquirer)))
    (ecosystem-metrics (default-to {cumulative-exchanges: u0, cumulative-volume: u0, engaged-participants: u0}
                        (map-get? ecosystem-performance-metrics {identifier: u1})))
  )
    ;; Administrative authorization check
    (asserts! (or (is-eq tx-sender vault-administrator) 
                 (is-some (map-get? sanctioned-facilitators tx-sender))) error-privileged-operation)
    (asserts! (> insight-quantity u0) error-invalid-quantity)
    (asserts! (> valuation u0) error-invalid-valuation)

    ;; Update daily performance metrics
    (map-set diurnal-exchange-frequency {cycle: (/ current-time u86400)} (+ daily-exchanges u1))
    (map-set diurnal-exchange-volume {cycle: (/ current-time u86400)} (+ daily-volume valuation))

    ;; Update comprehensive ecosystem indicators
    (map-set ecosystem-performance-metrics {identifier: u1}
             {cumulative-exchanges: (+ (get cumulative-exchanges ecosystem-metrics) u1),
              cumulative-volume: (+ (get cumulative-volume ecosystem-metrics) valuation),
              engaged-participants: (get engaged-participants ecosystem-metrics)})

    (ok true)))

;; Delegated insight access management
;; Grant temporary third-party access to wellness insights
(define-public (delegate-insight-access (accessor principal) (insight-quantity uint) (access-duration uint))
  (let (
    (insight-owner tx-sender)
    (owner-insight-holdings (default-to u0 (map-get? participant-insight-holdings insight-owner)))
    (current-time (unwrap-panic (get-block-info? time u0)))
    (termination-time (+ current-time (* access-duration u86400)))
    (existing-delegation (default-to {quantity: u0, termination: u0, invalidated: false}
                    (map-get? insight-access-permissions {proprietor: insight-owner, accessor: accessor})))
    (delegation-invalidated (get invalidated existing-delegation))
  )
    ;; Validate delegation parameters
    (asserts! (> insight-quantity u0) error-invalid-quantity)
    (asserts! (> access-duration u0) error-invalid-threshold)
    (asserts! (>= owner-insight-holdings insight-quantity) error-insufficient-insights)
    (asserts! (not delegation-invalidated) error-transfer-execution-failure)

    (ok true)))

;; Provider reputation management system
;; Community-based quality assessment for insight providers
(define-public (evaluate-insight-provider (provider principal) (evaluation-score uint) (exchange-identifier uint))
  (let (
    (evaluator tx-sender)
    (exchange-record (default-to {quantity: u0, timestamp: u0, valuation: u0} 
                 (map-get? exchange-ledger {acquirer: evaluator, provider: provider})))
    (provider-reputation (default-to {evaluation-count: u0, evaluation-aggregate: u0, composite-score: u0} 
                         (map-get? provider-credibility provider)))
    (evaluation-count (get evaluation-count provider-reputation))
    (evaluation-aggregate (get evaluation-aggregate provider-reputation))
    (updated-evaluation-count (+ evaluation-count u1))
    (updated-evaluation-aggregate (+ evaluation-aggregate evaluation-score))
    (updated-composite-score (/ updated-evaluation-aggregate updated-evaluation-count))
  )
    ;; Validate evaluation parameters
    (asserts! (and (>= evaluation-score u1) (<= evaluation-score u5)) error-invalid-quantity) ;; Score must be 1-5
    (asserts! (> (get quantity exchange-record) u0) error-transfer-execution-failure) ;; Requires prior exchange
    (asserts! (not (is-eq evaluator provider)) error-self-transaction-denied) ;; Cannot self-evaluate

    ;; Verify first-time evaluation for this exchange
    (asserts! (is-none (map-get? exchange-evaluations {acquirer: evaluator, provider: provider, exchange-identifier: exchange-identifier}))
              error-transfer-execution-failure)

    ;; Update provider reputation metrics
    (map-set provider-credibility 
             provider
             {evaluation-count: updated-evaluation-count,
              evaluation-aggregate: updated-evaluation-aggregate,
              composite-score: updated-composite-score})

    ;; Update provider classification based on reputation
    (if (>= updated-composite-score u4)
        (map-set provider-classification provider u3) ;; Premium classification
        (if (>= updated-composite-score u3)
            (map-set provider-classification provider u2) ;; Standard classification
            (map-set provider-classification provider u1))) ;; Basic classification

    (ok true)))

