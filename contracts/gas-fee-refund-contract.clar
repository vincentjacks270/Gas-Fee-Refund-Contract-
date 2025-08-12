(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-insufficient-funds (err u101))
(define-constant err-invalid-amount (err u102))
(define-constant err-already-claimed (err u103))
(define-constant err-not-eligible (err u104))
(define-constant err-pool-empty (err u105))
(define-constant err-invalid-stacks-block-height (err u106))
(define-constant err-cooldown-active (err u107))
(define-constant err-max-refund-exceeded (err u108))
(define-constant err-invalid-recipient (err u109))
(define-constant err-contract-paused (err u110))
(define-constant err-referral-code-taken (err u111))
(define-constant err-invalid-referral-code (err u112))
(define-constant err-self-referral (err u113))
(define-constant err-already-referred (err u114))

(define-data-var total-pool-balance uint u0)
(define-data-var total-refunds-paid uint u0)
(define-data-var max-refund-per-claim uint u1000000)
(define-data-var min-transaction-fee uint u1000)
(define-data-var refund-percentage uint u80)
(define-data-var claim-cooldown-blocks uint u144)
(define-data-var contract-paused bool false)
(define-data-var pool-owner principal tx-sender)
(define-data-var referral-bonus-percentage uint u15)
(define-data-var total-referrals-created uint u0)

(define-map user-deposits principal uint)
(define-map user-total-refunds principal uint)
(define-map user-claim-count principal uint)
(define-map user-last-claim principal uint)
(define-map transaction-claims 
  {user: principal, block-height: uint, tx-id: (buff 32)} 
  {amount: uint, claimed: bool, timestamp: uint})
(define-map eligible-contracts principal bool)
(define-map user-activity-score principal uint)
(define-map referral-codes (string-ascii 20) principal)
(define-map user-referral-code principal (string-ascii 20))
(define-map user-referrer principal principal)
(define-map referrer-referees principal (list 50 principal))
(define-map user-referral-count principal uint)
(define-map user-referral-earnings principal uint)

(define-private (is-contract-owner)
  (is-eq tx-sender contract-owner))

(define-private (is-pool-owner)
  (is-eq tx-sender (var-get pool-owner)))

(define-private (calculate-refund-amount (gas-fee uint))
  (let ((percentage (var-get refund-percentage)))
    (/ (* gas-fee percentage) u100)))

(define-private (update-activity-score (user principal) (points uint))
  (let ((current-score (default-to u0 (map-get? user-activity-score user))))
    (map-set user-activity-score user (+ current-score points))))

(define-private (calculate-referral-bonus (refund-amount uint))
  (let ((bonus-percentage (var-get referral-bonus-percentage)))
    (/ (* refund-amount bonus-percentage) u100)))

(define-private (pay-referral-bonus (referrer principal) (bonus-amount uint))
  (let ((pool-balance (var-get total-pool-balance)))
    (if (and (>= pool-balance bonus-amount) (> bonus-amount u0))
      (begin
        (try! (as-contract (stx-transfer? bonus-amount tx-sender referrer)))
        (var-set total-pool-balance (- pool-balance bonus-amount))
        (map-set user-referral-earnings referrer 
                 (+ (default-to u0 (map-get? user-referral-earnings referrer)) bonus-amount))
        (update-activity-score referrer u15)
        (ok bonus-amount))
      (ok u0))))

(define-private (is-cooldown-active (user principal))
  (let ((last-claim (default-to u0 (map-get? user-last-claim user)))
        (current-block stacks-block-height)
        (cooldown-period (var-get claim-cooldown-blocks)))
    (< current-block (+ last-claim cooldown-period))))

(define-private (validate-claim-eligibility (user principal) (amount uint))
  (let ((user-refunds (default-to u0 (map-get? user-total-refunds user)))
        (max-refund (var-get max-refund-per-claim))
        (min-fee (var-get min-transaction-fee)))
    (and (>= amount min-fee)
         (<= amount max-refund)
         (not (is-cooldown-active user))
         (not (var-get contract-paused)))))

(define-public (deposit-to-pool (amount uint))
  (let ((sender tx-sender)
        (current-balance (var-get total-pool-balance))
        (user-current-deposit (default-to u0 (map-get? user-deposits sender))))
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (try! (stx-transfer? amount sender (as-contract tx-sender)))
    (var-set total-pool-balance (+ current-balance amount))
    (map-set user-deposits sender (+ user-current-deposit amount))
    (update-activity-score sender u10)
    (ok amount)))

(define-public (claim-gas-refund (gas-fee uint) (tx-id (buff 32)))
  (let ((claimer tx-sender)
        (refund-amount (calculate-refund-amount gas-fee))
        (pool-balance (var-get total-pool-balance))
        (claim-key {user: claimer, block-height: stacks-block-height, tx-id: tx-id}))
    (asserts! (validate-claim-eligibility claimer refund-amount) err-not-eligible)
    (asserts! (>= pool-balance refund-amount) err-insufficient-funds)
    (asserts! (is-none (map-get? transaction-claims claim-key)) err-already-claimed)
    (try! (as-contract (stx-transfer? refund-amount tx-sender claimer)))
    (var-set total-pool-balance (- pool-balance refund-amount))
    (var-set total-refunds-paid (+ (var-get total-refunds-paid) refund-amount))
    (map-set transaction-claims claim-key 
             {amount: refund-amount, claimed: true, timestamp: stacks-block-height})
    (map-set user-total-refunds claimer 
             (+ (default-to u0 (map-get? user-total-refunds claimer)) refund-amount))
    (map-set user-claim-count claimer 
             (+ (default-to u0 (map-get? user-claim-count claimer)) u1))
    (map-set user-last-claim claimer stacks-block-height)
    (update-activity-score claimer u25)
    (match (map-get? user-referrer claimer)
      referrer (try! (pay-referral-bonus referrer (calculate-referral-bonus refund-amount)))
      u0)
    (ok refund-amount)))

(define-public (batch-claim-refunds (claims (list 10 {gas-fee: uint, tx-id: (buff 32)})))
  (let ((claimer tx-sender))
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (fold process-single-claim claims (ok u0))))

(define-private (process-single-claim (claim {gas-fee: uint, tx-id: (buff 32)}) (previous-result (response uint uint)))
  (match previous-result
    success-amount (match (claim-gas-refund (get gas-fee claim) (get tx-id claim))
                    refund-amount (ok (+ success-amount refund-amount))
                    error-code (err error-code))
    error-code (err error-code)))

(define-public (withdraw-from-pool (amount uint))
  (let ((withdrawer tx-sender)
        (user-deposit (default-to u0 (map-get? user-deposits withdrawer))))
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (>= user-deposit amount) err-insufficient-funds)
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (try! (as-contract (stx-transfer? amount tx-sender withdrawer)))
    (var-set total-pool-balance (- (var-get total-pool-balance) amount))
    (map-set user-deposits withdrawer (- user-deposit amount))
    (ok amount)))

(define-public (set-refund-percentage (new-percentage uint))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (<= new-percentage u100) err-invalid-amount)
    (var-set refund-percentage new-percentage)
    (ok new-percentage)))

(define-public (set-max-refund-per-claim (new-max uint))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (> new-max u0) err-invalid-amount)
    (var-set max-refund-per-claim new-max)
    (ok new-max)))

(define-public (set-min-transaction-fee (new-min uint))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (> new-min u0) err-invalid-amount)
    (var-set min-transaction-fee new-min)
    (ok new-min)))

(define-public (set-claim-cooldown (new-cooldown uint))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (> new-cooldown u0) err-invalid-amount)
    (var-set claim-cooldown-blocks new-cooldown)
    (ok new-cooldown)))

(define-public (pause-contract)
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (var-set contract-paused true)
    (ok true)))

(define-public (unpause-contract)
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (var-set contract-paused false)
    (ok false)))

(define-public (emergency-withdraw (amount uint))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (<= amount (var-get total-pool-balance)) err-insufficient-funds)
    (try! (as-contract (stx-transfer? amount tx-sender contract-owner)))
    (var-set total-pool-balance (- (var-get total-pool-balance) amount))
    (ok amount)))

(define-public (add-eligible-contract (contract-address principal))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (map-set eligible-contracts contract-address true)
    (ok true)))

(define-public (remove-eligible-contract (contract-address principal))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (map-set eligible-contracts contract-address false)
    (ok false)))

(define-public (transfer-pool-ownership (new-owner principal))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (var-set pool-owner new-owner)
    (ok new-owner)))

(define-public (create-referral-code (code (string-ascii 20)))
  (let ((creator tx-sender))
    (asserts! (> (len code) u0) err-invalid-amount)
    (asserts! (is-none (map-get? referral-codes code)) err-referral-code-taken)
    (asserts! (is-none (map-get? user-referral-code creator)) err-already-claimed)
    (map-set referral-codes code creator)
    (map-set user-referral-code creator code)
    (var-set total-referrals-created (+ (var-get total-referrals-created) u1))
    (update-activity-score creator u20)
    (ok code)))

(define-public (use-referral-code (code (string-ascii 20)))
  (let ((user tx-sender))
    (match (map-get? referral-codes code)
      referrer (begin
        (asserts! (not (is-eq user referrer)) err-self-referral)
        (asserts! (is-none (map-get? user-referrer user)) err-already-referred)
        (map-set user-referrer user referrer)
        (let ((current-referees (default-to (list) (map-get? referrer-referees referrer))))
          (map-set referrer-referees referrer (unwrap-panic (as-max-len? (append current-referees user) u50))))
        (map-set user-referral-count referrer 
                 (+ (default-to u0 (map-get? user-referral-count referrer)) u1))
        (update-activity-score user u5)
        (update-activity-score referrer u10)
        (ok referrer))
      err-invalid-referral-code)))

(define-public (set-referral-bonus-percentage (new-percentage uint))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (<= new-percentage u50) err-invalid-amount)
    (var-set referral-bonus-percentage new-percentage)
    (ok new-percentage)))

(define-read-only (get-pool-balance)
  (var-get total-pool-balance))

(define-read-only (get-total-refunds-paid)
  (var-get total-refunds-paid))

(define-read-only (get-user-deposit (user principal))
  (default-to u0 (map-get? user-deposits user)))

(define-read-only (get-user-total-refunds (user principal))
  (default-to u0 (map-get? user-total-refunds user)))

(define-read-only (get-user-claim-count (user principal))
  (default-to u0 (map-get? user-claim-count user)))

(define-read-only (get-user-last-claim (user principal))
  (default-to u0 (map-get? user-last-claim user)))

(define-read-only (get-user-activity-score (user principal))
  (default-to u0 (map-get? user-activity-score user)))

(define-read-only (get-refund-percentage)
  (var-get refund-percentage))

(define-read-only (get-max-refund-per-claim)
  (var-get max-refund-per-claim))

(define-read-only (get-min-transaction-fee)
  (var-get min-transaction-fee))

(define-read-only (get-claim-cooldown)
  (var-get claim-cooldown-blocks))

(define-read-only (is-contract-paused)
  (var-get contract-paused))

(define-read-only (get-pool-owner)
  (var-get pool-owner))

(define-read-only (is-eligible-contract (contract-address principal))
  (default-to false (map-get? eligible-contracts contract-address)))

(define-read-only (get-claim-info (user principal) (blk-height uint) (tx-id (buff 32)))
  (map-get? transaction-claims {user: user, block-height: blk-height, tx-id: tx-id}))

(define-read-only (calculate-potential-refund (gas-fee uint))
  (calculate-refund-amount gas-fee))

(define-read-only (can-claim-refund (user principal) (amount uint))
  (validate-claim-eligibility user amount))

(define-read-only (get-contract-stats)
  {pool-balance: (var-get total-pool-balance),
   total-refunds-paid: (var-get total-refunds-paid),
   refund-percentage: (var-get refund-percentage),
   max-refund-per-claim: (var-get max-refund-per-claim),
   is-paused: (var-get contract-paused)})

(define-read-only (get-user-referral-code (user principal))
  (map-get? user-referral-code user))

(define-read-only (get-referral-code-owner (code (string-ascii 20)))
  (map-get? referral-codes code))

(define-read-only (get-user-referrer (user principal))
  (map-get? user-referrer user))

(define-read-only (get-user-referees (user principal))
  (default-to (list) (map-get? referrer-referees user)))

(define-read-only (get-user-referral-count (user principal))
  (default-to u0 (map-get? user-referral-count user)))

(define-read-only (get-user-referral-earnings (user principal))
  (default-to u0 (map-get? user-referral-earnings user)))

(define-read-only (get-referral-bonus-percentage)
  (var-get referral-bonus-percentage))

(define-read-only (get-total-referrals-created)
  (var-get total-referrals-created))

(define-read-only (get-referral-stats (user principal))
  {referral-code: (map-get? user-referral-code user),
   referrer: (map-get? user-referrer user),
   referral-count: (default-to u0 (map-get? user-referral-count user)),
   referral-earnings: (default-to u0 (map-get? user-referral-earnings user)),
   referees: (default-to (list) (map-get? referrer-referees user))})
