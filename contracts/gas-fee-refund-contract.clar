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
(define-constant err-stake-not-found (err u115))
(define-constant err-stake-still-locked (err u116))
(define-constant err-invalid-lock-period (err u117))
(define-constant err-insufficient-staking-balance (err u118))
(define-constant err-invalid-tier (err u119))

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
(define-data-var total-staked-balance uint u0)
(define-data-var total-rewards-distributed uint u0)
(define-data-var stake-30-day-apy uint u500)
(define-data-var stake-90-day-apy uint u1200)
(define-data-var stake-180-day-apy uint u2500)
(define-data-var early-withdrawal-penalty uint u1000)
(define-data-var next-stake-id uint u1)
(define-data-var loyalty-tier-bronze-blocks uint u17280)
(define-data-var loyalty-tier-silver-blocks uint u51840)
(define-data-var loyalty-tier-gold-blocks uint u103680)
(define-data-var loyalty-tier-platinum-blocks uint u207360)
(define-data-var bronze-multiplier uint u100)
(define-data-var silver-multiplier uint u110)
(define-data-var gold-multiplier uint u125)
(define-data-var platinum-multiplier uint u150)
(define-data-var loyalty-enabled bool true)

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
(define-map user-stakes uint {staker: principal, amount: uint, start-block: uint, lock-period: uint, apy-rate: uint, claimed: bool})
(define-map user-stake-ids principal (list 20 uint))
(define-map user-total-staked principal uint)
(define-map user-total-rewards-earned principal uint)
(define-map user-join-block principal uint)
(define-map user-last-activity-block principal uint)
(define-map user-loyalty-tier principal (string-ascii 10))
(define-map user-consecutive-activity-periods principal uint)
(define-map user-loyalty-multiplier-earned principal uint)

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

(define-private (get-apy-rate (lock-period uint))
  (if (is-eq lock-period u4320)
    (var-get stake-30-day-apy)
    (if (is-eq lock-period u12960)
      (var-get stake-90-day-apy)
      (if (is-eq lock-period u25920)
        (var-get stake-180-day-apy)
        u0))))

(define-private (calculate-stake-rewards (amount uint) (lock-period uint) (elapsed-blocks uint))
  (let ((apy-rate (get-apy-rate lock-period))
        (annual-blocks u52560)
        (reward-rate (/ (* apy-rate amount) u10000)))
    (/ (* reward-rate elapsed-blocks) annual-blocks)))

(define-private (calculate-early-withdrawal-penalty (amount uint))
  (/ (* amount (var-get early-withdrawal-penalty)) u10000))

(define-private (initialize-user-loyalty (user principal))
  (if (is-none (map-get? user-join-block user))
    (begin
      (map-set user-join-block user stacks-block-height)
      (map-set user-last-activity-block user stacks-block-height)
      (map-set user-loyalty-tier user "Bronze")
      (map-set user-consecutive-activity-periods user u0)
      true)
    false))

(define-private (get-loyalty-tier-name (tenure-blocks uint))
  (if (>= tenure-blocks (var-get loyalty-tier-platinum-blocks))
    "Platinum"
    (if (>= tenure-blocks (var-get loyalty-tier-gold-blocks))
      "Gold"
      (if (>= tenure-blocks (var-get loyalty-tier-silver-blocks))
        "Silver"
        "Bronze"))))

(define-private (get-tier-multiplier (tier-name (string-ascii 10)))
  (if (is-eq tier-name "Platinum")
    (var-get platinum-multiplier)
    (if (is-eq tier-name "Gold")
      (var-get gold-multiplier)
      (if (is-eq tier-name "Silver")
        (var-get silver-multiplier)
        (var-get bronze-multiplier)))))

(define-private (calculate-loyalty-multiplier (user principal))
  (if (var-get loyalty-enabled)
    (let ((join-block (default-to stacks-block-height (map-get? user-join-block user)))
          (tenure-blocks (- stacks-block-height join-block)))
      (let ((tier-name (get-loyalty-tier-name tenure-blocks)))
        (begin
          (map-set user-loyalty-tier user tier-name)
          (get-tier-multiplier tier-name))))
    u100))

(define-private (apply-loyalty-multiplier (amount uint) (user principal))
  (if (var-get loyalty-enabled)
    (let ((multiplier (calculate-loyalty-multiplier user)))
      (begin
        (map-set user-loyalty-multiplier-earned user 
                 (+ (default-to u0 (map-get? user-loyalty-multiplier-earned user)) (- multiplier u100)))
        (/ (* amount multiplier) u100)))
    amount))

(define-private (update-user-activity (user principal))
  (begin
    (initialize-user-loyalty user)
    (map-set user-last-activity-block user stacks-block-height)
    (let ((last-activity (default-to stacks-block-height (map-get? user-last-activity-block user)))
          (current-periods (default-to u0 (map-get? user-consecutive-activity-periods user))))
      (if (< (- stacks-block-height last-activity) u1440)
        (map-set user-consecutive-activity-periods user (+ current-periods u1))
        (map-set user-consecutive-activity-periods user u0)))
    true))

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
        (base-refund (calculate-refund-amount gas-fee))
        (refund-amount (apply-loyalty-multiplier base-refund claimer))
        (pool-balance (var-get total-pool-balance))
        (claim-key {user: claimer, block-height: stacks-block-height, tx-id: tx-id}))
    (asserts! (validate-claim-eligibility claimer base-refund) err-not-eligible)
    (asserts! (>= pool-balance refund-amount) err-insufficient-funds)
    (asserts! (is-none (map-get? transaction-claims claim-key)) err-already-claimed)
    (update-user-activity claimer)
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

(define-public (create-stake (amount uint) (lock-period uint))
  (let ((staker tx-sender)
        (stake-id (var-get next-stake-id))
        (current-deposits (default-to u0 (map-get? user-deposits staker)))
        (apy-rate (get-apy-rate lock-period)))
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (> apy-rate u0) err-invalid-lock-period)
    (asserts! (>= current-deposits amount) err-insufficient-funds)
    (asserts! (not (var-get contract-paused)) err-contract-paused)
    (map-set user-stakes stake-id 
             {staker: staker, 
              amount: amount, 
              start-block: stacks-block-height, 
              lock-period: lock-period, 
              apy-rate: apy-rate, 
              claimed: false})
    (let ((current-stake-ids (default-to (list) (map-get? user-stake-ids staker))))
      (map-set user-stake-ids staker (unwrap-panic (as-max-len? (append current-stake-ids stake-id) u20))))
    (map-set user-deposits staker (- current-deposits amount))
    (map-set user-total-staked staker 
             (+ (default-to u0 (map-get? user-total-staked staker)) amount))
    (var-set total-staked-balance (+ (var-get total-staked-balance) amount))
    (var-set next-stake-id (+ stake-id u1))
    (update-activity-score staker u30)
    (ok stake-id)))

(define-public (unstake (stake-id uint))
  (let ((staker tx-sender))
    (match (map-get? user-stakes stake-id)
      stake-info (begin
        (asserts! (is-eq (get staker stake-info) staker) err-stake-not-found)
        (asserts! (not (get claimed stake-info)) err-already-claimed)
        (let ((amount (get amount stake-info))
              (start-block (get start-block stake-info))
              (lock-period (get lock-period stake-info))
              (apy-rate (get apy-rate stake-info))
              (current-block stacks-block-height)
              (elapsed-blocks (- current-block start-block))
              (is-matured (>= elapsed-blocks lock-period)))
          (let ((rewards (calculate-stake-rewards amount lock-period elapsed-blocks))
                (penalty (if is-matured u0 (calculate-early-withdrawal-penalty amount)))
                (final-amount (+ amount rewards))
                (withdrawal-amount (- final-amount penalty)))
            (map-set user-stakes stake-id 
                     {staker: staker, 
                      amount: amount, 
                      start-block: start-block, 
                      lock-period: lock-period, 
                      apy-rate: apy-rate, 
                      claimed: true})
            (map-set user-deposits staker 
                     (+ (default-to u0 (map-get? user-deposits staker)) withdrawal-amount))
            (map-set user-total-rewards-earned staker 
                     (+ (default-to u0 (map-get? user-total-rewards-earned staker)) rewards))
            (var-set total-staked-balance (- (var-get total-staked-balance) amount))
            (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) rewards))
            (update-activity-score staker u20)
            (ok {amount: withdrawal-amount, rewards: rewards, penalty: penalty}))))
      err-stake-not-found)))

(define-public (set-staking-apy (period uint) (new-apy uint))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (<= new-apy u10000) err-invalid-amount)
    (if (is-eq period u30)
      (begin (var-set stake-30-day-apy new-apy) (ok new-apy))
      (if (is-eq period u90)
        (begin (var-set stake-90-day-apy new-apy) (ok new-apy))
        (if (is-eq period u180)
          (begin (var-set stake-180-day-apy new-apy) (ok new-apy))
          err-invalid-lock-period)))))

(define-public (set-early-withdrawal-penalty (new-penalty uint))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (<= new-penalty u5000) err-invalid-amount)
    (var-set early-withdrawal-penalty new-penalty)
    (ok new-penalty)))

(define-public (set-loyalty-tier-threshold (tier (string-ascii 10)) (blocks uint))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (if (is-eq tier "Bronze")
      (begin (var-set loyalty-tier-bronze-blocks blocks) (ok blocks))
      (if (is-eq tier "Silver")
        (begin (var-set loyalty-tier-silver-blocks blocks) (ok blocks))
        (if (is-eq tier "Gold")
          (begin (var-set loyalty-tier-gold-blocks blocks) (ok blocks))
          (if (is-eq tier "Platinum")
            (begin (var-set loyalty-tier-platinum-blocks blocks) (ok blocks))
            err-invalid-tier))))))

(define-public (set-tier-multiplier (tier (string-ascii 10)) (multiplier uint))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (asserts! (and (>= multiplier u100) (<= multiplier u200)) err-invalid-amount)
    (if (is-eq tier "Bronze")
      (begin (var-set bronze-multiplier multiplier) (ok multiplier))
      (if (is-eq tier "Silver")
        (begin (var-set silver-multiplier multiplier) (ok multiplier))
        (if (is-eq tier "Gold")
          (begin (var-set gold-multiplier multiplier) (ok multiplier))
          (if (is-eq tier "Platinum")
            (begin (var-set platinum-multiplier multiplier) (ok multiplier))
            err-invalid-tier))))))

(define-public (toggle-loyalty-system (enabled bool))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (var-set loyalty-enabled enabled)
    (ok enabled)))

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

(define-read-only (get-stake-info (stake-id uint))
  (map-get? user-stakes stake-id))

(define-read-only (get-user-stake-ids (user principal))
  (default-to (list) (map-get? user-stake-ids user)))

(define-read-only (get-user-total-staked (user principal))
  (default-to u0 (map-get? user-total-staked user)))

(define-read-only (get-user-total-rewards-earned (user principal))
  (default-to u0 (map-get? user-total-rewards-earned user)))

(define-read-only (get-total-staked-balance)
  (var-get total-staked-balance))

(define-read-only (get-total-rewards-distributed)
  (var-get total-rewards-distributed))

(define-read-only (get-staking-apy-rates)
  {stake-30-day: (var-get stake-30-day-apy),
   stake-90-day: (var-get stake-90-day-apy),
   stake-180-day: (var-get stake-180-day-apy)})

(define-read-only (get-early-withdrawal-penalty-rate)
  (var-get early-withdrawal-penalty))

(define-read-only (calculate-potential-stake-rewards (amount uint) (lock-period uint) (elapsed-blocks uint))
  (calculate-stake-rewards amount lock-period elapsed-blocks))

(define-read-only (get-staking-stats (user principal))
  {total-staked: (default-to u0 (map-get? user-total-staked user)),
   total-rewards-earned: (default-to u0 (map-get? user-total-rewards-earned user)),
   active-stakes: (default-to (list) (map-get? user-stake-ids user)),
   stake-count: (len (default-to (list) (map-get? user-stake-ids user)))})

(define-read-only (get-user-loyalty-tier (user principal))
  (map-get? user-loyalty-tier user))

(define-read-only (get-user-join-block (user principal))
  (map-get? user-join-block user))

(define-read-only (get-user-tenure-blocks (user principal))
  (match (map-get? user-join-block user)
    join-block (- stacks-block-height join-block)
    u0))

(define-read-only (get-user-loyalty-multiplier (user principal))
  (if (var-get loyalty-enabled)
    (let ((join-block (default-to stacks-block-height (map-get? user-join-block user)))
          (tenure-blocks (- stacks-block-height join-block)))
      (let ((tier-name (get-loyalty-tier-name tenure-blocks)))
        (get-tier-multiplier tier-name)))
    u100))

(define-read-only (get-user-consecutive-activity-periods (user principal))
  (default-to u0 (map-get? user-consecutive-activity-periods user)))

(define-read-only (get-user-loyalty-multiplier-earned (user principal))
  (default-to u0 (map-get? user-loyalty-multiplier-earned user)))

(define-read-only (get-loyalty-tier-thresholds)
  {bronze: (var-get loyalty-tier-bronze-blocks),
   silver: (var-get loyalty-tier-silver-blocks),
   gold: (var-get loyalty-tier-gold-blocks),
   platinum: (var-get loyalty-tier-platinum-blocks)})

(define-read-only (get-tier-multipliers)
  {bronze: (var-get bronze-multiplier),
   silver: (var-get silver-multiplier),
   gold: (var-get gold-multiplier),
   platinum: (var-get platinum-multiplier)})

(define-read-only (is-loyalty-enabled)
  (var-get loyalty-enabled))

(define-read-only (get-loyalty-stats (user principal))
  {tier: (map-get? user-loyalty-tier user),
   join-block: (map-get? user-join-block user),
   tenure-blocks: (get-user-tenure-blocks user),
   current-multiplier: (get-user-loyalty-multiplier user),
   consecutive-periods: (default-to u0 (map-get? user-consecutive-activity-periods user)),
   total-multiplier-earned: (default-to u0 (map-get? user-loyalty-multiplier-earned user)),
   last-activity: (map-get? user-last-activity-block user)})

(define-read-only (get-refund-quote (user principal) (gas-fee uint))
  (let ((base (calculate-refund-amount gas-fee))
        (min (var-get min-transaction-fee))
        (max (var-get max-refund-per-claim))
        (cooldown (var-get claim-cooldown-blocks))
        (last (default-to u0 (map-get? user-last-claim user)))
        (current stacks-block-height)
        (paused (var-get contract-paused))
        (multiplier (get-user-loyalty-multiplier user))
        (adjusted (/ (* base multiplier) u100))
        (pool (var-get total-pool-balance))
        (cooldown-active (< current (+ last cooldown)))
        (tier-name (match (map-get? user-loyalty-tier user)
                     name name
                     (let ((join (default-to stacks-block-height (map-get? user-join-block user)))
                           (tenure (- stacks-block-height join)))
                       (get-loyalty-tier-name tenure))))
        (eligible (and (>= base min) (<= base max) (not cooldown-active) (not paused))))
    {base-refund: base,
     adjusted-refund: adjusted,
     multiplier: multiplier,
     tier: tier-name,
     eligible: eligible,
     cooldown-active: cooldown-active,
     cooldown-remaining: (if cooldown-active (- (+ last cooldown) current) u0),
     pool-balance: pool,
     min-fee: min,
     max-refund: max}))

(define-private (accumulate-batch-quote (claim {gas-fee: uint, tx-id: (buff 32)}) (acc {quotes: (list 10 {tx-id: (buff 32), gas-fee: uint, base-refund: uint, adjusted-refund: uint, eligible: bool}), total-base: uint, total-adjusted: uint, eligible-count: uint, min: uint, max: uint, cooldown-active: bool, paused: bool, multiplier: uint}))
  (let ((base (calculate-refund-amount (get gas-fee claim)))
        (adjusted (/ (* base (get multiplier acc)) u100))
        (eligible (and (>= base (get min acc)) (<= base (get max acc)) (not (get cooldown-active acc)) (not (get paused acc))))
        (entry {tx-id: (get tx-id claim), gas-fee: (get gas-fee claim), base-refund: base, adjusted-refund: adjusted, eligible: eligible})
        (new-quotes (unwrap-panic (as-max-len? (append (get quotes acc) entry) u10)))
        (new-total-base (+ (get total-base acc) base))
        (new-total-adjusted (+ (get total-adjusted acc) adjusted))
        (new-eligible-count (+ (get eligible-count acc) (if eligible u1 u0))))
    {quotes: new-quotes, total-base: new-total-base, total-adjusted: new-total-adjusted, eligible-count: new-eligible-count, min: (get min acc), max: (get max acc), cooldown-active: (get cooldown-active acc), paused: (get paused acc), multiplier: (get multiplier acc)}))

(define-read-only (get-batch-refund-quote (user principal) (claims (list 10 {gas-fee: uint, tx-id: (buff 32)})))
  (let ((min (var-get min-transaction-fee))
        (max (var-get max-refund-per-claim))
        (cooldown (var-get claim-cooldown-blocks))
        (last (default-to u0 (map-get? user-last-claim user)))
        (current stacks-block-height)
        (paused (var-get contract-paused))
        (multiplier (get-user-loyalty-multiplier user))
        (pool (var-get total-pool-balance))
        (cooldown-active (< current (+ last cooldown)))
        (tier-name (match (map-get? user-loyalty-tier user)
                     name name
                     (let ((join (default-to stacks-block-height (map-get? user-join-block user)))
                           (tenure (- stacks-block-height join)))
                       (get-loyalty-tier-name tenure)))))
    (let ((initial {quotes: (list), total-base: u0, total-adjusted: u0, eligible-count: u0, min: min, max: max, cooldown-active: cooldown-active, paused: paused, multiplier: multiplier}))
      (let ((result (fold accumulate-batch-quote claims initial)))
        {summary: {total-base: (get total-base result),
                   total-adjusted: (get total-adjusted result),
                   eligible-count: (get eligible-count result),
                   multiplier: multiplier,
                   tier: tier-name,
                   cooldown-active: cooldown-active,
                   cooldown-remaining: (if cooldown-active (- (+ last cooldown) current) u0),
                   pool-balance: pool,
                   min-fee: min,
                   max-refund: max},
         quotes: (get quotes result)}))))
