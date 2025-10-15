# ⛽ Gas Fee Refund Contract 

A Clarity smart contract that incentivizes user participation by providing gas fee refunds from a community-funded pool.

## 🚀 Features

- **💰 Community Pool**: Users can deposit STX into a shared refund pool
- **🔄 Gas Fee Refunds**: Claim back up to 80% of your transaction fees
- **🎯 Smart Incentives**: Activity scoring system rewards active users
- **⏰ Cooldown Protection**: Prevents spam with configurable claim intervals
- **🛡️ Security Controls**: Emergency pause, withdrawal limits, and admin functions
- **📊 Batch Claims**: Process multiple refund claims in a single transaction

## 🏗️ Contract Architecture

### Core Functions

#### 💳 Pool Management
- `deposit-to-pool` - Add STX to the refund pool
- `withdraw-from-pool` - Remove your contributed STX
- `get-pool-balance` - Check current pool balance

#### 🎫 Claiming Refunds
- `claim-gas-refund` - Claim refund for a single transaction
- `batch-claim-refunds` - Process multiple claims at once
- `calculate-potential-refund` - Preview refund amount

#### 🔧 Admin Controls
- `set-refund-percentage` - Adjust refund rate (default: 80%)
- `set-max-refund-per-claim` - Set maximum refund limits
- `pause-contract` / `unpause-contract` - Emergency controls
- `emergency-withdraw` - Admin emergency fund recovery

### 📈 User Incentives

- **Activity Points**: Earn points for deposits (+10) and claims (+25)
- **Cooldown System**: 144 blocks between claims (prevents abuse)
- **Tiered Refunds**: Higher activity scores = better treatment
- **Pool Participation**: Contributing to pool increases your standing

## 📋 Usage Examples

### Depositing to Pool
```clarity
(contract-call? .gas-fee-refund-contract deposit-to-pool u5000000)
```

### Claiming Gas Refund
```clarity
(contract-call? .gas-fee-refund-contract claim-gas-refund u1500 0x123456...)
```

### Batch Claims
```clarity
(contract-call? .gas-fee-refund-contract batch-claim-refunds 
  (list 
    {gas-fee: u1000, tx-id: 0x111...}
    {gas-fee: u1500, tx-id: 0x222...}
  )
)
```

## 🛠️ Configuration

| Parameter | Default | Description |
|-----------|---------|-------------|
| `refund-percentage` | 80% | Percentage of gas fee refunded |
| `max-refund-per-claim` | 1,000,000 µSTX | Maximum refund per transaction |
| `min-transaction-fee` | 1,000 µSTX | Minimum fee to qualify for refund |
| `claim-cooldown-blocks` | 144 blocks | Time between refund claims |

## 🔍 Read-Only Functions

- `get-user-deposit` - Check user's pool contribution
- `get-user-total-refunds` - Total refunds received by user
- `get-user-activity-score` - User's activity points
- `get-contract-stats` - Overall contract statistics
- `can-claim-refund` - Check if user can claim refund

## 🚨 Error Codes

| Code | Description |
|------|-------------|
| u100 | Owner only function |
| u101 | Insufficient funds |
| u102 | Invalid amount |
| u103 | Already claimed |
| u104 | Not eligible |
| u105 | Pool empty |
| u107 | Cooldown active |
| u110 | Contract paused |

## 🧪 Testing

Run tests with Clarinet:
```bash
clarinet test
```

## 📊 Deployment

1. Deploy using Clarinet:
```bash
clarinet deployments deploy
```

2. Configure initial parameters
3. Fund the initial pool
4. Announce to community

## 🔐 Security Features

- **Owner-only admin functions** with proper access control
- **Cooldown periods** prevent rapid-fire claiming
- **Maximum refund limits** protect pool funds
- **Emergency pause** capability for security incidents
- **Withdrawal limits** based on user contributions

## 💡 Incentive Design

This contract teaches user incentives through:
- **Contribution Rewards**: Pool contributors get priority treatment
- **Activity Scoring**: Active users build reputation over time
- **Cooldown Balancing**: Prevents abuse while allowing regular use
- **Community Funding**: Users collectively benefit from shared pool

## 🤝 Contributing

1. Fork the repository
2. Create your feature branch
3. Add comprehensive tests
4. Submit a pull request

## 📄 License

MIT License - see LICENSE file for details
