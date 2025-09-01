# Roscapot - Rotating Savings DAO

A decentralized rotating savings and credit association (ROSCA) implemented as a Stacks smart contract. Members contribute fixed amounts each round and take turns receiving the full pot.

## Features

- **Time-based rounds**: Each round lasts a configurable number of blocks
- **Fixed contributions**: All members contribute the same amount each round
- **Rotating payouts**: Members receive payouts in order of joining
- **Automated execution**: Smart contract manages the entire cycle
- **Emergency controls**: Owner can halt operations if needed

## Contract Functions

### Setup
- `initialize-contract(duration, amount, members-limit)` - Initialize the ROSCA with parameters
- `join-rosca()` - Join as a member (first member starts the first round)

### Operations
- `contribute()` - Contribute your share for the current round
- `complete-round()` - Finalize current round and start next (callable by anyone after round ends)

### Admin
- `emergency-stop()` - Halt all operations (owner only)
- `withdraw-emergency(amount)` - Emergency withdrawal when contract is stopped (owner only)

### Read-Only
- `get-contract-info()` - Get current contract state
- `get-member-info(member)` - Get member details
- `get-round-info(round)` - Get round information
- `is-round-active()` - Check if current round is active
- `get-contract-balance()` - Get contract STX balance

## Usage Flow

1. **Initialize**: Owner calls `initialize-contract` with round duration, contribution amount, and member limit
2. **Join**: Members call `join-rosca` to participate (first member triggers round 1)
3. **Contribute**: During each round, members call `contribute` to pay their share
4. **Complete**: After round duration ends, anyone can call `complete-round` to payout and start next round
5. **Repeat**: Process continues until all members have received a payout

## Example Setup

```clarity
;; Initialize ROSCA: 144 blocks per round, 1 STX contribution, max 5 members
(contract-call? .kiosafe initialize-contract u144 u1000000 u5)

;; Members join
(contract-call? .kiosafe join-rosca)

;; Contribute during active round
(contract-call? .kiosafe contribute)

;; Complete round after duration expires
(contract-call? .kiosafe complete-round)
```

## Parameters

- **Round Duration**: Number of blocks each round lasts (default: 144 blocks ≈ 24 hours)
- **Contribution Amount**: Fixed STX amount each member contributes (in microSTX)
- **Max Members**: Maximum number of participants allowed

## Security Features

- Members cannot contribute twice in the same round
- Only active members can participate
- Contract validates round timing
- Emergency stop functionality for critical issues
- Owner-only administrative functions


## **Feature Summary: Dynamic Interest Pool System**

**Implementation Complete!** I've created a comprehensive Interest Pool system that allows ROSCA members to earn compounding interest on their contributions during non-payout rounds.

### **Key Features:**
- **Dynamic Interest Calculation**: Base rate + participation bonus + pool health bonus
- **Automatic Compounding**: Interest accumulates on cumulative contributions
- **Batch Processing**: Process multiple members efficiently
- **Interest History Tracking**: Complete audit trail of all interest calculations
- **Emergency Controls**: Pause/resume functionality and emergency withdrawals
- **Pool Statistics**: Round-by-round analytics and performance metrics

### **Value Delivered:**
1. **Enhanced Member Incentives**: Members earn returns while waiting for their payout round
2. **Pool Growth Mechanism**: Interest attracts more participants and larger contributions  
3. **Flexible Rate System**: Dynamic rates reward long-term participation and pool health
4. **Developer-Friendly**: Clean APIs for integration with existing ROSCA workflows
