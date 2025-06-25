# 🏆 Tournament Prize Pool Smart Contract

A decentralized tournament management system built on Stacks blockchain that handles entry fees, prize distribution, and tournament lifecycle management.

## 🎯 Features

- 🎮 **Tournament Creation**: Create tournaments with custom entry fees and participant limits
- 💰 **Automated Prize Distribution**: Smart payout logic with 60/25/15% distribution
- 📊 **Player Statistics**: Track wins, earnings, and tournament history
- 🏅 **Leaderboard System**: Transparent ranking and placement tracking
- 💸 **Platform Fees**: Configurable platform fee system (default 5%)
- 🔒 **Secure Payouts**: Automated STX transfers with built-in safety checks

## 🚀 Quick Start

### Prerequisites
- [Clarinet](https://github.com/hirosystems/clarinet) installed
- Stacks wallet for testing

### Installation

```bash
git clone <your-repo>
cd tournament-prize-pool
clarinet console
```

## 📋 Usage Guide

### 1. 🎪 Create Tournament (Owner Only)
```clarity
(contract-call? .tournament-prize-pool create-tournament "Epic Battle" u1000000 u10)
```
- Creates tournament with 1 STX entry fee and 10 max participants

### 2. 🎫 Join Tournament
```clarity
(contract-call? .tournament-prize-pool join-tournament u1)
```
- Automatically transfers entry fee to contract
- Adds player to tournament roster

### 3. 🏁 Start Tournament (Owner Only)
```clarity
(contract-call? .tournament-prize-pool start-tournament u1)
```
- Changes status from "registration" to "active"
- Requires at least 2 participants

### 4. 🏆 End Tournament (