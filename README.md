# 🏛️ OpenGov - Transparency Tracker DAO

A decentralized autonomous organization (DAO) built on Stacks blockchain to track government project milestones and ensure transparency through community governance.

## 🌟 Features

- **📊 Project Management**: Create and track government projects with budgets and timelines
- **🎯 Milestone Tracking**: Add milestones with target completion dates and budget allocations
- **🗳️ Community Voting**: Stake-weighted voting system for milestone approval and project oversight
- **💰 Staking System**: Stake STX tokens to participate in governance decisions
- **👀 Project Watching**: Follow projects of interest for updates
- **🔍 Transparency**: All project data and votes are publicly verifiable on-chain

## 🚀 Getting Started

### Prerequisites

- [Clarinet](https://github.com/hirosystems/clarinet) installed
- Stacks wallet for testing

### Installation

1. Clone this repository
2. Navigate to the project directory
3. Run clarinet console to interact with the contract

```bash
clarinet console
```

## 📖 Usage

### Creating a Project

```clarity
(contract-call? .Opengov create-project "Highway Renovation" "Renovating the main highway infrastructure" u50000000 u52560)
```

### Adding Milestones

```clarity
(contract-call? .Opengov add-milestone u1 "Phase 1 Planning" "Complete initial planning and permits" u10000 u5000000)
```

### Staking Tokens

Before participating in governance, users must stake STX tokens:

```clarity
(contract-call? .Opengov stake-tokens u1000000)
```

### Creating and Casting Votes

```clarity
;; Create a vote for milestone completion
(contract-call? .Opengov create-milestone-vote u1 "completion-approval")

;; Cast your vote (true = yes, false = no)
(contract-call? .Opengov cast-vote u1 true)
```

### Watching Projects

```clarity
(contract-call? .Opengov watch-project u1)
```

## 🔧 Contract Functions

### Public Functions

- `create-project` - Create a new government project
- `add-milestone` - Add milestones to existing projects
- `stake-tokens` - Stake STX to participate in governance
- `create-milestone-vote` - Initiate voting on milestone status
- `cast-vote` - Vote on active proposals
- `update-milestone-status` - Update milestone progress (project creators only)
- `watch-project` - Follow project updates
- `unstake-tokens` - Withdraw staked tokens after lock period


