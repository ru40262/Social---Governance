# 🗳️ Social Governance - Quadratic Voting Smart Contract

A Clarity smart contract implementing quadratic voting for decentralized governance on the Stacks blockchain. Vote strength increases quadratically with cost, promoting more democratic and fair decision-making! 

## 🚀 Features

- ✨ **Quadratic Voting**: Vote strength = √(STX spent)
- 📝 **Proposal Creation**: Anyone can create governance proposals
- 💰 **Economic Incentives**: Higher vote strength costs exponentially more
- 🔒 **One Vote Per Person**: Prevents multiple voting on same proposal
- ⏰ **Time-bound Voting**: Proposals have configurable durations
- 📊 **Transparent Results**: Public vote tallying and results

## 🎯 How Quadratic Voting Works

In traditional voting, each person gets one vote. In quadratic voting:
- Want 1 vote? Pay 1 STX
- Want 2 votes? Pay 4 STX  
- Want 3 votes? Pay 9 STX
- Want N votes? Pay N² STX

This system allows people to express preference intensity while preventing wealthy individuals from completely dominating decisions.

## 🛠️ Usage

### Creating a Proposal

```clarity
(contract-call? .social-governance create-proposal 
  "Proposal Title" 
  "Detailed description of the proposal" 
  u1000) ;; Duration in blocks
```

### Voting on a Proposal

```clarity
;; Vote YES with strength of 3 (costs 9 STX)
(contract-call? .social-governance vote u1 true u3)

;; Vote NO with strength of 1 (costs 1 STX)
(contract-call? .social-governance vote u1 false u1)
```

### Checking Vote Cost

```clarity
;; Calculate cost for desired vote strength
(contract-call? .social-governance simulate-vote-cost u5) ;; Returns 25 STX
```

### Executing Proposals

```clarity
;; Execute proposal after voting period ends
(contract-call? .social-governance execute-proposal u1)
```

## 📖 Read-Only Functions

- `get-proposal` - Get proposal details
- `get-vote` - Get specific vote information  
- `get-proposal-results` - Get voting results
- `calculate-vote-cost` - Calculate STX cost for vote strength
- `get-quadratic-strength` - Calculate vote strength from STX spent
- `is-proposal-active` - Check if proposal is still accepting votes
- `get-proposal-status` - Get comprehensive proposal status

## 🔧 Contract Functions

### Public Functions
- `create-proposal` - Create new governance proposal
- `vote` - Cast quadratic vote on proposal
- `execute-proposal` - Finalize proposal after voting ends
- `withdraw-funds` - Owner can withdraw contract funds

### Constants & Error Codes
- `ERR_NOT_AUTHORIZED` (100) - Unauthorized access
- `ERR_PROPOSAL_NOT_FOUND` (101) - Invalid proposal ID
- `ERR_PROPOSAL_ENDED` (102) - Voting period ended
- `ERR_ALREADY_VOTED` (103) - User already voted
- `ERR_INSUFFICIENT_PAYMENT` (104) - Not enough STX for vote
- `ERR_PROPOSAL_ACTIVE` (105) - Proposal still active
- `ERR_INVALID_VOTES` (106) - Invalid vote parameters

## 🎓 Learning Outcomes

This contract teaches:
- 🧮 **Mathematical Logic**: Quadratic functions and square roots
- 🏛️ **Governance Mechanisms**: Democratic decision-making systems  
- 💡 **Economic Game Theory**: Incentive alignment and cost-benefit analysis
- 🔐 **Smart Contract Security**: Access controls and validation patterns

## 🚀 Getting Started

1. Deploy the contract to Stacks testnet/mainnet
2. Create your first proposal using `create-proposal`
3. Participants vote using `vote` function with desired strength
4. Execute proposals after voting period with `execute-proposal`

## 💡 Example Scenario

Alice wants to vote strongly (5 votes) on a proposal she cares about:
- Cost: 5² = 25 STX
- Her vote strength: 5
- Bob votes casually (1 vote) for 1 STX
- Result: Alice's strong preference is reflected while Bob still has a voice

Happy governing! 🎉
```

**Git Commit Message:**
```
feat: implement quadratic voting governance contract with STX-based vote weighting
```

**GitHub Pull Request Title:**
```
🗳️ Add Quadratic Voting Governance Smart Contract MVP
```

**GitHub Pull Request Description:**
```
## Summary
Implements a complete quadratic voting governance system as a Clarity smart contract for Stacks blockchain.

## What's Added
- ✨ Quadratic voting mechanism where vote strength = √(STX spent)
- 📝 Proposal creation and management system
- 💰 Economic voting model with exponential cost scaling
- 🔒 Anti-spam protection (one vote per user per proposal)
- ⏰ Time-bound voting periods
- 📊 Transparent result tracking and execution

## Key Features
- Vote cost scales quadratically (N votes = N² STX)
- Democratic governance with preference intensity expression
- Complete proposal lifecycle management
- Comprehensive error handling and validation
- Read-only functions for transparency

## Technical Implementation
- 150+ lines of clean, production-ready Clarity code
- Proper data structures for proposals, votes, and results
- Mathematical functions for quadratic calculations
- Access controls and security measures

Ready for deployment and testing on Stacks testnet! 🚀

