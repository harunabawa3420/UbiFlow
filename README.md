# UbiFlow

# 🌊 UbiFlow - Basic Income DAO Smart Contract

## 🎯 Overview
UbiFlow is a decentralized Basic Income distribution system built on Stacks blockchain. It enables periodic token grants to registered beneficiaries in a transparent and automated way.

## ✨ Features
- 🏦 Treasury management
- 👥 Beneficiary registration system
- ⏱️ Periodic grant distribution
- 🔐 Role-based access control
- 📊 Distribution tracking

## 🛠️ Contract Functions

### Administrative Functions
- `initialize`: Set up the contract
- `set-role`: Assign roles to accounts
- `fund-treasury`: Add funds to the treasury

### Validator Functions
- `register-beneficiary`: Add new beneficiaries
- `deactivate-beneficiary`: Suspend beneficiary status

### Beneficiary Functions
- `claim-grant`: Claim periodic basic income grant
- `get-beneficiary-info`: View beneficiary details

### Public Views
- `get-treasury-balance`: Check treasury funds
- `get-total-distributed`: View total distributed amount
- `get-beneficiary-count`: Get number of beneficiaries
- `can-claim`: Check if beneficiary can claim

## 🚀 Usage

1. Deploy the contract
2. Initialize with `initialize`
3. Fund treasury using `fund-treasury`
4. Add validators using `set-role`
5. Register beneficiaries through validators
6. Beneficiaries can claim grants every 144 blocks

## ⚙️ Configuration
- Grant Amount: 1000 STX
- Cooldown Period: 144 blocks
- Roles: Admin (1), Validator (2)

## 🔒 Security
- Role-based access control
- Cooldown periods
- Treasury balance checks
```


