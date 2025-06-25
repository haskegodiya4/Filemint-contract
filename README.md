# 🗂️ Filemint - Decentralized File Backup Rewards

> 💰 Token incentives for distributed storage with proof-of-storage validation

## 📋 Overview

Filemint is a Clarity smart contract that creates a decentralized file backup system where storage providers are rewarded with tokens for storing files and providing proof of storage. File owners can submit files for backup and storage providers compete to store them while earning rewards.

## ✨ Features

- 🔐 **Decentralized Storage**: Distribute files across multiple storage providers
- 💎 **Token Rewards**: Earn FILEMINT tokens for providing storage services  
- 🛡️ **Proof of Storage**: Regular validation ensures files are actually stored
- 📊 **Reputation System**: Build reputation through reliable storage provision
- ⏰ **Time-based Rewards**: Earn rewards based on storage duration
- 🔒 **Staking Mechanism**: Providers must stake tokens to participate

## 🚀 Getting Started

### Prerequisites

- [Clarinet](https://github.com/hirosystems/clarinet) installed
- Basic understanding of Clarity smart contracts

### Installation

1. Clone this repository
2. Navigate to the project directory
3. Run Clarinet commands to interact with the contract

```bash
clarinet console
```

## 📖 Usage Guide

### For Storage Providers

#### 1. Register as Storage Provider 🏪
```clarity
(contract-call? .Filemint register-storage-provider u5000)
```
- Stake minimum 1000 FILEMINT tokens
- Becomes eligible to store files and earn rewards

#### 2. Backup Files 💾
```clarity
(contract-call? .Filemint backup-file 0x1234... 0xabcd...)
```
- Store files submitted by users
- Provide backup hash as proof of storage

#### 3. Submit Proof of Storage 📋
```clarity
(contract-call? .Filemint submit-proof-of-storage 0x1234... 0xproof...)
```
- Required every ~12 hours (72 blocks)
- Maintains eligibility for rewards

#### 4. Claim Rewards 💰
```clarity
(contract-call? .Filemint claim-storage-rewards 0x1234...)
```
- Claim accumulated storage rewards
- Rewards calculated per block stored

