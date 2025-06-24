# 🌊 Tradewave - Trade DAO for SMEs

> **Empowering small businesses through decentralized trade and insurance** 🚢

Tradewave is a revolutionary smart contract platform built on Stacks that enables small and medium enterprises (SMEs) to trade goods and collectively insure their shipments through a decentralized autonomous organization (DAO).

## 🎯 Features

- **🏢 Business Registration**: Register your business on the platform
- **📦 Shipment Management**: Create and track shipments with insurance
- **📋 Trade Agreements**: Establish formal trade terms between parties  
- **🛡️ Collective Insurance**: Pool-based insurance system for shipment protection
- **⭐ Reputation System**: Build trust through successful trades
- **💰 Claims Processing**: File and resolve insurance claims
- **📊 Analytics**: Track platform statistics and member activity

## 🚀 Getting Started

### Prerequisites

- [Clarinet](https://github.com/hirosystems/clarinet) installed
- Stacks wallet for testing

### Installation

1. Clone this repository
2. Navigate to the project directory
3. Run Clarinet commands to interact with the contract

```bash
clarinet console
```

## 📖 Usage Guide

### 1. Register as a Member 👥

Before using Tradewave, businesses must register:

```clarity
(contract-call? .Tradewave register-member "My Business Name")
```

### 2. Create a Shipment 📦

Create a new shipment with insurance:

```clarity
(contract-call? .Tradewave create-shipment 
    'ST2RECEIVER-ADDRESS
    "Electronics shipment" 
    u1000000  ;; value in microSTX
    u50000    ;; insurance amount
    "abc123hash")
```

### 3. Establish Trade Agreement 🤝

Create formal trade terms:

```clarity
(contract-call? .Tradewave create-trade-agreement 
    u1 ;; shipment-id
    "Payment on delivery, 30-day warranty")
```

### 4. Update Shipment Status 🔄

Track shipment progress:

```clarity
(contract-call? .Tradewave update-shipment-status u1 "in-transit")
(contract-call? .Tradewave update-shipment-status u1 "delivered")
```

### 5. File Insurance Claims 🛡️

If something goes wrong:

```clarity
(contract-call? .Tradewave file-insurance-claim 
    u1 ;; shipment-id
    u25000 ;; claim amount
    "Package damaged during transit")
```

## 🔍 Read-Only Functions

Query contract data without transactions:

```clarity
;; Get member information
(contract-call? .Tradewave get-member 'ST1MEMBER-ADDRESS)

;; Get shipment details
(contract-call? .Tradewave get-shipment u1)

;; Check insurance pool balance
(contract-call? .Tradewave get-insurance-pool-balance)

;; Get platform statistics
(contract-call? .Tradewave get-contract-stats)
```

## 💡 How It Works

1. **Registration**: Businesses register with their company name
2. **Shipment Creation**: Sender creates shipment and pays insurance premium
3. **Agreement**: Both parties agree to trade terms
4. **Tracking**: Shipment status is updated throughout journey
5. **Completion**: Successful delivery increases reputation and returns insurance
6. **Claims**: Failed shipments can file insurance claims from the collective pool

## 🏗️ Contract Architecture

- **Members Map**: Stores business information and reputation
- **Shipments Map**: Tracks all shipment details and status
- **Trade Agreements**: Formal terms between trading parties
- **Insurance Claims**: Claim filing and resolution system
- **Insurance Pool**: Collective fund for covering losses

## 🔒 Security Features

- Member-only access to core functions
- Authorization checks for shipment operations
- Time-based claim expiration
- Owner-controlled claim resolution
- Reputation-based trust system

## 🌟 Benefits for SMEs

- **Reduced Risk**: Collective insurance reduces individual exposure
- **Trust Building**: Reputation system builds trading confidence  
- **Cost Effective**: Shared insurance costs vs individual policies
- **Transparency**: Blockchain-based tracking and verification
- **Global Reach**: Trade with businesses worldwide

## 📊 Platform Statistics

Track key metrics:
- Total registered members
- Insurance pool balance
- Number of shipments processed
- Claims resolution rate

## 🤝 Contributing

We welcome contributions! Please feel free to submit issues and pull requests.

## 📄 License

This project is open source and available under the MIT License.

---

**Built with ❤️ for the SME community on Stacks blockchain** 🚀

