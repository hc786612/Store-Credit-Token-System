# Store Credit Token System
A decentralized store credit system built on Stacks blockchain that allows vendors to issue tradeable store credits as fungible tokens. Customers can redeem, transfer, and trade these credits across the platform.

## ✨ Features

- 🏬 **Vendor Registration**: Businesses can register and issue store credits
- 💰 **Credit Issuance**: Issue time-limited store credits to customers
- 🔄 **Credit Trading**: Transfer credits between users
- ⚡ **Batch Operations**: Issue credits to multiple recipients efficiently
- 🛡️ **Security Controls**: Access control, input validation, and expiry management
- 📊 **Analytics**: Track redemption patterns and platform statistics

## 🚀 Quick Start

### Prerequisites
- Clarinet CLI installed
- Node.js for testing

### Installation

```bash
git clone <repository-url>
cd store-credit-token-system
```

### Running Tests

```bash
clarinet test
```

### Deploy Contract

```bash
clarinet deploy
```

## 🔧 Core Functions

### For Vendors
- `register-vendor` - Register as a credit-issuing vendor
- `issue-credit` - Issue credits to customers with expiry
- `batch-issue-credits` - Issue credits to multiple recipients

### For Customers
- `redeem-credit` - Redeem credits at vendor stores
- `transfer-credit` - Transfer credits to other users
- `get-balance` - Check token balance

### For Platform
- `update-vendor-status` - Enable/disable vendors (admin only)
- `set-platform-fee` - Adjust platform fees (admin only)

## 🛡️ Security Features

- ✅ **Access Control**: Vendor-only credit issuance
- ✅ **Input Validation**: Amount and parameter checks
- ✅ **Expiry Management**: Time-limited credits
- ✅ **Balance Verification**: Prevents overdrafts
- ✅ **Platform Fees**: Built-in fee mechanism

## ⚡ Optimizations

- **Batch Processing**: Issue multiple credits in single transaction
- **Efficient Storage**: Optimized data structures for gas efficiency
- **Metadata Tracking**: Separate metadata storage for analytics

## 🧪 Test Coverage

- ✅ Vendor registration and validation
- ✅ Credit issuance and redemption flows
- ✅ Transfer functionality
- ✅ Security and access control
- ✅ Edge cases and error handling
- ✅ Batch operations

## 🖥️ Suggested UI Features

### 📊 Vendor Dashboard
- Real-time credit issuance analytics
- Customer redemption patterns
- Revenue tracking and reporting
- Bulk credit management interface

### 🛒 Customer Portal
- Credit balance overview across all vendors
- Transfer credits to friends/family
- Redemption history and analytics
- Marketplace for credit trading

### 🔍 Credit Explorer
- Browse available store credits
- Compare vendor redemption rates
- Track credit expiry dates
- Social trading features

## 📱 Usage Examples

### Register as Vendor
```clarity
(contract-call? .Store-Credit-Token-System register-vendor "My Store" u5000)
```

### Issue Credits
```clarity
(contract-call? .Store-Credit-Token-System issue-credit 'SP2J6ZY48GV1EZ5V2V5RB9MP66SW86PYKKNRV9EJ7 u1000 u144)
```

### Redeem Credits
```clarity
(contract-call? .Store-Credit-Token-System redeem-credit 'SP1HTBVD3JG9C05J7HBJTHGR0GGW7KXW28M5JS8QE u500)
```

## 🔄 Development Workflow

1. **Smart Contract**: Modify `contracts/Store-Credit-Token-System.clar`
2. **Testing**: Add tests in `tests/Store-Credit-Token-System_test.js`
3. **Validation**: Run `clarinet check` for syntax validation
4. **Testing**: Execute `clarinet test` for comprehensive testing

## 🐛 Known Issues & Fixes

- ✅ **Fixed**: Block height references updated to `stacks-block-height`
- ✅ **Fixed**: Proper error handling for expired credits
- ✅ **Fixed**: Platform fee calculation precision
- ✅ **Enhanced**: Batch operation gas optimization

## 🤝 Contributing

1. Fork the repository
2. Create feature branch
3. Add comprehensive tests
4. Submit pull request with detailed description

## 📄 License

MIT License - see LICENSE file for details

---
