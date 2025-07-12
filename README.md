# Medical Equipment Donation Tracker
A Clarity smart contract for transparently tracking medical equipment donations on the Stacks blockchain.

## 🎯 Purpose

This contract enables:
- Recording medical equipment donations
- Tracking donation status
- Verifying recipient delivery
- Maintaining donation history

## 🔧 Features

- Register new donations with equipment type, quantity, and recipient
- Update donation status (pending/in-transit/received/delivered)
- Query donation details by ID
- Track donor contribution counts
- Admin controls for oversight

## 📝 Contract Functions

### Public Functions
- `initialize-contract`: Set contract administrator
- `register-donation`: Record new equipment donation
- `update-donation-status`: Update delivery status

### Read-Only Functions
- `get-donation`: Retrieve donation details by ID
- `get-donor-donation-count`: Get total donations by donor
- `get-donation-by-recipient`: Filter donations by recipient
- `get-donation-by-donor`: Filter donations by donor

## 🚀 Usage

1. Deploy contract using Clarinet
2. Initialize contract with admin address
3. Register donations using `register-donation`
4. Track status with `update-donation-status`
5. Query donation info using read functions

## 🔐 Security

- Only admin can initialize contract
- Status updates restricted to admin and recipient
- Donation IDs are unique and validated
```
