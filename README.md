# 🏛️ Local Municipal Bond Platform

A decentralized platform for small municipalities to issue transparent bonds on the Stacks blockchain with automated payment streams.

## 🌟 Features

- 💰 **Issue Municipal Bonds** - Municipalities can create bonds with custom terms
- 🛒 **Purchase Bonds** - Investors can buy bonds with STX
- 📅 **Periodic Payments** - Automated interest payments to bondholders
- 🔍 **Transparent Tracking** - All bond data and payments are on-chain
- ⏰ **Maturity Management** - Bonds can be redeemed at maturity
- 👥 **Multi-holder Support** - Track multiple bondholders per bond

## 🚀 Quick Start

### Deploy Contract

```bash
clarinet deploy
```

### Issue a Bond (Municipality Only)

```clarity
(contract-call? .Local-Municipal-Bond-Platform issue-bond 
  u1000000 ;; face value (10 STX)
  u500     ;; interest rate (5%)
  u52560   ;; maturity blocks (~1 year)
  u100     ;; total supply
  u4380)   ;; payment interval (~1 month)
```

### Purchase Bonds

```clarity
(contract-call? .Local-Municipal-Bond-Platform purchase-bond 
  u1  ;; bond ID
  u5) ;; amount to purchase
```

### Make Interest Payments (Issuer Only)

```clarity
(contract-call? .Local-Municipal-Bond-Platform make-payment u1)
```

### Claim Interest Payments

```clarity
(contract-call? .Local-Municipal-Bond-Platform claim-payment u1)
```

### Redeem at Maturity

```clarity
(contract-call? .Local-Municipal-Bond-Platform redeem-bond u1)
```

## 📊 Read-Only Functions

### Get Bond Information

```clarity
(contract-call? .Local-Municipal-Bond-Platform get-bond-info u1)
```

### Check Holdings

```clarity
(contract-call? .Local-Municipal-Bond-Platform get-bond-holdings u1 'SP1ABC...)
```

### Calculate Interest

```clarity
(contract-call? .Local-Municipal-Bond-Platform calculate-interest u1 u5)
```

### Check Maturity Status

```clarity
(contract-call? .Local-Municipal-Bond-Platform is-bond-matured u1)
```

## 🔧 Contract Structure

### Bond Properties
- `issuer` - Municipality that issued the bond
- `face-value` - Value per bond unit (in microSTX)
- `interest-rate` - Annual interest rate (basis points, e.g., 500 = 5%)
- `maturity-block` - Block height when bond matures
- `total-supply` - Total bonds available
- `remaining-supply` - Bonds still available for purchase
- `payment-interval` - Blocks between interest payments
- `last-payment-block` - Last payment made block height
- `is-active` - Whether bond is currently active

## 🛡️ Security Features

- Only contract owner can issue bonds
- Only bond issuers can make payments
- Automated STX transfers for purchases and redemptions
- Bond maturity enforcement
- Holdings tracking per investor

## 📈 Use Cases

- 🏗️ **Infrastructure Projects** - Fund local road, bridge, or utility improvements
- 🎓 **School Bonds** - Finance educational facility construction
- 🌳 **Green Bonds** - Support environmental and sustainability projects
- 🚰 **Utility Bonds** - Upgrade water, sewer, or electrical systems

## 🧪 Testing

Run the test suite:

```bash
clarinet test
```

## 📝 Error Codes

- `u100` - Owner only operation
- `u101` - Bond not found
- `u102` - Insufficient funds
- `u103` - Bond not active
- `u104` - Bond already matured
- `u105` - Bond not yet matured
- `u106` - Invalid amount

## 🤝 Contributing

1. Fork the repository
2. Create your feature branch
3. Commit your changes
4. Push to the branch
5. Create a Pull Request

## 📜 License

MIT License - see LICENSE file for details
