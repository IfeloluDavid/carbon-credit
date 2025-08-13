# Carbon Credit - Smart Contract Documentation

## Overview
Tokenized carbon offset marketplace with multi-verifier validation, retirement certificates, and transparent impact tracking.

## Key Features
- Multi-verifier project validation
- Marketplace for credit trading
- Retirement certificates with serial numbers
- Impact tracking per user
- Vintage year enforcement

## Core Functions

### Project Management
- `create-project`: Register carbon project
- `verify-project`: Verifier validation
- `list-credits`: Create marketplace listing
- `buy-credits`: Purchase from marketplace
- `retire-credits`: Permanent retirement with certificate
- `transfer-credits`: P2P transfers
- `cancel-listing`: Remove marketplace listing

### Admin Functions
- `add-verifier`: Authorize verifiers
- `set-marketplace-fee`: Adjust fees
- `toggle-emergency-pause`: Emergency control

## Usage Flow
```clarity
;; Create project
(contract-call? .carbon-credit create-project 
    u"Amazon Reforestation" u"Brazil" "reforestation" u2024 u10000 u50000000)

;; Verify project (3 verifiers needed)
(contract-call? .carbon-credit verify-project u1 u"Verified methodology")

;; List credits
(contract-call? .carbon-credit list-credits u1 u100 u60000000 u1440)

;; Buy credits
(contract-call? .carbon-credit buy-credits u1 u50)

;; Retire for offset
(contract-call? .carbon-credit retire-credits u1 u50 u"Company net-zero commitment")
```

## Security
- Verification threshold (3 verifiers)
- Vintage year validation
- Serial number generation
- Emergency pause
- Balance tracking
