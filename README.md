
## Overview

NutriAid is a blockchain-based registry and tracking system for nutrition aid programs. It enables transparent registration of aid organizations, structured program definitions, beneficiary enrollment, and verifiable distribution of aid packages. The system focuses on traceability, accountability, and impact measurement while keeping the implementation simple and clean.

## Architecture

NutriAid consists of two smart contracts:

1. Aid Registry (`aid-registry.clar`)
   - Registers aid organizations and their programs
   - Manages program metadata, eligibility rules, and status
   - Tracks program capacity and distribution limits
   - Provides read-only analytics for oversight

2. Distribution Tracker (`distribution-tracker.clar`)
   - Enrolls beneficiaries and manages their aid entitlements
   - Records distributions and consumption histories
   - Computes impact metrics (coverage, frequency, nutrition score)
   - Enforces program rules like per-period caps and expirations

No cross-contract calls are used; each contract is self-contained, and data mirroring is minimized to essentials.

## Key Concepts

- Organizations: Registered principals authorized to operate programs
- Programs: Structured aid initiatives with defined goals and rules
- Beneficiaries: Recipients enrolled in specific programs
- Distributions: Logged aid deliveries with metadata for traceability
- Impact Metrics: Aggregated stats like total aid delivered, unique beneficiaries, and nutrition value

## Roles
- Contract Owner: Full administrative control
- Admins: Delegated authorities for oversight tasks
- Organizations: Manage their own programs and distributions
- Public: Read-only access to registry and statistics

## Features
- Program registration and lifecycle management
- Beneficiary enrollment with basic eligibility checks
- Fair distribution constraints (per-beneficiary and per-period caps)
- Transparent, on-chain audit trail for all distributions
- Analytics endpoints for monitoring and reporting

## Quick Start

Prerequisites:
- Clarinet installed
- Basic familiarity with Clarity smart contracts

Commands:
```bash
clarinet check
clarinet test
```

Deployment Order:
1. Deploy `aid-registry` (optional dependency-free)
2. Deploy `distribution-tracker`

## Security Considerations
- Strict authorization checks for state-changing operations
- Input validation for all parameters
- Read-only functions for sensitive data exposure
- No usage of traits or cross-contract calls to keep attack surface minimal

## Roadmap
- Extended eligibility rules (age, location, vulnerability index)
- Role scoping per-organization admins
- Advanced impact dashboards and export formats
- Optional cryptographic proofs for off-chain verification

## License
MIT
