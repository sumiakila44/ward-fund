WardFund is a simple on-chain registry for tracking public-aid allocations and disbursements per ward. It prioritizes transparency and accountability without handling token transfers. All budgets, requests, approvals, and executions are recorded on-chain for public audit.

Key properties:
- Single contract, no traits or cross-contract calls
- Deterministic bookkeeping only (no token custody)
- Clear roles: contract owner and ward leads
- Explicit statuses for requests: pending, approved, executed, cancelled, rejected

## Core Concepts

- Ward
  - Identified by an auto-incremented `ward-id`
  - Has metadata (name, lead principal, active flag)
  - Tracks allocated vs. spent funds

- Allocation
  - Owner allocates or revokes budget per ward
  - Provides the envelope from which disbursements are approved

- Disbursement Request
  - Created by the ward lead (or owner) to propose an aid payment
  - Approved by the owner
  - Executed by the ward lead (or owner) and recorded as spent

Note: This contract does not transfer assets; it records intended financial flows for transparency.

## Roles

- Owner: Deploying principal; can register wards, allocate funds, approve/reject requests, toggle active state
- Ward Lead: Operates a specific ward; can submit and execute requests for their ward

## Status Lifecycle

1. pending → approved → executed
2. pending → cancelled (by creator)
3. pending → rejected (by owner)

## Contract Summary

- Register wards with metadata and lifecycle controls
- Allocate budgets and track spending per ward
- Submit, approve, execute, cancel, and reject requests
- Query helpers for ward and request information

## Development

- Requirements: Clarinet
- Project layout:
  - `contracts/ward-fund.clar`: core smart contract (200+ LOC)
  - `Clarinet.toml`: project configuration
  - `package.json`: npm scripts and Clarinet runner
  - `docs/`: PR templates and commit message

## Commands

- Create new contract (already scaffolded):
  ```sh
  clarinet contract new ward-fund
  ```
- Type-check contracts:
  ```sh
  clarinet check
  ```

## Testing Approach

This project ships with Clarinet defaults. Extend with unit tests in `tests/` that call public entrypoints and assert request state transitions and budget invariants.

## Security Considerations

- Bookkeeping only; no asset custody reduces attack surface
- All critical actions gated by owner or ward-lead checks
- Numeric operations use Clarity `uint` and explicit bounds checking

## License

MIT
