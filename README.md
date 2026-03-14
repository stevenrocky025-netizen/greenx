
Goals:
- Mint unique, non-fungible “credit certificates” representing reforestation impact (measured in metric tonnes of CO₂e).
- Allow owners to transfer, list, and sell credits for STX.
- Enable retirement of credits to permanently remove them from circulation.
- Keep the design simple, with no cross-contract calls or traits.

Key features:
- Verifier-gated minting: only approved verifiers can mint new credits.
- Transparent marketplace: owners can list credits for a fixed price; buyers purchase with STX.
- Platform fee: a configurable fee in basis points is taken on each sale.
- Clean read-only queries for state inspection.

Security model:
- An administrator (set once via `initialize-admin`) manages verifiers and platform fee settings.
- Credits are non-transferable once retired and cannot be listed for sale.
- STX transfers use `stx-transfer?` to move funds atomically on purchase.

Development
- Contracts live under `contracts/` and are checked with `clarinet check`.
- No external traits or cross-contract calls are used.

Commands
- Create contract scaffold: `clarinet contract new greenx-market`
- Typecheck: `clarinet check`

Docs
- See `/docs` for PR templates and commit messages.
