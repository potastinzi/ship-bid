
This project is intentionally minimal: one contract, no cross-contract calls, and no trait usage. It focuses on core auction mechanics and clean, understandable logic.

## Features
- Create freight auctions with cargo metadata, reserve price, and expiry height.
- Carriers place/update/cancel bids while the auction is open.
- Shipper awards a winner at any time before expiry.
- Anyone can close an expired auction; if reserve is met, the best bid wins automatically.
- Read-only getters for auctions, bids, and best-bid state.

Note: This contract manages auction state only. It does not transfer STX or assets.

## Data Model
- Auctions map: stores cargo/job metadata, reserve price, status, bid counts, and best bid snapshot.
- Bids map: stores each bidder’s current price per auction.
- Global counter `next-auction-id` for unique auction identifiers.

## Status Codes
- `u0` Open
- `u1` Closed (expired without award)
- `u2` Canceled
- `u3` Awarded

## Errors (examples)
- `u100` Not found
- `u101` Unauthorized
- `u102` Invalid input
- `u103` Auction closed
- `u108` Already awarded
- `u109` Reserve not met

## Public Entry Points (summary)
- `create-auction(title, origin, destination, weight-kg, reserve-ustx, expiry)` → `ok auction-id`
- `place-bid(auction-id, price-ustx)` → `ok true`
- `update-bid(auction-id, new-price-ustx)` → `ok true`
- `cancel-bid(auction-id)` → `ok true`
- `select-winner(auction-id, bidder)` → `ok true`
- `close-auction(auction-id)` → `ok true`

## Read-only Functions
- `get-auction(id)` → optional auction tuple
- `get-bid(id, bidder)` → optional bid tuple
- `get-best-bid(id)` → optional tuple `(bidder, price-ustx)`
- `get-next-auction-id()` → `uint`
- `is-open(id)` → `bool`

## Development

### Prerequisites
- Clarinet installed

### Commands
From the project root `ship-bid`:

- Create a new contract scaffold (already done here):
  ```
  clarinet contract new ship-bid
  ```
- Lint/type-check Clarity contracts:
  ```
  clarinet check
  ```
- Run tests (if any are added later):
  ```
  clarinet test
  ```

## Notes
- All time-based logic uses `block-height` and provided expiry heights.
- No traits or cross-contract calls are used.
- Extend as needed for escrow, payments, or dispute resolution in separate, compatible contracts.
