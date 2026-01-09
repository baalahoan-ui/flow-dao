FlowDAO is a Clarity smart contract project that manages community water distribution schedules on-chain. It lets a cooperative of farmers coordinate irrigation by:

- Registering members (farmers)
- Defining water “slots” (time windows) in a repeating rotation
- Assigning slots to farmers
- Rotating the current slot automatically by block height
- Staking for governance and voting on schedule adjustments

No cross-contract calls or traits are used.

## Concepts

- Slot: A numbered time window with a duration (in blocks) and an assigned farmer.
- Rotation: A circular sequence of slots; when a slot’s duration elapses, the next slot becomes active.
- Membership: Farmers register to participate; admin can deactivate/reactivate members.
- Governance: Members who stake STX can create proposals and vote to adjust slot durations.

## Project Structure

- contracts/flow-dao.clar — Core contract (200+ lines)
- Clarinet.toml — Clarinet project config
- package.json — NPM scripts for Clarinet
- docs/ — PR/title/commit templates

## Getting Started

Prerequisites: Clarinet installed.

Commands:
- Install deps: `npm install`
- Syntax check: `clarinet check`
- Console: `clarinet console`

## Interacting (examples)

In the Clarinet console:

- Register a farmer:
  `(contract-call? .flow-dao register-farmer u0 "Farmer A")`

- Create a slot (admin only):
  `(contract-call? .flow-dao create-slot u600)` ; duration 600 blocks

- Assign a slot to a farmer (admin):
  `(contract-call? .flow-dao assign-slot u1 'ST123...XYZ)`

- Advance rotation when due:
  `(contract-call? .flow-dao rotate-now)`

- Stake for governance:
  `(contract-call? .flow-dao stake u1000000)` ; stake 1 STX (1_000_000 uSTX)

- Propose to change slot duration:
  `(contract-call? .flow-dao propose-update-duration u1 u900 "Extend to 900 blocks")`

- Vote on a proposal:
  `(contract-call? .flow-dao vote u1 true)`

- Finalize a proposal (applies change on success):
  `(contract-call? .flow-dao finalize-proposal u1)`

## Notes

- Time is measured in blocks; durations are integers (uint).
- Admin defaults to the contract owner; can be updated.
- All state is on-chain; no external dependencies.

## License

MIT