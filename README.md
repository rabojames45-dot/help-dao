
Core ideas
- Members contribute STX into the DAO treasury via the contract.
- Anyone can propose a time-bound emergency payout to a recipient.
- Members vote with weight proportional to their contributed stake.
- If quorum and approval thresholds are met after the voting period, a payout can be executed.
- Admin can tune parameters and pause the system in extreme cases.

Contract constraints
- Single .clar contract; no traits and no cross-contract calls.
- Uses only built-in Clarity primitives and STX transfers.

Key parameters
- min-contribution: minimum uSTX to gain membership.
- vote-period: number of blocks a proposal remains open.
- quorum-percent: minimum percent of total member stake that must participate.
- pass-percent: percent of participating votes that must be “yes”.

Lifecycle
1) contribute(amount): Transfer STX to the contract and record stake.
2) create-proposal(...): Open a proposal with recipient, amount, and duration.
3) vote(proposal-id, choice): Members vote once; weight = member stake.
4) finalize(proposal-id): Marks the proposal as passed or failed after deadline.
5) execute-payout(proposal-id): Sends STX to recipient if proposal passed and treasury has funds.

Safety controls
- pause/unpause: Admin pause switch blocks mutating calls.
- cancel: Proposer or admin can cancel before end block if needed.
- treasury tracked internally and only decreases on successful executions.

Develop
- Create contract scaffold: `clarinet contract new help-dao`
- Check syntax: `clarinet check`
- Run tests (optional): `npm test` (provided by Clarinet scaffolding if used)

Project structure
- Clarinet.toml, package.json – Clarinet/Node project config
- contracts/help-dao.clar – The DAO contract (single contract)
- docs/ – PR artifacts

Notes
- All timestamps use block heights; all STX are uSTX (micro-STX).
- Keep proposals sized within string limits (see contract types).
