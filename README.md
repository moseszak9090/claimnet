ClaimNet is a simple on-chain DAO that verifies healthcare insurance claims. Members submit, review, and vote to approve or reject claims. A claim is approved only if it reaches quorum and passes the majority threshold within a voting window.

Key properties
- No cross-contract calls or traits
- One contract in Clarity
- Clean, minimal implementation with strong type-safety

Core concepts
- Member registry: Admin adds/removes DAO members.
- Claim lifecycle: draft -> submitted -> voting -> approved/rejected -> settled.
- Voting rules: configurable quorum, pass threshold, and voting period (in blocks).
- Deposits and penalties: optional per-claim deposit from submitter to discourage spam; slashed on rejection, refunded on approval/withdrawal.
- Evidence: submitters attach text evidence; reviewers can attach notes.

Actors
- Contract owner (deployer): bootstraps DAO configuration and can manage membership and parameters.
- Member: can submit claims and vote.
- Anyone: can read state.

Workflow
1) Owner sets DAO parameters.
2) Owner adds initial members.
3) A member opens a claim (draft) and optionally posts a deposit.
4) The member submits the claim to start the voting period.
5) Members cast votes (approve/reject) once each per claim.
6) Anyone can finalize the claim after the voting period ends.
7) Submitter can settle approved claims and withdraw deposits; if rejected, deposit may be slashed.

Parameters
- quorum: minimum number of votes required.
- pass-threshold: minimum approvals (as count) required to pass.
- voting-period: duration in blocks from submission to finalize.
- min-deposit: minimum uSTX deposit per claim.
- slash-on-reject: if true, rejected claims forfeit deposit to the DAO treasury.

Limits
- No tokens are minted or transferred automatically beyond deposits tracked by the contract.
- No external calls; no traits.

Development
- Built with Clarinet.
- Single contract: `contracts/claimnet.clar`.

Testing locally
- clarinet check

Project structure
- Clarinet.toml: Clarinet config
- package.json: scripts for Clarinet
- contracts/claimnet.clar: main contract
- settings/: network configs
- tests/: test stubs
- docs/: GitHub PR assets

Security notes
- Keep owner keys secure.
- Review thresholds and parameters carefully.
- All state is public; do not upload PHI.
