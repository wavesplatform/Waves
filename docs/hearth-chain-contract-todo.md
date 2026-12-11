# Hearth Chain contract TODO

See the [implementation notes](notes/hearth-chain-contract.md) for the contract, signing formats, fixtures, and verification commands.

## Deployment and acceptance

- [ ] Choose the target network, activation plan for Ride V10 and Work Boost, registry address, deployment and upgrade authorities, initial allowlists, and Cred bootstrap recipient and supply.
- [ ] Decide whether public-network Work Boost activation requires a multisig or timelocked script upgrade, or a frozen registry script.
- [ ] Confirm the real quote producer implements the [Waves challenge format](notes/hearth-chain-contract.md#startboost). Verify a freshly bound TDX quote with matching Intel collateral during a common validity window on the target network.
- [ ] Compile and estimate the registry against the target network’s activated features and limits. Verify retries in the relayer and payout client.
- [ ] Confirm the acceptance criteria on [PR #4165](https://github.com/wavesplatform/Waves/pull/4165) and run the acceptance pass.
- [ ] After deployment, record the script hash, Cred asset ID, authorities, and initial state.

## Policy and economics

- [ ] Decide whether to accept TCB statuses beyond `UpToDate`, including `SWHardeningNeeded` with permitted advisories and `OutOfDate` on testnet.
- [ ] Quantify the advantage of settling work late in a period, when the generator can already see hit sources for the first blocks of the next period. Decide whether to retain next-period weighting or add a period of lag.
- [ ] Model the cost of obtaining a full boost when the same actor controls the client, operator, beneficiary, and dominant stake. Compare it with the one-quarter-of-stake bound.
- [ ] Decide whether to add `bindApiKey`.

## Implementation and verification

- [ ] Feed ride-runner the current and next committees, or document its Hearth callable limitation in the API documentation.
- [ ] Benchmark `generationPeriod`, `isCommittedGenerator`, and `ed25519Verify` against their assigned Ride costs. Measure fresh certificate and CRL inputs before changing DCAP costs.
- [ ] Run the `ride-js-bundle` tests and the `node-it` suites.
