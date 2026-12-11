# Hearth Chain contract TODO

Build order: collateral registration and validation, `StartBoost`, reserve/settle/withdraw, then native WAVES staking. The checklist uses `hearth-node-jvm` at `04956b2e6` as a behavioral reference. Confirm the intended design before fixing the contract interface, asset model, or trust assumptions.

The local prototype implements all four stages. The Hearth suite exercises the synthetic end-to-end flow and the collateral and ledger regressions. A smoke test of the built Scala.js V10 metadata exports passed on JDK 17. See [Hearth implementation notes](notes/hearth-chain-contract.md) for the test setup and benchmark results.

## 1. Scope and feasibility

### Scope against the JVM reference

- **Registration comes first.** `StartBoost` checks the beneficiary's next-period generator commitment, a recent Waves block VRF bound to the quote, approved OS measurements and dstack MR configuration, TCB status, quote signatures, and collateral validity. It records the enclave signing key, operator, and beneficiary for the next period. Reserve accepts operators with a current- or next-period registration. Settlement additionally checks that the beneficiary is committed in the settlement period. Preserve these dependencies if the Waves dApp consumes Hearth registrations.
- **Keep escrow on Waves for the first slice.** Reserve accepts the registry’s Cred asset and tracks each client’s reservation per operator. Settlement moves a signed cumulative counter up to reserved minus withdrawn. Withdrawal is client-initiated, remains settleable until the period-after-next boundary, and can pay out even if the miner stops registering. Waves has no automatic dApp invocation at a height boundary, so a provisional port should let anyone trigger the matured payout while always paying the recorded client.
- **Prototype economics.** Issue Cred from the registry with an explicit bootstrap supply. Credit the growth of the settlement counter's floored 30% share to the operator and track the growth of its floored 60% share as work. Keep the remainder reserved as retired in the dApp, with no payout route to it. The prototype leaves the verifier pool, leasing, Hearth balance migration, and historical consensus exceptions out of scope.

### Prototype configuration

- **Registration and periods.** Use native Waves generation periods through the Ride V10 `generationPeriod` function. `startBoost` requires the beneficiary to be a native committed generator of the next period and `settle` of the current one, read through `isCommittedGenerator`, as Hearth requires `committedGenerators` membership.
- **Identity.** Keep the Waves client, Waves operator, Ed25519 enclave key and Waves beneficiary separate. Bind the quote to the registry address, operator, beneficiary, period and recent Waves block VRF. The prototype accepts `UpToDate` TCB status and allowlisted OS measurements, compose hashes, and KMS IDs.
- **Assets and authority.** The registry issues the single Cred asset used for escrow. Native WAVES stake is tracked independently. The dApp account calls `setup` once, which stores the DCAP root certificate and the three StartBoost allowlists and issues the initial Cred supply, and can still upgrade the script. It can replace the three allowlists atomically through `updateBoostPolicy(os, compose, kms)`. Once `hearth-registry-address` names the dApp, that upgrade authority also controls the work entries consensus reads, so it is a consensus authority. The verifier restricts ordinary outgoing transactions so transfers use the callable ledgers.

### Verification and invoke limits

| Path | Finding |
| --- | --- |
| TDX/DCAP primitives | Ride V10 verifies the quote and registered Intel collateral on the JVM. `verifyTdxQuote` returns the named `TdxQuoteReport` with `reportData`, `mrTd`, `rtmr0`, `rtmr1`, `rtmr2`, and `mrConfigId`. |
| Evidence transport | Protobuf invoke data is limited to **5,120 bytes**. Upload quotes and collateral through binary Data entries. Pass the quote’s source and key and the original MR config document (up to 1,024 bytes) to `startBoost`. A full policy has 96 entries of 32 bytes. With the bundled Intel root and a 35-character recipient address, a protobuf `setup` invoke without payments uses 4,323 bytes. |
| Settlement signatures | Ride V10 `ed25519Verify` validates the raw enclave key and signature directly. The dApp accepts batches of 1 to 16 distinct clients. Each entry is the 26-byte Waves client address followed by its signed nonnegative cumulative amount as an eight-byte big-endian integer. |

### Inputs for any future deployment

- [ ] Confirm the target network and V10 activation, deployment and upgrade authority, StartBoost allowlists, Cred bootstrap recipient and supply, feature 29 activation and `hearth-registry-address`. Periods and commitments are the network's native generation periods and committee.
- [ ] Confirm that the real quote producer can use the Waves challenge protocol below. Obtain a quote and a complete matching Intel collateral set with a common validation window for live verification.

## 2. Collateral registration and validation

Register the Intel Root CA CRL, PCK CA issuer chain, PCK CRL, TCB Signing issuer chain, TCB Info by FMSPC, and QE Identity. `setup` stores the DER root certificate once (the Intel SGX Root CA on a real network, a synthetic root on the private node), and every collateral callable fails until it has run. Anyone can submit updates that pass validation against that root and the current registry.

### Ride additions

| Function | Responsibility |
| --- | --- |
| `validateX509Crl(crlDer: ByteVector, issuerCertDer: ByteVector, at: Int): (BigInt, Int, Int)` | Implemented in Ride V10 for full, unscoped P-256 CRLs. Validate the DER CRL signature, issuer identity and validity window. Require a nonnegative CRL Number and `nextUpdate`. Return the authenticated CRL Number, expiry, and `thisUpdate` in milliseconds. The contract supplies the pinned root certificate or the PCK issuer certificate resolved through a validated chain. [RFC 5280 CRL Number](https://www.rfc-editor.org/rfc/rfc5280.html#section-5.2.3) |
| `dcapIssuerRole(certDer: ByteVector): String` | Implemented in Ride V10. Classify the DER certificate as an Intel PCK Platform CA, PCK Processor CA, or TCB signer using its subject, P-256 key, basic constraints and key usage. This identifies a profile. The registry authenticates the certificate with PKIX before storing it. |
| `parseDcapCollateralMetadata(kind: Int, signedBody: ByteVector): (ByteVector, Int, Int, Int)` | Implemented in Ride V10 for TDX TCB Info V3 (kind 0) and TD QE Identity V2 (kind 1). Parse the exact UTF-8 JSON object covered by the PCS signature. Return FMSPC (six bytes for TCB Info, empty for QE Identity), evaluation data number, issue time and expiry in milliseconds. Reject unknown kinds, ambiguous JSON such as duplicate fields, malformed fields, and unsupported profiles. The dApp verifies the same bytes with `p256Verify` and supplies the signature separately as raw 64-byte r‖s. |

Ride V10 `validateCertificateChainOffline` checks the supplied full CRLs offline, in leaf-to-root order, and enforces their exact signed validity windows at `lastBlock.timestamp`. `validateCertificateChain` retains the upstream Intel SGX root requirement. The issuer callable enforces authorized certificate profiles and validates each direct issuer certificate against the stored DER root and active root CRL. PCK certificates are stored by role and SHA-256 of the raw 64-byte X‖Y public key. PCS signatures are stored by body digest and SHA-256 of the DER signing certificate, so an unchanged body can acquire another authenticated signature during renewal. `startBoost` takes the TCB Info and QE Identity signer IDs and revalidates both certificates against the active root CRL.

### Registry and rollout

Blockchain feature 28 activates Ride V10. The registry source is in [collateral.ride](../node/tests/src/test/resources/hearth/collateral.ride). It takes its root certificate from `setup` and accepts permissionless root CRL, issuer, PCK CRL, TCB Info, and QE Identity updates. Scala.js can compile Ride V10 scripts. Executing the collateral primitives currently requires the JVM.

- [x] Register the root CRL first, then register the PCK and TCB Signing issuer certificates against it.
- [x] Admit PCK CRLs only for a registered PCK role and issuer key. Revalidate that issuer against the active root CRL on each update. Namespace PCK CRL bytes and counters by role and authenticated issuer public key so a key rotation starts its own counter history.
- [x] Admit TCB Info and QE Identity against the TCB Signing certificate after revalidation against the current root CRL. Verify the exact signed body, enforce its validity window and compare freshness per FMSPC or QE Identity profile.
- [x] Store authenticated payloads and metadata for `StartBoost`. Scope CRL counters to the root or the PCK role and issuer key, TCB Info counters to FMSPC, and QE Identity counters to the TD QE profile. Reject downgrades and conflicting bytes at the same counter and issue time. An equal CRL number can advance with a later signed `thisUpdate`, and an unchanged PCS body can acquire a signature from a replacement certificate.
- [x] Upload a PCS body of up to 8 KiB in a binary Data entry. Call `registerSignedCollateral(kind, source, dataKey, signerId, signature)` with the DER certificate digest and raw signature. Bodies over 4 KiB use an internal synchronous call to write the first piece. The outer call writes the remainder and metadata, so both pieces commit atomically within the per-call write limits. The uploader can delete its copy afterwards.
- [x] Upload a DER CRL of up to 32,767 bytes in a binary Data entry. Call `registerRootCrl(source, dataKey, part)` or `registerPckCrl(role, issuerId, source, dataKey, part)`. For CRLs over 4 KiB, submit each zero-based 4 KiB chunk index first. Then pass `-1` to activate the CRL and its metadata. The previous CRL stays active during staging. After activation the registry has its own copy, and the uploader can delete the Data entry. StartBoost enforces the exact signed validity windows of both the root and PCK CRLs.
- [x] Bound the parsers and wire function IDs, types, costs, and JVM and Scala.js behavior through Ride V10. Preserve V9 certificate chain validation. Cover V10 feature gating for script deployment and invoke expressions.
- [x] Benchmark verification at the maximum quote, PCS body, and CRL upload sizes and compare the measured costs with the assigned Ride complexity.
- [x] Exercise root CRL registration against a real Intel CRL at its historical validation time. The node tests cover activation, successful registration, retry, expiry, trailing DER data and a modified signature.
- [x] Exercise issuer registration with real Intel PCK Platform CA and TCB Signing certificates at historical validation times. Test a role mismatch, a revoked issuer against a newer root CRL, and Intel CRL renewal at an unchanged CRL number.
- [x] Exercise real Intel QE Identity and a 5,524-byte TCB Info body signed by a synthetic PCS signer. Cover exact-byte signature verification, duplicate JSON fields, FMSPC isolation, missing or modified source data, the internal-write guard, and registry retention after source deletion.
- [x] Exercise all six active collateral records in the synthetic end-to-end prototype.
- [x] Add a signed CRL fixture without a CRL Number and test that the registry rejects it.
- [x] Exercise a 32,382-byte CRL renewal, overlapping PCK issuers, and an unchanged PCS body re-signed after its original certificate was revoked.

## 3. StartBoost, escrow and staking

- [x] Call `startBoost(source, dataKey, validator, periodStart, challengeHeight, tcbSignerId, qeSignerId, doc)` with a binary Data entry containing the quote. Verify its PCK chain, QE signature and key binding, TD signature, TCB, TD attributes, approved OS measurements, dstack MR config and challenge. Register the operator and beneficiary against the enclave key for the next period.
- [x] Store separate allowlists for OS measurements, compose hashes, and KMS IDs. Each list holds up to 32 entries. An OS entry is SHA-256 of MRTD and RTMR0–2 concatenated in that order. Compose entries are the decoded `compose_hash` bytes. KMS entries are SHA-256 of the hex-decoded `key_provider_id`.
- [x] Match the original dstack v3 JSON bytes to the quote’s full 48-byte `mrConfigId`. Require an empty `init_script_hashes` array and check the compose and KMS allowlists. Accept arbitrary string values for `app_id` and `instance_id`. RTMR3 is outside the policy.
- [x] Accept attached Cred from a client only if an operator has a current- or next-period enclave registration. Only `reserve` and `stake` accept attached payments.
- [x] Authenticate cumulative settlement with the registered enclave's Ed25519 key. Keep mature withdrawal claims out of the spendable reservation before they are invoked. Cap the claim at its matured amount before adding another deposit. Allow anyone to trigger the claim at or after the second following period boundary, with payment to the recorded client.
- [x] Take native WAVES stake as attached payments and apply stake changes at the next period boundary. Record per-staker and aggregate stake checkpoints, pay WAVES principal back to its owner, and mint Cred on demand for completed periods. Each claim mints `floor(periodWork * stake / totalStake)` once, in the same invoke that transfers the reward.
- [x] Feed each period's settled work into the next period's generating balance (feature 29, `hearth-registry-address`). See "Work boost" in the implementation notes.
- [ ] Decide whether to add `bindApiKey` after the requested build order.

### Prototype signing formats

- `StartBoost` TD report data is 64 bytes. The first 32 are SHA-256 of the concatenation of UTF-8 `waves-hearth-startboost-v1`, the registry, operator and beneficiary address bytes, the next-period start and challenge block height as big-endian eight-byte integers, then the challenge block VRF. The last 32 are the raw Ed25519 enclave key. The challenge must name one of the preceding 99 blocks.
- The settlement message concatenates UTF-8 `waves-hearth-settle-v1`, registry address bytes, operator address bytes, enclave key, Cred asset ID, current-period start and record count as big-endian eight-byte integers, then the 34-byte records in order. The deployment address and asset bind the signature to this registry and its Cred.
- For `claimCred(period, stakeFrom, totalFrom)`, the two checkpoint starts must cover the claimed period in the staker and aggregate stake ledgers. Both checkpoints are verified on-chain.

## 4. Verify and deploy

- [x] Run the full flow in a V10-activated test domain using a synthetic signing chain and quote. Cover settlement replay, withdrawal maturity and later deposits, reward replay, and unstaking. Reject unexpected attached payments.
- [x] Verify both real dstack quotes in the [fixture set](../node/tests/src/test/resources/hearth/README.md) with their Intel collateral at a historical timestamp. They share the OS measurements, compose hash, and KMS ID, and each quote matches its own MR config document.
- [x] Check the independently signed settlement vector and the historical TD report bytes. Port Hearth JVM cases for cumulative settlement, withdrawal, period boundaries, and reward rounding. Cover wrong assets or keys, duplicate batch entries, over-settlement, and arithmetic limits.
- [x] Exercise 16-record settlement batches, maximum collateral write sets, competing settlements in one block, and rollback around withdrawal maturity.
- [ ] Compile and estimate against the target network's activated features and `ContractLimits`. Verify retries in the relayer and payout client.
- [ ] Confirm the acceptance criteria on [PR #4165](https://github.com/wavesplatform/Waves/pull/4165), targeting `version-1.7.x`, before running the full acceptance pass.

Testnet deployment is outside the local prototype. For a future deployment, verify a live TDX quote after feature activation and record the script hash, asset ID, authorities and initial state.

## 5. Remaining work

### Decisions

- [ ] TCB policy: the contract accepts only `UpToDate`. Hearth also accepts `SWHardeningNeeded` when every advisory is in its (empty) mitigated list, and `OutOfDate` on testnet.
- [ ] Per-network `hearth-registry-address` and the holder of the dApp key, which is a consensus authority once the address is set.
- [ ] Activation precondition for feature 29 on a public network: a multisig or timelocked `SetScript` verifier, or a frozen script, since the dApp key can otherwise rewrite closed periods' work and redistribute up to 3x weight from the next block.
- [ ] Settle timing: work settled in a period's last blocks counts in full from the next period's first block, while the base balance is a 1,000-block minimum. Hit sources come from 100 blocks below the parent, so a generator can see its hits for the next period's first ~100 blocks and still settle work for them. The gain is small at 1,000-block or longer periods. Lagging the boost one more period removes it, at the cost of Hearth's "work in E boosts E+1".
- [x] Conflicting generators: native consensus takes the 100 WAVES deposit and excludes a conflicting generator from mining and endorsing for the rest of that period only. Decided: `isCommittedGenerator` returns true for every committed generator, penalized or not, so `settle` keeps crediting a penalized generator's work.
- [ ] Self-dealing cost: one actor as client, operator, beneficiary and dominant staker recovers most of the Cred it cycles through `settle` and `claimCred`. Model the cost of a full boost against the 1/4-of-stake bound.
- [ ] HRTH emission, stake reducing forging weight, and payout readback stay out of scope unless decided otherwise.

### Implementation

- [ ] ride-runner reports an empty committee, so it rejects every `startBoost` and `settle`. Feed it committee data or document the limitation for its API users.
- [x] The REPL's node-backed environment (`WebEnvironment`) reports `generationPeriod` and `isCommittedGenerator` as unsupported: both are synchronous `Environment` methods, and the REPL reads the node over asynchronous HTTP.
- [ ] Benchmark `generationPeriod` (cost 5), `isCommittedGenerator` (cost 10, a scan of the cached current or next committee) and `ed25519Verify` (cost 500).

### Tests

- [x] Work boost: shares split between generators, only the registry's entries counted, a historical `blockId` query, rollback, and a committed generator below the minimum balance that can mine only when boosted (`WorkBoostTest`).
- [x] Work boost reads registry entries at the block's reference (`Blockchain.stateAt`), so a settlement in an unreferenced microblock of a period's last block cannot boost the next period's first block on some nodes only.
- [x] Work boost: a challenging block's generating balance includes both the challenging and the challenged miner's boost.
- [x] Settlement rejected while the beneficiary is not committed for the current period.
- [x] `generationPeriod` and `isCommittedGenerator(generator, height)` (`GenerationPeriodFunctionsTest`): unit below the finality activation height, out-of-range integers, any height of the current or next period, periods no longer current or next, and V9 rejecting both. `isCommittedGenerator` reads only the cached current and next committees.
- [x] StartBoost checks: unapproved OS measurements, compose hashes and KMS IDs, a zero enclave key, a TCB status other than `UpToDate`, disallowed TD attributes, missing quote data, a mismatched MR config document, and nonempty `init_script_hashes`. A changed RTMR3 with an approved configuration still registers.
- [x] Collateral replay and downgrade (`pcs-replay/` fixtures): a conflicting root CRL at the same number and `thisUpdate`, invalid CRL chunk indexes, missing CRL data, an invalid PCK issuer ID, an unregistered TCB signer, stale PCS collateral by number or issue date, conflicting PCS bytes, and an expired PCS window. Signer selection: a body missing for its prefix, and a registered or unknown signer without a stored signature. The PCK issuer key mismatch and stored-chunk mismatch guards are unreachable through the callables (issuers are keyed by their own key hash, chunks are copied from authenticated bytes), and Ride's lazy `let` reads the stored signature before the signer certificate.
- [x] Authority, payments and staking: a repeated or unauthorized `setup`, an unauthorized `updateBoostPolicy`, collateral registration before it, an invalid root, policy entry and supply, `reserve` before Cred exists, wrong payment counts and assets, the registry reserving or staking its own funds, the last stake of a period winning, over-unstaking and an invalid amount, early principal claims, a missing stake checkpoint, and a claim with no reward.
- [x] Behaviour: the verifier rejects Data, Lease and Burn transactions, self-invokes with payments and invokes of other dApps, and allows `SetScript`. `reserve` against a next-period-only registration (end-to-end test) and settlement through the next period's enclave registration.
- [x] Port Hearth's `DcapQuoteTest`, `QeIdentityTest` and `TdxTcbInfoTest`, and the `pckTcb` cases of `IntelPkiTest` as `PckCertificateTest`, to `lang-tests` with unmodified Hearth fixtures. The CRL and chain cases of `IntelPkiTest` map to the V10 collateral registration tests. `JsonRawValueTest` has no counterpart: Waves verifies the exact uploaded JSON bytes instead of extracting a raw value, and the registration tests cover duplicate fields and trailing tokens.
- [ ] Run the `ride-js-bundle` tests and the `node-it` suites.
- [x] Private node: `hearth up` and `hearth boost` deploy the registry, register the devnet collateral and pass StartBoost with the synthetic quote (run by hand; not in CI).
- [x] Shared period helpers live on the testkit `Domain`: `nextBlockPeriod`, `commitForNextPeriod`, `advanceCommitted`.

## Implementation references

- Hearth lifecycle and encoding: `hearth-node-jvm/docs/notes/hearth-transactions.md`, `docs/notes/keys-and-signatures.md`, and `node/src/main/scala/tech/hearth/state/diffs/` in that repository.
- Hearth economics: `hearth-node-jvm/docs/notes/cred-economy.md`, `docs/notes/economics.md`, and `hearth-specs/emission-curve/`.
- Waves execution: `lang/shared/src/main/scala/com/wavesplatform/lang/v1/ContractLimits.scala`, `lang/shared/src/main/scala/com/wavesplatform/lang/v1/evaluator/ctx/impl/CryptoContext.scala`, and `node/src/main/scala/com/wavesplatform/state/diffs/invoke/`.
