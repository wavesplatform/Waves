---
purpose: Implementation notes for Hearth collateral, StartBoost, escrow, staking, and the work boost
---

# Hearth Chain contract

The prototype lives in [collateral.ride](../../node/tests/src/test/resources/hearth/collateral.ride). See the [Hearth TODO](../hearth-chain-contract-todo.md) for remaining tests and deployment decisions.

See [Deploy Hearth on stagenet and testnet](hearth-deployment.md) for signing, Intel certificates, collateral and quote acquisition.

## Setup and trust anchor

`setup(rootCert, os, compose, kms, initialSupply, recipient)` runs once and requires the dApp account. It stores the DER root under `pki:root` (the Intel SGX Root CA for real TDX quotes and a synthetic root for private devnet), installs the initial StartBoost policy and issues Cred. The dApp account can atomically replace all three lists through `updateBoostPolicy(os, compose, kms)`, including on a registry initialized with the earlier setup. The global `root` makes collateral callables and `startBoost` fail before setup. Setup validates the root as a parseable P-256 certificate. The Cred asset ID depends on the exact setup invoke and is part of the signed settlement vector.

Each policy list holds up to 32 entries of 32 bytes. An OS entry is SHA-256 of MRTD, RTMR0, RTMR1 and RTMR2 concatenated in that order. Approve one tuple for each supported dstack release and VM shape. Compose entries are the decoded `compose_hash` bytes. KMS entries are SHA-256 of the hex-decoded `key_provider_id`. An empty list denies all values for that check.

## Ride V10 and offline revocation

Feature 27 enables V10 scripts, finality improvements and Work Boost. It also activates Deterministic Finality (feature 25) unless already active. V10 invoke expressions also require Continuation Transaction (feature 31). The Scala.js bundle compiles V10 and exposes its metadata. The DCAP verification primitives execute on the JVM.

`validateCertificateChainOffline` matches one authenticated CRL to each non-root certificate, in leaf-to-root order. It checks issuer, signature, revocation, and the exact signed CRL window at the supplied chain timestamp. PKIX handles path validation with its revocation checker disabled because host OCSP and CRL settings can change its behavior. Hearth supplies the registry trust anchor. `validateCertificateChain` requires the Intel SGX root. The registry checks both CRL windows at `lastBlock.timestamp` before using them in `StartBoost`.

## Evidence transport and renewal

Quote and collateral uploads use binary Data entries. Pass the uploader address and data key to the callable. Protobuf invoke data is limited to 5,120 bytes, including the callable and arguments. A payment-free `setup` invoke with the bundled Intel root, a 35-character recipient address, and all 96 policy entries uses 4,323 bytes.

1. Upload the root CRL and call `registerRootCrl(source, dataKey, part)`. Register the PCK CA issuers and TCB signer with `registerIssuer(role, cert)`, then upload each PCK CRL and call `registerPckCrl(role, issuerId, source, dataKey, part)`. Collateral registration is permissionless after setup.
2. Upload DER CRLs as binary Data entries of up to 32,767 bytes. For a CRL over 4 KiB, stage each zero-based 4 KiB chunk index, then pass `-1` to activate it. Each staging invoke authenticates the DER and stores the chunk by body hash and index. Finalization checks the reconstructed hash before switching the active CRL and metadata. The previous CRL stays active during staging. The large-renewal fixture exercises a 32,382-byte CRL.
3. Upload the exact Intel PCS JSON bodies of up to 8 KiB and call `registerSignedCollateral(kind, source, dataKey, signerId, signature)`. The signature is raw 64-byte r‖s. Kind 0 is TDX TCB Info V3 and kind 1 is TD QE Identity V2. A body over 4 KiB uses an internal synchronous call for the first chunk and the outer invoke for the rest and its metadata. Both writes commit atomically. Uploaders can delete their source entries once the registry has stored the evidence.

`dcapIssuerRole` checks the PCK Platform CA, PCK Processor CA, or TCB signer certificate profile. The registry authenticates issuers against the pinned root and active root CRL. `validateX509Crl` verifies full, unscoped P-256 CRLs and returns the CRL number, expiry, and issue time. `parseDcapCollateralMetadata` reads the exact signed PCS JSON and returns its evaluation data number and validity window, plus FMSPC for TCB Info.

PCK issuer IDs are SHA-256 of the raw 64-byte X‖Y public key. Store issuers and CRLs by role and key so interleaved renewals can proceed during rotation. PCS signer IDs are SHA-256 of the DER certificate. Key each signature by the collateral body hash and signer ID so a replacement certificate can sign an unchanged body without replacing any other binding. `StartBoost` selects the TCB Info and QE Identity certificates independently and checks each against the active root CRL.

CRL number and signed issue time are both monotonic for each issuer. A real Intel root renewal reused the CRL number and advanced `thisUpdate`. TCB Info freshness is scoped by FMSPC and QE Identity freshness by profile. Verify PCS signatures on the exact uploaded JSON bytes and decode each body once during quote verification.

## StartBoost

Upload an exact-length quote with a [canonical PCK certificate chain](tdx-pck-certificate-chain.md). Both Ride quote functions reject buffer padding and NUL-terminated PEM.

Upload the quote and call `startBoost(source, dataKey, validator, periodStart, challengeHeight, tcbSignerId, qeSignerId, doc)`. The contract checks the beneficiary’s commitment for the next period, authenticates the PCK chain and quote against registered collateral, and verifies the QE report signature, attestation key binding, TD report signature, TCB status, and TD attributes. The policy accepts `UpToDate` TCB status. `verifyTdxQuote` returns the named `TdxQuoteReport` with `reportData`, `mrTd`, `rtmr0`, `rtmr1`, `rtmr2`, and `mrConfigId`. After applying the allowlists and checking the challenge, the contract records the enclave key, operator, and beneficiary for the next period.

Pass the original UTF-8 dstack v3 MR config document as the last `startBoost` argument, up to 1024 bytes. The contract binds its exact bytes to the quote's 48-byte `mrConfigId` using version byte 3, SHA-256 of `dstack-mr-config-v3:` followed by a zero byte and the document, then 15 zero bytes. It checks the compose and KMS allowlists and requires an empty `init_script_hashes` array. The document may contain any string values for `app_id` and `instance_id`. RTMR3 is outside the policy. See the [dstack measurement format](https://cloud.phala.com/reference-values/measurements#mr_config_id-the-app-fixed-before-boot).

The TD report data is 64 bytes. Its first 32 bytes are SHA-256 of the concatenation of UTF-8 `waves-hearth-startboost-v1`, the registry, operator and beneficiary address bytes, the next period’s start and the challenge block height as big-endian eight-byte integers, then the challenge block’s VRF. The last 32 bytes contain the raw Ed25519 enclave key. The challenge block must be one of the preceding 99 blocks.

## Escrow, settlement and staking

Only `reserve` and `stake` accept attached payments. `reserve` takes the registry’s Cred asset for an operator with a current- or next-period enclave registration. `settle` uses the caller’s registered enclave key and requires the beneficiary to be committed in the current period. The reservation ledger tracks cumulative amounts for each client and operator.

`settle` verifies one Ed25519 signature per ordered batch of 1–16 distinct clients. The signed message concatenates UTF-8 `waves-hearth-settle-v1`, registry address bytes, operator address bytes, enclave key, Cred asset ID, current-period start and record count as big-endian eight-byte integers, then the ordered 34-byte records. Each record contains the 26-byte Waves client address and an eight-byte big-endian nonnegative cumulative amount.

For each record, the operator receives the increase in the floored 30% share of the cumulative amount. The work ledger credits the increase in the floored 60% share to the beneficiary and period total. The dApp accounts for the Cred left after the operator payout in `reserve:retired`, which has no payout route.

A client can request a withdrawal for the start of the second following period. At maturity the claim reduces the settlement ceiling, even before anyone calls `claimWithdrawal`. A new reserve caps a matured claim against the old balance before crediting the deposit. Anyone can trigger a matured payout to the recorded client.

WAVES stake changes take effect at the next period boundary. The owner can reclaim unstaked principal once it is outside both the active and scheduled stake. `claimCred(period, stakeFrom, totalFrom)` verifies that the staker and aggregate checkpoints cover the closed period. Each claim can mint `floor(periodWork * stake / totalStake)` once and transfers the reward in the same invoke.

The prototype covers local Cred escrow, work accounting, and native WAVES staking. The verifier pool, leasing, legacy Hearth balance migration and consensus exceptions, HRTH emissions, stake adjustments to forging weight, and payout readback are outside the prototype scope.

## Work boost

Feature 27 and `FunctionalitySettings.hearthRegistryAddress` together turn the registry's work ledger into forging weight. `consensus/WorkBoost` is applied once inside `GeneratingBalanceProvider.balance`, so eligibility, the PoS delay, endorsement weight, mining, the commitment deposit check, Ride `generating` balances and the API all see the same value. A balance read at height `h` generates block `h + 1`, so it draws on the work of the native period before the one `h + 1` falls in: `balance + balance * 2 * work / totalWork`, with the generator's work clamped to the total. Without the feature or the address, or with no total work, balances are unchanged.

Consensus reads `work:<periodStart>:<generator>` and `work:total:<periodStart>` through `Blockchain.stateAt(blockId)`, the state at the balance's reference. A new key block is validated before `processBlock` discards the microblocks after its reference, and plain `accountData` still sees them, so a `settle` in a late, unreferenced microblock of a period's last block would otherwise boost the next block on some nodes only. `BlockchainUpdaterImpl.stateAt` cuts the liquid block at the reference with `liquidBlockOf`, as `balanceSnapshots` does. A historical query for an older key block reads the persisted state, which is correct only while `settle` never rewrites a closed period's entries. Contract and consensus must therefore share native period starts: the contract gets them from Ride V10 `generationPeriod`, and the old deployment-configured first height and period length are gone. Commitments come from the native committee through `isCommittedGenerator(generator, height)`, which answers for the period containing any height of the current or next period and false otherwise, so it only reads cached committees. `startBoost` passes the next period's start and `settle` the current height, as Hearth checks `committedGenerators` in StartBoost and Settle. ride-runner’s blockchains report no committee, so Hearth’s commitment checks fail there. The node-backed REPL also reports these two functions as unsupported because their environment methods are synchronous and node queries use asynchronous HTTP. The registry’s script-upgrade key controls the work entries that consensus reads and can redistribute up to three times each committed generator’s weight.

Native finality takes the commitment deposit from a conflicting generator and excludes it from mining and endorsements for the rest of the period. `isCommittedGenerator` still reports its commitment, so the registry can credit its work through settlement.

Most Hearth domain tests use 32-block native periods, with the first period after the zero period starting at 33. The end-to-end attestation and ledger test uses 64-block periods. Once a generator commits, only committed generators may mine. The testkit’s `Domain.nextBlockPeriod`, `commitForNextPeriod`, and `advanceCommitted` helpers keep fixtures aligned with the native periods and commit the miner alongside each beneficiary.

## Verification

Run `sbt 'node-tests/testOnly *CollateralRegistrationTest *InvokeExpressionTest *WorkBoostTest *GenerationPeriodFunctionsTest; lang-tests/testOnly *FunctionComplexityDocTest *ObjectTypesDocTest *DcapQuoteTest *QeIdentityTest *TdxTcbInfoTest *PckCertificateTest'` for focused checks. `sbt checkPR` runs the full gate.

- `CollateralRegistrationTest` verifies historical Intel issuer and CRL evidence, CRL and PCS renewal and replay rules, exact-byte PCS signatures, bounded writes, and retention after source deletion. It also checks the independently signed settlement vector, the synthetic end-to-end flow, settlement replay and rollback, withdrawal maturity, and staking reward and principal claims.
- The [real dstack fixtures](../../node/tests/src/test/resources/hearth/README.md) include two VMs that share the same OS, compose, and KMS policy entries. Both quotes and their Intel collateral verify at a historical timestamp, and each quote matches its own MR config document. A synthetic regression exercises acceptance of a changed RTMR3 under an approved policy and rejection of mismatched MR config and nonempty init scripts.
- `WorkBoostTest` covers proportional shares, historical references, rollback, challenges, and mining eligibility for a committed generator below the minimum base balance. It checks that work in an unreferenced microblock cannot boost the next key block. `GenerationPeriodFunctionsTest` covers activation, period boundaries, and the current and next committees.
- The private Docker example has been verified on a fresh node with Ride V10 and Work Boost active. `hearth up` installs the registry and collateral, `hearth commit --watch` runs, and `hearth boost` records the synthetic enclave on-chain. See the [private node README](../../docker/private/README.md) for the commands.

## Private node toolkit

`docker/private` ships the registry and `hearth` (`docker/private/hearth/hearth.sh`, see the image README). The Dockerfile copies `collateral.ride`, `intel-root.der` and `devnet/` from a named build context, `hearth`, pointing at `node/tests/src/test/resources/hearth`, so tests and image share one source; any build of that Dockerfile (`hearth/build.sh`, the release workflow) must pass it. The node image is a JRE without `jdk.compiler`, so `SignQuote.java` is compiled in a JDK build stage; `java File.java` does not work there. The registry is wallet account 1 of the private node seed because `hearth-registry-address` must be fixed in the config before the first block, and wallet accounts are derived from the seed and nonce. The toolkit signs through `/transactions/sign` with the API key, since the dApp verifier admits only self-invokes and `SetScript`. Binary invoke arguments in a sign request are plain base64 without the `base64:` prefix the API prints. The private node has no auto-commit, so once any account commits, the miner must commit every period or the chain halts; `hearth commit --watch` does that.

The devnet kit (`devnet/`, regenerated by `generate-devnet.sh`) is valid until 2036 because the private node runs on wall-clock time; the `startboost/` TCB Info and QE Identity expire on 2026-12-23 and their keys are gone. `DcapIssuer.role` compares the subject as an exact X.500 name, so generated Intel-profile certificates need the CN-first RDN order (`/CN=.../O=.../L=.../ST=CA/C=US` for `openssl -subj`). `hearth boost` takes the challenge from the block below the current height and re-signs the TD report with the synthetic attestation key; the test "keeps the private node's devnet kit verifiable" checks the kit at both ends of its window.

## DCAP verification benchmark

From the worktree root, run `sbt "benchmark/Jmh/run -p fixtures=$PWD/node/tests/src/test/resources/hearth .*HearthDcapBenchmark.*"`. The quote benchmarks use a 4,148-byte synthetic quote, 32,767-byte root and PCK CRLs, and two 8 KiB PCS bodies for full verification. The chain benchmark validates the PCS signer against the root and its 32,767-byte CRL.

| Native function | Ride complexity | Mean on JDK 17 (µs/op) | Time relative to `p256Verify` |
| --- | ---: | ---: | ---: |
| `p256Verify` | 43 | 31.3 | 1.00× |
| `dcapIssuerRole` | 100 | 2.2 | 0.07× |
| `parseDcapCollateralMetadata` | 500 | 15.9 | 0.51× |
| `validateX509Crl` | 500 | 31.8 | 1.02× |
| `validateCertificateChainOffline` | 43 | 36.1 | 1.15× |
| `tdxQuoteCollateralKeys` | 1000 | 68.0 | 2.17× |
| `verifyTdxQuote` | 3000 | 219.3 | 7.01× |

These historical prototype measurements used warm, repeated inputs and predate strict PEM parsing. The old quote benchmark padded the input to 16 KiB. `validateCertificateChainOffline` shares the signature primitive’s cost and took 15% longer with this chain.

## References

The behavioral reference is `hearth-node-jvm` at `04956b2e6`. See that repository’s `docs/notes/hearth-transactions.md`, `docs/notes/keys-and-signatures.md`, `docs/notes/cred-economy.md`, and `node/src/main/scala/tech/hearth/state/diffs/`. The economics references also include `hearth-specs/emission-curve/`.

Waves execution limits are defined in [ContractLimits.scala](../../lang/shared/src/main/scala/com/wavesplatform/lang/v1/ContractLimits.scala).
