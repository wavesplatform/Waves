---
purpose: Implementation notes for Hearth collateral, StartBoost, escrow, staking, and the work boost
---

# Hearth Chain contract

The prototype lives in [collateral.ride](../../node/tests/src/test/resources/hearth/collateral.ride). See the [Hearth TODO](../hearth-chain-contract-todo.md) for remaining tests and deployment decisions.

## Ride V10 and offline revocation

Feature 28 gates V10 scripts. V10 invoke expressions require both Ride V10 and Continuation Transaction activation. The Scala.js bundle compiles V10 and exposes its metadata. The DCAP verification primitives execute on the JVM.

V10 chain validation matches one authenticated CRL to each non-root certificate, in leaf-to-root order. It checks issuer, signature, revocation, and the exact signed CRL window at the supplied chain timestamp. PKIX handles path validation with its revocation checker disabled because host OCSP and CRL settings can change its behavior. `validateCertificateChainOffline` takes the registry trust anchor. `validateCertificateChain` requires the Intel SGX root. The registry checks both CRL windows at `lastBlock.timestamp` before using them in `StartBoost`.

## Evidence transport and renewal

Upload quote and collateral bytes through a binary Data entry and pass the uploader address and key to the callable. A PCS body over 4 KiB uses an internal synchronous write for its first chunk and the outer invoke for the rest and its metadata. Large CRLs need separate staging invokes because their combined writes can exceed the total invoke write limit. Each stage authenticates the DER and stores a chunk under the body hash and chunk index. Part `-1` verifies the reconstructed hash before switching the active CRL and its metadata. The uploader can delete the source entry after activation. The large-renewal test exercises 32,382 bytes against the 32,767-byte binary Data entry limit.

PCK issuer IDs are SHA-256 of the raw 64-byte X‖Y public key. Store issuers and CRLs by role and key so interleaved renewals can proceed during rotation. PCS signer IDs are SHA-256 of the DER certificate. Key each signature by the collateral body hash and signer ID so a replacement certificate can sign an unchanged body without replacing any other binding. `StartBoost` selects the TCB Info and QE Identity certificates independently and checks each against the active root CRL.

CRL number and signed issue time are both monotonic for each issuer. A real Intel root renewal reused the CRL number and advanced `thisUpdate`. TCB Info freshness is scoped by FMSPC and QE Identity freshness by profile. Verify PCS signatures on the exact uploaded JSON bytes and decode each body once during quote verification.

## Ledger invariants

Only `reserve` and `stake` accept attached funds. Settlement uses a signed cumulative amount per client and operator. `settle` calls `ed25519Verify` once per batch with the enclave public key registered by `startBoost`. The signature authenticates the ordered client counters and binds them to the registry, operator, Cred asset, and current period. A matured withdrawal reduces the settlement ceiling even before anyone calls `claimWithdrawal`. If the client adds a new reserve, cap the pending claim against the old balance before crediting the deposit. Anyone can trigger a matured claim and the callable always pays the recorded client.

WAVES stake changes become effective at the next period boundary. Reward claims prove that both stake checkpoints cover the closed period and mint the floored pro-rata Cred reward once. The synthetic end-to-end test exercises settlement replay, a fresh deposit after withdrawal maturity, reward replay, and unstaking.

## Work boost

Feature 29 (`WorkBoost`) and `FunctionalitySettings.hearthRegistryAddress` together turn the registry's work ledger into forging weight. `consensus/WorkBoost` is applied once inside `GeneratingBalanceProvider.balance`, so eligibility, the PoS delay, endorsement weight, mining, the commitment deposit check, Ride `generating` balances and the API all see the same value. A balance read at height `h` generates block `h + 1`, so it draws on the work of the native period before the one `h + 1` falls in: `balance + balance * 2 * work / totalWork`, with the generator's work clamped to the total. Without the feature or the address, or with no total work, balances are unchanged.

Consensus reads `work:<periodStart>:<generator>` and `work:total:<periodStart>` through `Blockchain.stateAt(blockId)`, the state at the balance's reference. A new key block is validated before `processBlock` discards the microblocks after its reference, and plain `accountData` still sees them, so a `settle` in a late, unreferenced microblock of a period's last block would otherwise boost the next block on some nodes only. `BlockchainUpdaterImpl.stateAt` cuts the liquid block at the reference with `liquidBlockOf`, as `balanceSnapshots` does. A historical query for an older key block reads the persisted state, which is correct only while `settle` never rewrites a closed period's entries. Contract and consensus must therefore share native period starts: the contract gets them from Ride V10 `generationPeriod`, and the old deployment-configured first height and period length are gone. Commitments come from the native committee through `isCommittedGenerator(generator, height)`, which answers for the period containing any height of the current or next period and false otherwise, so it only reads cached committees. `startBoost` passes the next period's start and `settle` the current height, as Hearth checks `committedGenerators` in StartBoost and Settle. ride-runner's blockchains report no committee, so it cannot evaluate these checks. The dApp key can still upgrade the script and so redistribute up to three times every committed generator's weight; treat it as a consensus authority.

Tests use 32-block native periods (`boostSettings`), whose first period after the zero period starts at 33. Once any generator commits, only committed generators may mine, so the fixtures commit the miner (`defaultSigner`) with each beneficiary through `commit` and `advanceCommitted`.

## Verification

Run `sbt "node-tests/testOnly *CollateralRegistrationTest *InvokeExpressionTest" "lang-tests/testOnly *FunctionComplexityDocTest *ObjectTypesDocTest"` for the focused checks and `sbt checkPR` for the full gate. Use the fixtures' historical validation times for Intel certificates and CRLs. See the [fixture README](../../node/tests/src/test/resources/hearth/README.md) for the synthetic PKI and quote. Live rollout needs a real quote bound to the Waves challenge and matching Intel collateral with a common validity window.

## Setup and trust anchor

`setup(rootCert, os, compose, kms, initialSupply, recipient)` runs once and requires the dApp account. It stores the DER root under `pki:root`, installs the initial StartBoost policy and issues Cred. The dApp account can atomically replace all three lists through `updateBoostPolicy(os, compose, kms)`, including on a registry initialized with the earlier setup. The global `root` makes collateral callables and `startBoost` fail before setup. Setup validates the root as a parseable P-256 certificate. The Cred asset ID depends on the exact setup invoke and is part of the signed settlement vector.

Each policy list holds up to 32 entries of 32 bytes. An OS entry is SHA-256 of MRTD, RTMR0, RTMR1 and RTMR2 concatenated in that order. Approve one tuple for each supported dstack release and VM shape. Compose entries are the decoded `compose_hash` bytes. KMS entries are SHA-256 of the hex-decoded `key_provider_id`. An empty list denies all values for that check.

Pass the original UTF-8 dstack v3 MR config document as the last `startBoost` argument, up to 1024 bytes. The contract binds its exact bytes to the quote's 48-byte `mrConfigId` using version byte 3, SHA-256 of `dstack-mr-config-v3:` followed by a zero byte and the document, then 15 zero bytes. It checks the compose and KMS allowlists and requires an empty `init_script_hashes` array. The document may contain any string values for `app_id` and `instance_id`. RTMR3 is outside the policy. See the [dstack measurement format](https://cloud.phala.com/reference-values/measurements#mr_config_id-the-app-fixed-before-boot).

## Private node toolkit

`docker/private` ships the registry and `hearth` (`docker/private/hearth/hearth.sh`, see the image README). The Dockerfile copies `collateral.ride`, `intel-root.der` and `devnet/` from a named build context, `hearth`, pointing at `node/tests/src/test/resources/hearth`, so tests and image share one source; any build of that Dockerfile (`hearth/build.sh`, the release workflow) must pass it. The node image is a JRE without `jdk.compiler`, so `SignQuote.java` is compiled in a JDK build stage; `java File.java` does not work there. The registry is wallet account 1 of the private node seed because `hearth-registry-address` must be fixed in the config before the first block, and wallet accounts are derived from the seed and nonce. The toolkit signs through `/transactions/sign` with the API key, since the dApp verifier admits only self-invokes and `SetScript`. Binary invoke arguments in a sign request are plain base64 without the `base64:` prefix the API prints. The private node has no auto-commit, so once any account commits, the miner must commit every period or the chain halts; `hearth commit --watch` does that.

The devnet kit (`devnet/`, regenerated by `generate-devnet.sh`) is valid until 2036 because the private node runs on wall-clock time; the `startboost/` TCB Info and QE Identity expire on 2026-12-23 and their keys are gone. `DcapIssuer.role` compares the subject as an exact X.500 name, so generated Intel-profile certificates need the CN-first RDN order (`/CN=.../O=.../L=.../ST=CA/C=US` for `openssl -subj`). `hearth boost` takes the challenge from the block below the current height and re-signs the TD report with the synthetic attestation key; the test "keeps the private node's devnet kit verifiable" checks the kit at both ends of its window.

## DCAP verification benchmark

From the worktree root, run `sbt "benchmark/Jmh/run -p fixtures=$PWD/node/tests/src/test/resources/hearth .*HearthDcapBenchmark.*"`. The quote benchmarks use a 16 KiB synthetic quote, 32,767-byte root and PCK CRLs, and two 8 KiB PCS bodies for full verification. The chain benchmark validates the PCS signer against the root and its 32,767-byte CRL.

| Native function | Ride complexity | Mean on JDK 17 (µs/op) | Time relative to `p256Verify` |
| --- | ---: | ---: | ---: |
| `p256Verify` | 43 | 31.3 | 1.00× |
| `dcapIssuerRole` | 100 | 2.2 | 0.07× |
| `parseDcapCollateralMetadata` | 500 | 15.9 | 0.51× |
| `validateX509Crl` | 500 | 31.8 | 1.02× |
| `validateCertificateChainOffline` | 43 | 36.1 | 1.15× |
| `tdxQuoteCollateralKeys` | 1000 | 68.0 | 2.17× |
| `verifyTdxQuote` | 3000 | 219.3 | 7.01× |
| `ed25519Verify` | 500 | Pending | Pending |

The recommendation is to keep the listed costs for the six new Ride V10 primitives. The five measured primitives have larger complexity ratios than their measured time ratios. Keep the Ed25519 cost provisional until it is benchmarked. `validateCertificateChainOffline` shares the signature primitive's cost and took 15% longer with this chain. The benchmark uses warm, repeated inputs. Measure fresh certificate and CRL inputs before lowering any of the DCAP costs.
