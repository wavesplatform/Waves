---
purpose: Implementation notes for Hearth collateral, StartBoost, escrow, staking, and the work boost
---

# Hearth Chain contract

The prototype lives in [collateral.ride](../../node/tests/src/test/resources/hearth/collateral.ride). See the [Hearth TODO](../hearth-chain-contract-todo.md) for remaining tests and deployment decisions.

## Ride V10 and offline revocation

Feature 30 gates V10 scripts. V10 invoke expressions require both Ride V10 and Continuation Transaction activation. The Scala.js bundle compiles V10 and exposes its metadata. The DCAP verification primitives execute on the JVM.

V10 chain validation matches one authenticated CRL to each non-root certificate, in leaf-to-root order. It checks issuer, signature, revocation, and the exact signed CRL window at the supplied chain timestamp. PKIX handles path validation with its revocation checker disabled because host OCSP and CRL settings can change its behavior. V9 keeps its existing path. The registry checks both CRL windows at `lastBlock.timestamp` before using them in `StartBoost`.

## Evidence transport and renewal

Upload quote and collateral bytes through a binary Data entry and pass the uploader address and key to the callable. A PCS body over 4 KiB uses an internal synchronous write for its first chunk and the outer invoke for the rest and its metadata. Large CRLs need separate staging invokes because their combined writes can exceed the total invoke write limit. Each stage authenticates the DER and stores a chunk under the body hash and chunk index. Part `-1` verifies the reconstructed hash before switching the active CRL and its metadata. The uploader can delete the source entry after activation. The large-renewal test exercises 32,382 bytes against the 32,767-byte binary Data entry limit.

PCK issuer IDs are SHA-256 of the raw 64-byte X‖Y public key. Store issuers and CRLs by role and key so interleaved renewals can proceed during rotation. PCS signer IDs are SHA-256 of the DER certificate. Key each signature by the collateral body hash and signer ID so a replacement certificate can sign an unchanged body without replacing any other binding. `StartBoost` selects the TCB Info and QE Identity certificates independently and checks each against the active root CRL.

CRL number and signed issue time are both monotonic for each issuer. A real Intel root renewal reused the CRL number and advanced `thisUpdate`. TCB Info freshness is scoped by FMSPC and QE Identity freshness by profile. Verify PCS signatures on the exact uploaded JSON bytes and decode each body once during quote verification.

## Ledger invariants

Only `reserve` and `stake` accept attached funds. Settlement uses a signed cumulative amount per client and operator. `settle` calls `ed25519Verify` once per batch with the enclave public key registered by `startBoost`. The signature authenticates the ordered client counters and binds them to the registry, operator, Cred asset, and current period. A matured withdrawal reduces the settlement ceiling even before anyone calls `claimWithdrawal`. If the client adds a new reserve, cap the pending claim against the old balance before crediting the deposit. Anyone can trigger a matured claim and the callable always pays the recorded client.

WAVES stake changes become effective at the next period boundary. Reward claims prove that both stake checkpoints cover the closed period and mint the floored pro-rata Cred reward once. The synthetic end-to-end test exercises settlement replay, a fresh deposit after withdrawal maturity, reward replay, and unstaking.

## Work boost

Feature 31 (`WorkBoost`) and `FunctionalitySettings.hearthRegistryAddress` together turn the registry's work ledger into forging weight. `consensus/WorkBoost` is applied once inside `GeneratingBalanceProvider.balance`, so eligibility, the PoS delay, endorsement weight, mining, the commitment deposit check, Ride `generating` balances and the API all see the same value. A balance read at height `h` generates block `h + 1`, so it draws on the work of the native period before the one `h + 1` falls in: `balance + balance * 2 * work / totalWork`, with the generator's work clamped to the total. Without the feature or the address, or with no total work, balances are unchanged.

Consensus reads `work:<periodStart>:<generator>` and `work:total:<periodStart>` through `Blockchain.stateAt(blockId)`, the state at the balance's reference. A new key block is validated before `processBlock` discards the microblocks after its reference, and plain `accountData` still sees them, so a `settle` in a late, unreferenced microblock of a period's last block would otherwise boost the next block on some nodes only. `BlockchainUpdaterImpl.stateAt` cuts the liquid block at the reference with `liquidBlockOf`, as `balanceSnapshots` does. A historical query for an older key block reads the persisted state, which is correct only while `settle` never rewrites a closed period's entries. Contract and consensus must therefore share native period starts: the contract gets them from Ride V10 `generationPeriod`, and the old deployment-configured first height and period length are gone. Commitments come from the native committee through `isCommittedGenerator(generator, height)`, which answers for the period containing any height of the current or next period and false otherwise, so it only reads cached committees. `startBoost` passes the next period's start and `settle` the current height, as Hearth checks `committedGenerators` in StartBoost and Settle. ride-runner's blockchains report no committee, so it cannot evaluate these checks. The dApp key can still upgrade the script and so redistribute up to three times every committed generator's weight; treat it as a consensus authority.

Tests use 32-block native periods (`boostSettings`), whose first period after the zero period starts at 33. Once any generator commits, only committed generators may mine, so the fixtures commit the miner (`defaultSigner`) with each beneficiary through `commit` and `advanceCommitted`.

## Verification

Run `sbt "node-tests/testOnly *CollateralRegistrationTest *InvokeExpressionTest" "lang-tests/testOnly *FunctionComplexityDocTest *ObjectTypesDocTest"` for the focused checks and `sbt checkPR` for the full gate. Use the fixtures' historical validation times for Intel certificates and CRLs. See the [fixture README](../../node/tests/src/test/resources/hearth/README.md) for the synthetic PKI and quote. Live rollout needs a real quote bound to the Waves challenge and matching Intel collateral with a common validity window.

## DCAP verification benchmark

From the worktree root, run `sbt "benchmark/Jmh/run -p fixtures=$PWD/node/tests/src/test/resources/hearth .*HearthDcapBenchmark.*"`. The quote benchmarks use a 16 KiB synthetic quote, 32,767-byte root and PCK CRLs, and two 8 KiB PCS bodies for full verification. The chain benchmark validates the PCS signer against the root and its 32,767-byte CRL.

| Native function | Ride complexity | Mean on JDK 17 (µs/op) | Time relative to `p256Verify` |
| --- | ---: | ---: | ---: |
| `p256Verify` | 43 | 31.3 | 1.00× |
| `dcapIssuerRole` | 100 | 2.2 | 0.07× |
| `parseDcapCollateralMetadata` | 500 | 15.9 | 0.51× |
| `validateX509Crl` | 500 | 31.8 | 1.02× |
| `validateCertificateChain` (V10) | 43 | 36.1 | 1.15× |
| `tdxQuoteCollateralKeys` | 1000 | 68.0 | 2.17× |
| `verifyTdxQuote` | 3000 | 219.3 | 7.01× |
| `ed25519Verify` | 500 | Pending | Pending |

The recommendation is to keep the listed costs for the six new Ride V10 primitives. The five measured primitives have larger complexity ratios than their measured time ratios. Keep the Ed25519 cost provisional until it is benchmarked. V10 `validateCertificateChain` shares the signature primitive's cost and took 15% longer with this chain. The benchmark uses warm, repeated inputs. Measure fresh certificate and CRL inputs before lowering any of the DCAP costs.
