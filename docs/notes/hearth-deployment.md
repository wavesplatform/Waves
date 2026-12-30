---
purpose: Deploy and initialize Hearth on stagenet and testnet and obtain Intel TDX attestation evidence
---

# Deploy Hearth on stagenet and testnet

The [network settings](../../node/src/main/scala/com/wavesplatform/settings/BlockchainSettings.scala) select the registry that consensus reads. The tool checks for active feature 27 before writes.

| Network | Chain ID | Registry |
| --- | --- | --- |
| Stagenet | S | `3MWSH3yxv6ctdL1hDPrbzFi5mg2Drhwp7hv` |
| Testnet | T | `3N65eznrQtQZ4TvDoZdkDciT3GC1wpW1rBb` |

Mainnet is unsupported. Its settings lack a Hearth registry. Enabling Work Boost requires consensus agreement on a registry address and activation of feature 27. Changing the REST URL alone cannot enable it.

## Deploy and initialize

Run [deploy.sh](../../docker/private/hearth/deploy.sh) from the checkout with Bash, Docker, jq, curl and OpenSSL. Use a trusted local Docker daemon. The pinned Waves 1.7.0 image runs UtilApp offline to compile the checkout's contract and sign transactions. Enter the raw Base58 private key at the hidden prompt. The launcher reads it through stdin. The script checks the signed sender and chain ID before broadcasting. Set `HEARTH_NODE` to override the network's REST endpoint.

Choose one network at a time. Every write command previews fees without signing unless the last argument is `--broadcast`. Deploy replaces a different script and skips identical bytecode.

```bash
tool=docker/private/hearth/deploy.sh
net=stagenet  # repeat with testnet and the corresponding addresses and keys
"$tool" "$net" status
"$tool" "$net" deploy
"$tool" "$net" deploy --broadcast
"$tool" "$net" setup "$RECIPIENT" policy.json
"$tool" "$net" setup "$RECIPIENT" policy.json --broadcast
"$tool" "$net" status
"$tool" "$net" collateral "$UPLOADER" ./intel-collateral --broadcast
```

Set `RECIPIENT` to a separate treasury address on that network. Setup pins the Intel SGX Root CA and issues 1,000,000 Cred once. Pass a positive integer after the policy filename to override the supply in units of 0.00000001 Cred. Use the registry key for deploy, setup and policy changes. Keep this key secure because it can change consensus work balances through script upgrades.

Build `policy.json` from independently approved [dstack measurements](https://cloud.phala.com/reference-values/measurements). Each of the three arrays takes up to 32 hex strings of 32 bytes each. For `os`, hash the concatenated raw MRTD and RTMR0 through RTMR2 with SHA-256. For `compose`, use the compose hash. For `kms`, hash the hex-decoded `key_provider_id` with SHA-256. To defer approval, use `{"os":[],"compose":[],"kms":[]}`. This blocks all boosts until you run `"$tool" "$net" policy policy.json --broadcast` with populated lists.

Use a separate funded, unscripted `UPLOADER` address and its key for collateral.

## Verify the Intel root

Setup uses the bundled certificate and checks its SHA-256 fingerprint. To independently confirm its origin, download the **Provisioning Certification Root CA** from [Intel PCS v4](https://api.portal.trustedservices.intel.com/content/documentation.html) and compare it byte for byte from the repository root.

```bash
curl -fsS https://certificates.trustedservices.intel.com/Intel_SGX_Provisioning_Certification_RootCA.cer -o intel-root.cer
cmp intel-root.cer node/tests/src/test/resources/hearth/intel-root.der
openssl x509 -inform DER -in intel-root.cer -noout -subject -dates -fingerprint -sha256
```

Stop before setup if the files differ. The expected SHA-256 is `44a0196b2b99f889b8e149e95b807a350e7424964399e885a7cbb8ccfab674d3`. Intel's similarly named `IntelSGXRootCA.der` contains the root CRL.

## Obtain a real quote

The deployment tool installs the registry. The operator's workload running inside a dstack TDX VM must obtain the hardware quote. Use a preliminary quote to identify the platform and prepare collateral. Request a fresh quote for registration after the collateral is on-chain.

1. Choose a validator committed for the next period. Generate the enclave Ed25519 key inside the VM and keep the private key there.
2. Build the [Hearth report data](hearth-chain-contract.md#startboost) for the target network using the registry, operator, validator, next period start, recent challenge height and block VRF. Append the raw 32-byte enclave public key to the 32-byte challenge digest. Set `REPORT_DATA_HEX` to the 128 hex characters encoding these 64 bytes.
3. With the [dstack guest socket](https://github.com/Dstack-TEE/dstack/blob/next/sdk/curl/api.md) mounted in the workload, request the quote using the plain report data. The following example requires Bash, curl, jq and xxd.

```bash
(
  set -euo pipefail
  [[ $REPORT_DATA_HEX =~ ^[0-9a-fA-F]{128}$ ]] || exit 1
  curl -fsS --unix-socket /var/run/dstack.sock http://dstack/GetQuote \
    -H 'Content-Type: application/json' \
    -d "$(jq -nc --arg data "$REPORT_DATA_HEX" '{report_data:$data}')" |
    jq -er '.quote | select(test("^([0-9a-fA-F]{2})+$"))' |
    xxd -r -p > quote.bin
)
```

4. Obtain the exact UTF-8 dstack v3 MR config document from the workload's deployment tooling. Preserve the bytes bound to `mrConfigId`, including whitespace. Confirm the [Waves quote framing](tdx-pck-certificate-chain.md) before uploading. Some producers include trailing padding or a NUL in the PEM chain that Waves rejects.
5. Upload the quote as a binary Data entry and invoke [startBoost](hearth-chain-contract.md#startboost) with the matching MR config and signer IDs while the challenge is among the preceding 99 blocks. The operator must implement these steps separately. The private Docker `hearth boost` command produces synthetic evidence.

## Obtain fresh collateral

Read the six-byte FMSPC from the quote's PCK leaf certificate using a DCAP parser. Set `FMSPC` to its 12 hex digits. Set `CA` to `platform` or `processor` according to the PCK issuer. Use the [Intel PCS v4 API](https://api.portal.trustedservices.intel.com/content/documentation.html) to fetch the following files.

```bash
(
  set -eu
  mkdir -p intel-collateral
  cd intel-collateral
  pcs=https://api.trustedservices.intel.com
  curl -fsS https://certificates.trustedservices.intel.com/IntelSGXRootCA.der -o root-crl.der
  curl -fsS "$pcs/sgx/certification/v4/pckcrl?ca=$CA&encoding=der" -o pck-crl.der
  curl -fsS "$pcs/tdx/certification/v4/tcb?fmspc=$FMSPC" -D tcb.headers -o tcb-response.json
  curl -fsS "$pcs/tdx/certification/v4/qe/identity" -D qe.headers -o qe-response.json
)
```

Prepare the remaining six files in `intel-collateral/` before invoking `collateral`. The downloads above are raw responses.

| File | Source |
| --- | --- |
| `pck-issuer.der` | Convert the second certificate in the quote's PCK chain to DER. |
| `tcb-signer.der` | URL-decode the `TCB-Info-Issuer-Chain` response header and convert its first PEM certificate to DER. Verify the QE response's `SGX-Enclave-Identity-Issuer-Chain` uses the same signer for this tool. |
| `tcb.json`, `qe.json` | Extract the exact signed inner objects `tcbInfo` and `enclaveIdentity` from the respective responses. Preserve every byte from the opening brace through the matching closing brace. Reformatting with jq or appending a newline can invalidate the signature. |
| `tcb.sig`, `qe.sig` | Hex-decode each response's `signature` field into raw 64-byte r and s concatenated in that order. |

Check the validity windows of both CRLs and both signed bodies against chain time. Register the files with the uploader command above and renew them before expiry. The [test fixtures](../../node/tests/src/test/resources/hearth/README.md) include historical and synthetic evidence and cannot substitute for fresh collateral.
