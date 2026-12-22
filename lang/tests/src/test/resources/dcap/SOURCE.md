# DCAP parser fixtures

Copied unmodified from `hearth-node-jvm` at `04956b2e6` (`node/tests/src/test/resources/dcap/`), where its `SOURCE.md` records their origin.

- `quotev3.hex`, `quotev4.hex` and `quotev5.dat` are real DCAP quotes (v3 SGX, v4 TDX TD 1.0, v5 TDX TD 1.5) from `automata-network/automata-dcap-attestation` (`rust-crates/samples/`, MIT licensed). `quotev4.hex` carries trailing bytes after the quote's declared signature length.
- `tcb_info_v3_sgx.json` is a real Intel SGX TCB Info V3 response from the same repository (`solana/automata-dcap-framework/zk/p256-sp1/lib/src/tests/samples/`, MIT licensed).
- `testnet-startboost-51018.hex` is the TDX quote of the Hearth testnet StartBoost at height 51018.
- `testnet-tcb-info-b0c06f000000.json` and `testnet-qe-identity.json` are the PCS responses (`tcbInfo` or `enclaveIdentity` with its signature) for the TDX TCB Info V3 (FMSPC `b0c06f000000`) and TD QE Identity V2 of the Hearth testnet UpdateCollateral at height 49277, valid from 2026-10-14 to 2026-11-13 (`tcbEvaluationDataNumber` 20).
