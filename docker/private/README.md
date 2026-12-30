# Waves private node

The image is useful for developing dApps and other smart contracts on Waves blockchain.

## Getting started

To run the node,\
`docker run -d --name waves-private-node -p 6869:6869 wavesplatform/waves-private-node`

To view node API documentation, open http://localhost:6869/

## Preserve blockchain state

If you want to keep the blockchain state, then just stop the container instead of killing it, and start it again when needed:\
`docker stop waves-private-node`
`docker start waves-private-node`

## Configuration details

The node is configured with:

- faster generation of blocks (**10 sec** interval)
- Feature 27 pre-activated, enabling deterministic finality, finality improvements, Ride V10 and Work Boost
- custom chain id - **R**
- api_key `waves-private-node`
- default miner account with all Waves tokens (you can distribute these tokens to other accounts as you wish):
  ```
  rich account:
      Seed text:           waves private node seed with waves tokens
      Seed:                TBXHUUcVx2n3Rgszpu5MCybRaR86JGmqCWp7XKh7czU57ox5dgjdX4K4
      Account seed:        HewBh5uTNEGLVpmDPkJoHEi5vbZ6uk7fjKdP5ghiXKBs
      Private account key: 83M4HnCQxrDMzUQqwmxfTVJPTE9WdE7zjAooZZm2jCyV
      Public account key:  AXbaBkJNocyrVpwqTzD4TpUY8fQ6eeRto9k1m2bNCzXV
      Account address:     3M4qwDomRabJKLZxuXhwfqLApQkU592nWxF
  ```

Full node configuration is available on Github in `waves.custom.conf`: https://github.com/wavesplatform/Waves/blob/HEAD/docker/private/waves.custom.conf

## Hearth registry

The image carries the Hearth registry dApp and the `hearth` toolkit. The published `wavesnode` image predates Ride V10, so build both images from this checkout first:\
`docker/private/hearth/build.sh` (add `--no-stage` to reuse the files a previous `sbt stageForDocker` staged)

Then start the node and bring the registry to a working state:
```
docker run -d --name waves-private-node -p 6869:6869 wavesplatform/waves-private-node:hearth
docker exec waves-private-node hearth up
docker exec -d waves-private-node hearth commit --watch
docker exec waves-private-node hearth boost
```

`hearth up` deploys `collateral.ride`, calls its one-time `setup` (DCAP root certificate, StartBoost allowlists, initial Cred supply to the miner account), registers the DCAP collateral and commits the miner to the next generation period. Its defaults use the bundled devnet kit: a synthetic PKI, collateral valid until 2036 and a synthetic TDX quote, so no TDX hardware is needed. `hearth boost` then binds that quote to a fresh challenge and enclave key and registers the enclave for the next period, after which `reserve` and `settle` accept it; the enclave's Ed25519 key is saved in the container under `/var/lib/waves/hearth`.

For real TDX quotes, set the registry up with the Intel root and a policy for your dstack deployments, then register Intel PCS collateral from a directory (`hearth help` lists the file names):
```
docker exec waves-private-node hearth setup --root intel --policy /path/in/container/policy.json --supply 100000000000000
docker cp collateral waves-private-node:/tmp/collateral
docker exec waves-private-node hearth collateral /tmp/collateral
```
The policy file has `os`, `compose` and `kms` arrays of 32-byte hex values. Use SHA-256 of the concatenated MRTD and RTMR0–2 for each OS entry, the dstack `compose_hash` for each compose entry, and SHA-256 of the hex-decoded `key_provider_id` for each KMS entry. Run `hearth policy /path/in/container/policy.json` to replace the lists on an initialized registry. Operators pass the exact `mr-config.json` bytes alongside the quote reference in `startBoost`.

`setup` runs once per chain, so pick the root before the first run. Intel TCB Info, QE Identity and PCK CRLs expire about monthly; rerun `hearth collateral` with fresh files.

The registry is account 1 of the node wallet, `3MGqWUDyZuENhGUK7MqcavBbgtTgfMeDzUW`, which `hearth-registry-address` names so its work ledger boosts generating balances. Its verifier accepts only self-invokes and `SetScript`, so the toolkit signs with the node wallet through the API key.

`startBoost` and `settle` need committed generators, and once anyone commits, only committed generators mine, so keep `hearth commit --watch` running or the chain stops at the first period nobody committed to. A period is 1000 blocks; on a fresh volume, `-e JAVA_OPTS=-Dwaves.blockchain.custom.functionality.generation-period-length=100` shortens it.

For public networks, see [Deploy Hearth on stagenet and testnet](../../docs/notes/hearth-deployment.md).
