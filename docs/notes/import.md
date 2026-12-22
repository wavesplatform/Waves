---
purpose: Reference for importing blocks, verifying persisted state, understanding the append path and RocksDB layout, and profiling import performance
---

# Blockchain import

Use [Importer.scala](../../node/src/main/scala/com/wavesplatform/Importer.scala) for CLI and resume behavior, [application.conf](../../node/src/main/resources/application.conf) for defaults, and [RDB.scala](../../node/src/main/scala/com/wavesplatform/database/RDB.scala) for the storage version and column families.

[Run and verify](#run-and-verify) · [Snapshots and hashes](#snapshots-and-hashes) · [Append path](#append-path-and-shutdown) · [Storage](#rocksdb-layout) · [Measurement](#measure-an-import) · [JProfiler](#profile-with-jprofiler)

## Run and verify

Stop the node before opening its database with the importer or an offline utility. Use the same network and database directory for all commands. These examples assume a block export named `blocks` and an optional matching snapshot export named `snapshots`.

```sh
# Import through a target height, then inspect the highest persisted block.
waves import -c node.conf -i blocks -h 3900001
waves util state-hash -c node.conf

# Check a specific persisted height.
waves util state-hash -c node.conf 3900000

# Resume to the end of the export using transaction snapshots.
waves import -c node.conf -i blocks -s snapshots
```

**Check the height in the state-hash JSON before copying a checkpoint.** The import summary counts successful appends. Normally, accepting the next block persists the previous liquid block. To make height `H` durable, supply a valid successor and import through at least `H + 1`. A rejected successor can leave `H` liquid.

On shutdown with NG active and a liquid block present, the importer tries to persist it by submitting an empty successor on the appender thread. That successor has no state hash. Once light-node block fields are required, [BlockDiffer](../../node/src/main/scala/com/wavesplatform/state/diffs/BlockDiffer.scala) checks the hash even with verification disabled. The shutdown attempt can therefore fail. Always compare runs at the same **persisted** height.

| Option | Behavior |
| --- | --- |
| `-i`, `--input-file` | Required. Local path, URL or `-` for stdin. Use a seekable file or HTTP source for repeatable resumes. |
| `-h`, `--height` | Positive target height. Omit to read to EOF. If already reached, the importer skips the offset scan, input streams and reader thread. |
| `-s`, `--snapshots-file` | Apply matching transaction snapshots instead of executing transactions. |
| `-f`, `--format` | Use `BINARY` (default) or `PROTOBUF` to match the export. This affects resume positioning. |
| `-q`, `--max-queue-size` | Maximum queued blocks, default 100. Increasing it also raises the potential memory cost of parsed blocks and snapshots. |
| `--compact-tx-meta` | Merge the transaction ID index after reading blocks. Off by default. Allow extra disk space roughly equal to the current size of `tx-meta`. |
| `-n`, `--no-verify` | Disables signature verification in the appender. Keep verification enabled for validation runs. |

### Resume and input failures

[Exporter.scala](../../node/src/main/scala/com/wavesplatform/Exporter.scala) starts at height 2. Each block record has a four-byte big-endian length and a payload. Binary exports use legacy bytes for older blocks and protobuf for newer ones. Each snapshot record contains one length-prefixed protobuf snapshot per transaction, in transaction order, inside an outer length prefix. Empty blocks still have a snapshot record.

- For `BINARY`, the importer sums persisted block sizes plus four bytes per record, excluding genesis. Check `Opening import file: ..., offset=N` in the log. Stdin ignores the byte offset, so a resumed binary stream must already start at the expected record.
- For `PROTOBUF`, the reader skips previously imported block records from the beginning. The snapshot stream also skips persisted heights when it opens. The reader's skip loop advances **both** streams again. For paired protobuf and snapshot files, start from genesis. To resume with snapshots, use a matching binary block export.
- A parse exception reaches the appender through the queue and aborts the import. A short length prefix or payload can end the read loop like EOF. If the run finishes early, inspect both files, the last accepted height, byte-count messages and the first validation error. Repeated parent mismatches suggest the wrong chain or offset.

## Snapshots and hashes

| Data | Control | Consequence |
| --- | --- | --- |
| Transaction snapshot input | Importer `-s` | Selects the block application path. Without it, transactions execute locally. |
| Persisted transaction snapshots | `waves.db.store-transaction-state-snapshots = true` by default | Set to `false` to skip serialization and writes to `tx-snapshot`. This works with either input mode. |
| Debug state hash | Always written | Stored with each persisted block. Appending after genesis requires the preceding debug hash. |
| Block state hash | Computed during block application | Used for protocol validation and exposed as `snapshotHash` in debug state-hash JSON. |
| RocksDB read snapshot | Database read consistency | Availability depends on in-place updates. It is independent of transaction snapshot storage. |

Disabling storage leaves existing transaction snapshots readable. Re-enabling it only covers subsequent writes. Historical REST and gRPC snapshot queries, light peers and snapshot export need the corresponding records. Block-only export still works. [History](../../node/src/main/scala/com/wavesplatform/history/History.scala) accepts a persisted snapshot set only when its count matches the block's transaction count. An empty block has a valid empty set. Light-node rollback can replay a block without stored snapshots by executing its transactions.

A debug hash lookup can return no result for a future height or the liquid tip. The REST route returns 404 in that case. Use `waves util state-hash -c node.conf` offline to inspect the persisted tip.

## Append path and shutdown

1. The reader parses records and schedules signature and VRF prechecks. VRF prechecks use `PoSSelector.hitSourceHeight` and populate `CachedVrf`. The appender can verify a cache miss itself.
2. The single appender consumes the bounded queue and checks the parent. Normal execution calls `BlockDiffer.prepareCaches` to batch-load accounts and orders. Snapshot application bypasses that preparation, so compare point reads and multi-gets when diagnosing a slow `-s` run.
3. [Caches.scala](../../node/src/main/scala/com/wavesplatform/database/Caches.scala) resolves previous values. [RocksDBWriter.scala](../../node/src/main/scala/com/wavesplatform/database/RocksDBWriter.scala) builds one batch across families. [RW.scala](../../node/src/main/scala/com/wavesplatform/database/RW.scala) sorts operations stably for insertion locality, preserving original order when the batch contains a range delete.

Keep blockchain reads under `readerLock`. A native `hitSource` read can outlive a thread interrupt. Queue writes and blocking input reads must stay outside the lock so shutdown can drain state access. Submit the shutdown successor on the same appender scheduler as all other writes. Stop probe polling before closing RocksDB. See [blockchain updater locking](blockchain-updater.md).

## RocksDB layout

Storage version **6** uses one directory per column family under `waves.db.directory`. The read-only version check precedes writable open because opening can create missing families. Use a fresh directory or a version 6 archive. Version 5 has different key ordinals and address transaction records, so it requires a rebuild.

[KeyTag.scala](../../node/src/main/scala/com/wavesplatform/database/KeyTag.scala) assigns the family and ordinal for each key. Append new tags to preserve existing ordinals. The ordinal test in `RWSpec` guards against accidental reordering. [Keys.scala](../../node/src/main/scala/com/wavesplatform/database/Keys.scala) defines the byte layouts. The open database resolves each key's family to its own handle. The cache column identifies the shared cache or the family with its own cache.

| Family | Contents and access pattern | Cache |
| --- | --- | --- |
| `default` | Current balances, asset holders, current order fills, WAVES balance history and other state | Main |
| `data-current` | Latest account data by address and key, including update height | Main |
| `data-history` | Data versions by height, address and key | Main |
| `asset-balance-history` | Balance versions by height, asset and address | Main |
| `order-fill-history` | Previous fill by replacement height and order ID | Main |
| `by-height` | Block metadata, both state hashes, carry fee and other per-height records | Main |
| `tx` | Transactions by height and transaction number | Own |
| `tx-meta` | Transaction ID to metadata and location | Own |
| `tx-snapshot` | Optional transaction snapshots by height and transaction number | Own |
| `api` | Address transaction and lease indexes, NFTs, Ethereum metadata and generator balances | API |
| `invoke-results` | Stored invocation results by height and transaction number | API |

Most keys start with a two-byte tag. In `by-height`, a four-byte height precedes the tag so records for one height stay together. Tag-first families use a two-byte SST partitioner. A diagnostic that decodes the first two bytes as a tag must special-case `by-height`.

The address transaction index stores seven bytes per transaction (one for type, two for transaction number and four for encoded size). The reader derives the count from the value length. Missing asset change lists and generator balances represent empty collections. Transaction metadata includes spent complexity. Rollback clears position-based invoke results and transaction snapshots even when the current configuration disables writes.

### History and rollback

- Each account data history record stores the value at that height and a pointer to the previous height. The current record supplies the height for the next write. For keys missing from the account data cache, `loadEntryHeights` batches reads of current records. The height prefix identifies changed keys during rollback and cleanup.
- Asset history links versions through predecessor heights. The asset holder index retains addresses whose balance returned to zero so historical distribution can still find them. Long predecessor chains can make older queries expensive.
- A replacement archives the previous order fill once per height. Rolling back a first fill removes the current key. Rolling back a replacement restores the archived fill.

See [rollback and pruning](rollback.md) for retention limits and cleanup rules.

### Import settings

Only imports with **no extensions and no cleanup interval** use the standalone settings. On `default` and `data-current`, the importer merges four write buffers, allows six per family and sets a 512 MiB base-level target. At the default 128 MiB per buffer, those two families alone can use 1.5 GiB before overhead. Other families have separate memtables.

Only standalone `data-current` enables in-place updates. These can disable RocksDB read snapshots across the database. Reverse scans on `default` and `api` require pinnable memtable values. Normal opens and imports with extensions or cleanup preserve read snapshots.

| Setting under `waves.db.rocksdb` | Default | What to check |
| --- | --- | --- |
| `main-cache-size` | `2G` | Shared by the six main families. Distinguish this block cache from the application's `waves.db.max-cache-size`. |
| `tx-cache-size`, `tx-meta-cache-size`, `tx-snapshot-cache-size`, `api-cache-size` | `16M` each | Index and filter blocks can be pinned. Actual usage can exceed the configured capacity. Count each shared cache once. |
| `max-total-wal-size` | `2g` | Normal opens use this WAL flush threshold. Imports use automatic sizing and wait for all column families to flush before closing RocksDB. |
| `max-open-files` | `512` | Compare table opens and native memory. With `-1`, table readers can accumulate over a long run. |
| `bottommost-file-compaction-delay` | 86,400 seconds on `tx`, `tx-snapshot` and `invoke-results` | Defers `BottommostFiles` rewrites. Ordinary leveled compaction remains active. Families absent from the effective map use zero. |
| `enable-statistics` | `false` | Enable for RocksDB counters and histograms. Keep the setting consistent across comparisons. |

Apply compaction delays to both import and normal startup. Values are seconds from 0 to 4,294,967,295. Unknown family names fail at open. Check the effective values in the latest `OPTIONS-*` file.

`default`, `api` and `data-current` use a ten-byte capped prefix extractor for address scans and pin L0 index and filter blocks. The other families disable L0 pinning. The prefix Bloom ratio in memtables is 0.10 for `data-current` and 0.25 for `default` and `api`. The remaining families do not use prefix Bloom filters. `tx-meta` uses whole-key filtering with a 0.02 memtable Bloom ratio, 2 KiB data blocks and partitioned filters. Avoid calling `optimizeForPointLookup` after configuring the table because it replaces the block cache and the table settings.

Standalone imports disable automatic compaction for `tx-meta`. Normal node opens and imports with concurrent readers enable it. To merge the index before the next node start, pass `--compact-tx-meta` on the final import stage or stop the node and run `waves util compact-tx-meta -c node.conf`. The importer runs the optional compaction before the shutdown hook persists the last liquid block.

## Measure an import

1. Choose a repeatable range. Testnet heights 170,001–200,001 exercise large transaction batches. Heights 2,146,124–2,176,100 exercise dApp execution. For long-run memory growth, compare uninterrupted and restarted runs through the same mainnet window, such as 3.9M–4.6M.
2. Record the revision, network, input files, JVM, effective configuration, verification flags, profiler settings and persisted starting height. Copy the closed database, including every family directory. Start each variant from a fresh copy. Repeat small differences and report both elapsed time and transactions per second.
3. Verify the block ID, debug state hash and snapshot hash at the same persisted height. For the same layout, input mode and storage settings, compare entry counts and digests of ordered key/value pairs per family. Prefix each key and value with its four-byte big-endian length. Use the configured family paths on read-only opens. Across layouts or execution modes, compare logical state and relevant indexes separately.
4. Save the node log, RocksDB `LOG` and rotated logs, `OPTIONS-*`, `CURRENT` and the matching `MANIFEST-*` before reopening. Record peak disk use, RSS, GC, stalls and pending compaction. Report deferred maintenance separately from import time.

### Interpret RocksDB data

| Question | Measurement |
| --- | --- |
| How much space does each family occupy? | Measure its directory after shutdown. For live SST bytes from logs, track successful `table_file_creation` and `table_file_deletion` events by file number from an empty database or a known starting inventory. Cross-check against the last per-family `Sum` rows. |
| Where do reads cost time? | Sum `Count × Average` across each family's file-read latency levels. Divide microseconds by one million. Compare deltas between dumps for a specific window. Read counts alone miss the difference between cheap and expensive lookups. |
| What generated the writes? | Join `compaction_started` and `compaction_finished` by job within each session. Attribute bytes by family and reason. Sum successful table creations for total SST output, including flushes and recovery. File moves add no rewritten bytes. |
| What is the write amplification? | Report SST bytes divided by logical bytes, or include WAL bytes in the numerator and label it. For per-family rewrite cost, use (flush bytes + compaction output) / flush bytes. These ratios have different denominators. |
| Which key tags caused rewrites? | Match output file numbers to the same database's manifest. Attribute a tag-first file only when both endpoint tags agree. Decode with that build's `KeyTag` ordinals. Keep mixed files and `by-height` separate. |

The default RocksDB dump interval is 600 seconds. Periodic dumps can miss the end of a run. Capture counter deltas per session. The cumulative compaction write line includes flushes. Read and background job times overlap other work, so their sum does not predict elapsed time saved.

### Profile with JProfiler

Start the agent with `-agentpath:<agent-library>=config=<session.xml>`. Add this action alongside `startRecording` in the session's `jvmStart` trigger.

```xml
<startProbeRecording name="com.wavesplatform.metrics.ImportProbe" events="false" />
```

Keep per-block events and allocation recording off for throughput measurements. Use `jpcontroller -n <pid>` and `saveSnapshot <path>` for intermediate captures. Opening another profiling session can replace the active recording settings.

[ImportProbe.scala](../../node/src/main/scala/com/wavesplatform/metrics/ImportProbe.scala) groups append payloads into 50,000-height ranges. Find it under **JVM & Custom Probes** or `custom:com.wavesplatform.metrics.ImportProbe`.

- Height, block and transaction rates, script complexity, state-cache statistics and RocksDB property gauges work without RocksDB statistics. Gauges include L0 files, pending compaction, cache and memtable usage, and running jobs.
- RocksDB ticker and histogram rates require `enable-statistics = true`. Compare get, multi-get, write, seek and stall time. SST reads and table opens include background threads and can exceed one second per second.
- For probe changes, read `rocksdb.num-files-at-level0` with `getProperty` and parse its string value. The probe reports byte rates in bytes per second and large sizes in MB to fit 32-bit telemetry values.

### Diagnose slow ranges

| Symptom | Check |
| --- | --- |
| Appender busy, little time in RocksDB | Compare script complexity per second and transaction mix. Profile [RIDE evaluation](ride-evaluator.md) on invocation-heavy ranges. On large blocks, check for indexed traversal of transaction lists and eagerly formatted log messages. |
| Throughput improves after restart | Compare pinned cache usage, table opens, RSS, swap and GC at the same heights. A short replay from a checkpoint can hide memory growth. |
| Account script eviction dominates CPU | The weighted cache stores only present scripts. Caching misses at zero weight makes eviction scan past them. Check eviction cost separately from `AccountScriptInfo.memSize`. |
| Heavy filter reads | Check `rocksdb.block.cache.filter.bytes.insert` and filter hit rate. The table configuration partitions indexes and filters so a lookup can load just the relevant partition. |
| Low throughput with snapshot input | Compare `rocksdb.db.get.micros` and `rocksdb.db.multiget.micros` over the same blocks with and without `-s`. Keep snapshot storage and verification settings fixed. |
