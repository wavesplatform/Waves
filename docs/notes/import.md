---
purpose: Implementation notes for the blockchain importer (Importer.scala) and the block append path it drives, including how to measure it
---

# Importer

## Reader shutdown

When the target height is already reached, skip the offset scan, input streams and reader thread. The reader's VRF precheck calls `blockchain.hitSource`, which can be inside a native RocksDB read when the appender finishes. Interrupting the reader does not interrupt that read. Keep reader access to blockchain state under `readerLock` so both normal completion and the shutdown hook wait for it before closing RocksDB. Keep blocking input reads and queue writes outside the lock.

## Measuring an import

A full import takes hours, so measure a slice instead. Import once to a height just before a heavy stretch (`waves import -c <conf> -i <blocks-file> -h <height>`), copy the resulting `data` directory, then time each variant importing from a fresh copy of it to the same height. Testnet 170001 to 200001 holds load-test blocks of up to ~1 MB (6.7M transactions in 30k blocks) and runs in about 4 to 5 minutes. Identical runs differ by up to 5%, so a smaller difference needs repeated runs before it means anything.

Check every variant for correctness by digesting the resulting database: entry count and a hash over all key/value pairs, per column family, opened read-only. The node puts each column family in its own subdirectory (`cf_paths`), so a read-only open needs those paths set too. Imports that append the same blocks must leave byte-identical databases; executing transactions and applying exported snapshots (`-s`) already leave different `default` and `api` column families.

The importer logs the file offset it starts reading from (`Opening import file: ..., offset=N`). The blocks file is a sequence of records, each a 4-byte big-endian length and a block (legacy bytes early in the chain, protobuf `PBBlock` later), so a throwaway `runMain` that seeks to such an offset and parses records can count transactions by type over a stretch without importing it.

Profile with the JProfiler agent started from a config file (`-agentpath:...=config=jprofiler_config.xml`), and take intermediate snapshots with `jpcontroller -n <pid>` (`saveSnapshot <path>`): attaching another session replaces the agent's settings and drops what it recorded. A periodic snapshot is a `<timer intervalTime="10" intervalTimeUnit="m">` trigger; the period is in attributes, and an unknown child element is ignored. On macOS, JProfiler's async sampling puts 40 to 50% of the appender into the `write` syscall under RocksDB's WAL while RocksDB's own timers measure a few percent, so take proportions from Linux profiles and the database share from RocksDB statistics.

`waves.db.rocksdb.enable-statistics = true` writes RocksDB statistics to `<data>/LOG`, but only every `stats_dump_period_sec` (600 s by default, not configurable here). `rocksdb.db.write.micros`, `rocksdb.db.multiget.micros`, `rocksdb.db.get.micros` and `rocksdb.sst.read.micros` show where the database time goes; the per column family `flush_started` events count the keys each family receives.

## Where the time goes

On the slice above, after the fixes below, the appender thread is busy almost all the time and splits roughly into: the RocksDB batch write (memtable inserts of ~2,200 keys per block, a quarter of the time), building that batch (`RocksDBWriter.doAppend`), batch-loading the accounts a block touches (`Caches.loadCacheData`, mostly SST reads for addresses missing from the block cache), and transaction execution. A larger block cache (`rocksdb.main-cache-size = 2G`) took 11% off; a larger `max-cache-size` did not help. Disabling the WAL did not help either: the write cost is the memtable, not the log.

Things that were slow for reasons unrelated to the work itself:

- cats `foldM` on a `Seq` reads elements by index, which is quadratic on a `List`, and block transactions are a `List`. Summing a block's fees with it took a fifth of the appender on large blocks.
- The root logger was at TRACE, filtered per appender, so every `log.trace` built its message (Base58 of every transaction id in `appendKeyBlock`). The root level now follows the appender levels.
- Error messages built eagerly on the hot path (`safeSum`'s source string Base58-encodes an address per balance change).
- Batch keys in program order: RocksDB's skiplist reuses the previous insert's position, so `RW` writes a batch sorted by key.
- The appender waited for the reader to parse the next hundred blocks; parsing now runs on its own thread. Whatever stops the reader, other than the end of the input, goes through the queue and is rethrown by the importer, so a corrupt file fails the import instead of ending it early.
- Every lookup that missed the block cache re-read a whole-file bloom filter (about 5 MB on `default` and `api`), 710 GB of filter reads in the first ten minutes of an import. Index and filter blocks are now partitioned (`kTwoLevelIndexSearch`, `partitionFilters`), so a miss reads a few kilobytes. `rocksdb.block.cache.filter.bytes.insert` in the statistics shows it.
- Block validation checked each VRF proof twice (`validateGenerationSignature`, `validateBlockDelay`), serially on the appender. `consensus.CachedVrf` keeps successful results, and the importer checks proofs ahead on the signature pool: a proof needs the hit source from 101 blocks back under fair PoS, so many run in parallel. Both take the hit source height from `PoSSelector.hitSourceHeight`, so they cannot drift apart.
- Comparing `Height`s went through an implicit conversion to `Ordered`, boxing the `Int` on every comparison, and the balance-at-height caches were keyed by `(Height, AddressId)` tuples, which box both fields in `equals` and `hashCode`.

Past height 2M testnet blocks are dominated by dApp invocations: from 2146124 to 2176100 (30k blocks, about 11 minutes), 94% of the appender is `InvokeScriptTransactionDiff`, so that stretch measures the RIDE evaluator rather than the importer (see `docs/notes/ride-evaluator.md`).

A full testnet import with all the changes, on an Apple silicon Mac with `rocksdb.main-cache-size = 2G`, reached height 2137047 in 51 minutes; `rocksdb.write.self` counts one write per block, which gives the height per statistics window. Up to about 1.8M the database took 15 to 25% of each window; past 2.15M it takes 4 to 5% (10 to 25 s per 10 minutes, no stalls, compaction keeping up), throughput drops to 50 to 180 blocks per second, and the rest is script execution. Block size is not worth tuning there: SST reads take 2 to 3 s per window, filter and index partitions mostly hit the cache, and the many data block misses are compaction reads, which bypass the cache.

## RocksDB write amplification on mainnet

The earlier December 2026 mainnet import on `scope-and-cfs-only` with zero compaction delay wrote 689.43 GiB of SSTs across seven RocksDB sessions on the same database. Compactions wrote 477.63 GiB, regular flushes 210.54 GiB, and startup and recovery 1.27 GiB. Logical writes and WAL writes were each estimated at about 427 GiB. Write amplification was about **2.61× including WAL** (`(SST bytes + WAL bytes) / logical bytes`) and **1.61× for SSTs alone**.

Match `compaction_started` and `compaction_finished` by job within each `LOG` or `LOG.old.*` file to attribute output bytes to a column family and a compaction reason. Sum successful `table_file_creation` events for SST bytes, including flush and recovery output. The mainnet run had RocksDB statistics disabled, so the logical and WAL totals are estimates from the periodic log dumps and retained WAL and flush data. For the next test, enable statistics and capture the logical and WAL byte counter deltas at the start and end of each session.

`BottommostFiles` compactions wrote 162.52 GiB. Four column families accounted for 156.09 GiB of that output, with equal aggregate input and output record counts in each family.

| Column family | `BottommostFiles` output (GiB) |
| --- | ---: |
| `tx` | 55.80 |
| `tx-snapshot` | 53.37 |
| `invoke-results` | 34.53 |
| `data-history` | 12.39 |

The `tx`, `tx-snapshot`, and `invoke-results` keys are ordered by height and transaction number, so non-overlapping SSTs can move between levels without a rewrite. The later `BottommostFiles` jobs zero RocksDB's internal sequence numbers once the entries are visible to every active RocksDB read snapshot. All 3,450 output SSTs for these three families had `largest_seqno=0`. For example, the first log shows `tx` job 29 rewriting one L6 SST in place, keeping all 438,728 records and changing its largest sequence number from 15,975,794 to zero. [RocksDB sequence-number optimization](https://github.com/facebook/rocksdb/blob/v11.8.1/db/compaction/compaction_iterator.cc#L1885-L1956)

The run used `bottommost_file_compaction_delay=0`. RocksDB can schedule these bottommost rewrites when a snapshot no longer protects records in the file. The delay sets the minimum file age in seconds for that compaction reason. Ordinary leveled compactions can still run. RocksDB JNI 11.8.1 accepted `bottommost_file_compaction_delay=86400` through `ColumnFamilyOptions.getColumnFamilyOptionsFromProps` and persisted it in the test database's `OPTIONS` file. [RocksDB option documentation](https://raw.githubusercontent.com/facebook/rocksdb/v11.8.1/include/rocksdb/advanced_options.h#L1252-L1262)

Set `waves.db.rocksdb.bottommost-file-compaction-delay` by column family in the config used for both import and node startup. Values are seconds, and omitted families use zero. To suppress `BottommostFiles` for the practical lifetime of the database, use the maximum of 4294967295 seconds (about 136 years) for the three append-heavy families. The delay leaves ordinary leveled compaction available for overlapping ranges and rollback deletes. [RocksDB compaction eligibility check](https://github.com/facebook/rocksdb/blob/v11.8.1/db/version_set.cc#L4379-L4454)

```hocon
waves.db.rocksdb.bottommost-file-compaction-delay {
  tx = 4294967295
  tx-snapshot = 4294967295
  invoke-results = 4294967295
}
```

### Dec 9–10 results

The full import on `bc31e510b9` ran in three sessions on one database. The RocksDB logs are `LOG.old.1796877515240542`, `LOG.old.1796878289582642`, and `LOG` under `../waves-mainnet-data/data/` relative to the main Waves checkout. The retained `OPTIONS` files confirm a delay of 86,400 seconds on `tx`, `tx-snapshot`, and `invoke-results`. All three sessions recorded zero `BottommostFiles` jobs, and the three families continued moving SSTs between levels without rewriting them. `data-history` had a delay of zero and also recorded zero jobs for that reason. The import was shorter than the delay, so the logs show the reduction during import. The amount of I/O that runs later is unknown.

| Metric | Earlier December import, zero delay | Dec 9–10, all three sessions |
| --- | ---: | ---: |
| Total SST writes | 689.43 GiB | 446.52 GiB |
| Regular flush output | 210.54 GiB | 210.24 GiB |
| Compaction output | 477.63 GiB | 235.94 GiB |
| `BottommostFiles` output | 162.52 GiB | 0 GiB |
| `default` ordinary compaction output | 258.40 GiB | 185.55 GiB |
| Estimated write amplification, SST only | 1.61× | 1.05× |
| Estimated write amplification, including WAL | 2.61× | 2.05× |

SST writes fell 35% and compaction output fell 51%. `default` used two memtables per flush and a maximum of four 128 MiB memtables. There were 450 two-memtable flushes, and ordinary compaction output for that family fell 28%. The build also enabled in-place updates and disabled concurrent memtable writes, so the effect of merging alone is unknown. RocksDB reported no write stalls in the periodic counters, and the logs contain no write-stop or write-delay messages. Detailed RocksDB statistics were disabled. The periodic WAL counters account for 422.69 GiB before the unlogged session tails, giving an estimated total of about 427 GiB.

To measure the individual settings, use the same block range and equivalent copies of the database. Vary the delay and `default` memtable settings independently. Test adding `data-history` to the delay separately. Keep WAL enabled and verify the final key/value digest and entry count per column family. Capture logical and WAL byte deltas, flush and compaction output by family and reason, write stalls, and pending compaction bytes. Measure at the end of import and after the delay expires and background compaction settles. [RocksDB memtable options](https://github.com/facebook/rocksdb/wiki/Basic-Operations)

## Mainnet import progress, Nov 25 vs. Dec 9–10

All seven Nov 25 sessions reported `1.6.6-12-g55b96a6a48` (`configurable updateIfPresent`, on `perf/scope-dedicated-cfs`). All three sessions of the final Dec 9–10 import reported `1.6.6-19-gbc31e510b9` on `only-scope-and-cfs` (worktree `scope-and-cfs-only`). Both imports reached height 5,487,700, with 5,487,699 persisted. The source logs are `waves.2026-11-25.0.log.gz`, `waves.2026-12-09.0.log.gz`, and `waves.2026-12-10.0.log.gz` under `../waves-mainnet-data/logs/`. The Dec 9 archive contains earlier builds before the final run that started at 17:19:49.

The builds share `e08f0c5182` (`Separate CFs`), including the original Scope evaluator and dedicated column-family layout. November adds one commit that exposes `waves.db.max-data-cache-size` and `waves.db.update-if-present`. The defaults in both builds give a 1M-entry account-data cache and update only existing cache entries. The importer logs leave any November cache overrides unknown. The December branch has eight commits after the split. Its first, `c10bd83f62` (`Use Dalek`), changes `curve25519-java` from 0.6.6 to 0.7.0-SNAPSHOT. The seven later commits cache script weights, reduce evaluator work on function lookup, arguments and declarations, change the Monix path for nested invokes, and tune RocksDB. The RocksDB main cache default rose from 512 MiB to 2 GiB and the `tx-meta` cache became 32 MiB. The saved November RocksDB logs ending at 5,187,000 and 5,300,000 show effective main caches of 2 GiB and 4 GiB respectively, with detailed statistics enabled. Use the logged settings when interpreting these runs.

Match `New height` timestamps for the same heights and use the `Imported ... in PT...` summaries across session boundaries to exclude restart gaps. At boundaries between 100-block checkpoints, use the printed session endpoint where available and interpolate otherwise. The table shows active importer time:

| Height range | Nov 25 | Dec 9–10 |
| --- | ---: | ---: |
| 1–400,000 | 0:00:41 | 0:00:39 |
| 400,000–1,400,000 | 1:00:26 | 1:06:00 |
| 1,400,000–1,600,000 | 0:11:00 | 0:10:48 |
| 1,600,000–2,100,000 | 1:01:22 | 1:04:07 |
| 2,100,000–2,400,000 | 0:26:53 | 0:25:43 |
| 2,400,000–3,882,260 | 6:01:45 | 5:25:36 |
| 3,882,260–3,900,000 | 0:07:49 | 0:12:37 |
| 3,900,000–4,629,003 | 2:57:58 | 5:52:31 |
| 4,629,003–4,634,914 | 0:01:47 | 0:01:47 |
| 4,634,914–5,000,000 | 1:39:58 | 1:25:36 |
| 5,000,000–5,300,000 | 1:29:03 | 1:10:36 |
| 5,300,000–5,487,700 | 0:45:49 | 0:38:22 |
| Full import | 15:44:31 | 17:34:21 |

December took the cumulative lead near 2.657M and was 29m 14s ahead at 3,882,260. November retook the lead near 3.964M and finished 1h 49m 51s ahead in active time. Including restart gaps, elapsed time from the first import file open to the final summary was 16h 34m 18s in November and 17h 46m 29s in December. From December's last restart at 4,634,914 through the end, December averaged 73.1 blocks/s against 60.5 in November. On the exact 5,261,983–5,300,000 slice, December took 9m 04s against November's 11m 26s, a 21% reduction in elapsed time.

The earlier Dec 8–9 run on `c10bd83f62` already took 5h 41m 27s from 3,900,000 to 4,626,500. November took 2h 57m 15s and the final December build took 5h 51m 11s over those heights. Most of the gap predates the later RocksDB and evaluator changes. The logs establish where the pace changed and leave the cause unclear. The `c10bd83f62` run starts in `waves.2026-12-08.0.log.gz` and ends in `waves.2026-12-09.0.log.gz`. Later sessions in that archive used intermediate builds.

### Replay the 3.9M slowdown

The Dec 10–11 replay on `cd0604ce5a` started a new process for each timed slice. The 3.9M checkpoint came from `bc31e510b9` in two sessions, with a restart at about 1.225M. The original slow December runs on `c10bd83f62` and `bc31e510b9` ran from genesis through the slow range in one session. Nov 25 restarted at 3,882,260 and again around 3.9M. The slow `bc31e510b9` run resumed at 4,629,003 with the same reported build and covered 4,630,000–4,634,900 in 1m 20s, close to November's 1m 24s. The retained JProfiler snapshot `import-1741400.jps` confirms that the original `bc31e510b9` process was profiled earlier in the run. It ends around 1.74M, so profiler activity during the slowdown is unknown.

The Dec 10 archive and Dec 11 `waves.log` show the same input offsets and block counts within each pair. The two shorter pairs below 4.2M and the 4.2M–4.6M pair differed by less than 1%. The 3.9M–4.6M replay took 2h 28m 42s with `always-update-data-cache=true` and 2h 34m 16s with `false` (3.7% slower). The comparable Nov 25 window took about 2h 46m 24s, and the original `bc31e510b9` window took 5h 35m 11s. The flag changes whether a write inserts an uncached key into the account-data cache after persistence. Both policies use the cache and look up previous heights from RocksDB for current cache misses. This replay measures cache admission on a reopened checkpoint and found no repeatable throughput gain from conditional updates. It leaves the cause of the original slowdown open.

To isolate the effect of reopening, compare an uninterrupted import through 4M with a same-build import stopped at `-h 3900001` and immediately resumed through 4M. Hold the JVM, effective RocksDB and state cache settings, verification flags, and profiler settings fixed. Capture GC time, RSS, appender CPU, RocksDB read and write time, and account-data cache misses across the overlap. A replay of `55b96a6a48` and `c10bd83f62` from the same 3.9M checkpoint can compare builds under the restarted conditions. For `55b96a6a48`, set `update-if-present = true` and set `max-data-cache-size` to ten times the common `max-cache-size` to match `c10bd83f62`. For final database digests at a named height, import one block beyond that height so it is persisted.

### Dec 11–12 continuous import

The continuous `cd0604ce5a` run took 5h 18m 25s from 3.9M to 4.6M (36.6 blocks/s). A single process started from the 3.9M checkpoint covered the whole window in 2h 28m 42s with `always-update-data-cache=true` (78.5 blocks/s) and 2h 34m 16s with `false` (75.6 blocks/s).

The continuous run's RocksDB `data/LOG` dump at 06:43:13 on Dec 12 (4,590,772 WAL writes) shows 830 MiB in the `tx` cache, 859 MiB in `tx-snapshot`, and 345 MiB in the shared `api`/`invoke-results` cache. All three are configured for 16 MiB each. Entries were almost entirely index and filter blocks. In the fast 4.2M–4.6M replay, `data-4600000/LOG` at 01:00:48 on Dec 11 (369,613 WAL writes since reopen) shows 41, 62, and 56 MiB respectively. Both runs reported zero cumulative write stalls and had detailed RocksDB statistics disabled.

`RDB` keeps table readers open with `max-open-files=-1`, enables L0 metadata pinning, and uses an LRU cache without a strict capacity limit. RocksDB also pins top-level partitioned metadata by default. This makes pinned metadata a candidate for the native memory growth, and the logs leave its impact on wall time unmeasured. As a config-only experiment, run continuously with `waves.db.rocksdb.max-open-files=512` and compare against `-1` from equivalent starting points. Measure pinned usage per distinct cache, table opens, appender CPU, GC time, process RSS and host swap activity, and RocksDB read latency. Use an overlapping height window near 3.9M with the slowdown already present in the baseline. If the reader limit reduces pinned usage but creates too much table-open overhead, test disabling L0 and top-level metadata pinning for `tx`, `tx-snapshot`, `api`, and `invoke-results` with the reader limit restored. [RocksDB metadata pinning](https://github.com/facebook/rocksdb/blob/v11.8.1/include/rocksdb/table.h#L229-L276), [RocksDB cache capacity behavior](https://github.com/facebook/rocksdb/blob/v11.8.1/include/rocksdb/cache.h#L128-L133)

### Deferred optimization for account script weights

Keep JAMM for now. In the five-minute Dec 12 `slow.jfr` near height 3.92M, before positive-only caching, `AccountScriptInfo.memSize` appeared in 192 of 23,759 appender samples (0.8%). Guava's `getNextEvictable` accounted for 57.4% as it scanned past zero-weight entries for addresses without scripts. The appender allocated 809 MB/s, but G1 pauses totaled only 1.67 s (0.56% of elapsed time). Revisit sizing if a continuous run with positive-only caching shows substantial appender time in `memSize` or GC overhead.

The lazy `memSize` calls `MemoryMeter.measureDeep(this)` once per instance. Reflection accounted for about 98% of the estimated 11.8 GB allocated during these measurements, mostly interface arrays and copies of fields. A prototype used `ClassValue` to cache each class's shallow size and inherited reference fields. It measured arrays individually and tracked visited objects by identity to count shared references once.

On JDK 25, repeated measurements of one 31,407-byte dApp fixture from `InvokeFeeMultiplierTest` took 1,320 µs and allocated 4.66 MB per call with JAMM 0.4.0, versus 231 µs and 264 KB with the prototype. The reported graph sizes were 243,664 and 243,600 bytes respectively. This was a warm microbenchmark on one object. The prototype required `--add-opens=java.base/java.lang=ALL-UNNAMED`. Before adopting it, check weight accuracy on representative expression scripts and dApps, JVM compatibility, and throughput over the same import heights.

## Data history keyed by height

Writing a data entry used to touch three keys: `Data | addressId | key` (height, previous height, entry), `DataHistory | addressId | key | height` (previous height, entry) and `ChangedDataKeys | addressId | height`, the list of keys an address changed at that height, which rollback and cleanup read to find the changed keys. On testnet `ChangedDataKeys` is 5.4M rows and 8.5 GB raw, more value bytes than `DataHistory` itself, because each row repeats the full key names. History is now keyed `DataHistory | height | addressId | key`, so the nodes of one height are the keys changed at it: rollback of h iterates the prefix `DataHistory | h` and restores each key from the node at its `prevHeight`, cleanup iterates the height range and deletes the node each entry replaced, and `ChangedDataKeys` is no longer written. The key needs no length prefix: the data key is the only variable-length field and comes last, and nothing seeks on a prefix that ends in it. `Data` keeps only its own height, which is the `prevHeight` of the next write; the previous height lives in the history node only. A database written with one layout cannot be read with the other.

Height-first history cannot find a key's previous node by key order, so a write still needs the height of the value it replaces: from `accountDataCache`, or for a blind write (a script writes a key it did not read) from `Caches.loadEntryHeights`, a multiGet of the old `Data` records. Bloom filters make that cheap for new keys, not for existing ones. The other way round (`feat/versioned-data-history`) keeps history key-first, finds the previous node with `seekForPrev` and drops `loadEntryHeights`, but needs `ChangedDataKeys` for rollback. RocksDB has no point lookup that falls back to the neighbouring key; a seek touches every sorted run, which bloom filters cannot skip, so moving that lookup to the write path would be slower than the multiGet.

On version-1.6.x the height-first prototype took the slice 3108228 to 3138228 from 480 s to 442 to 459 s (6 to 8%), and a full testnet import from 5h31m to 4h10m together with the explicit-stack evaluator (about 7% from this change). Moving DataHistory, InvokeScriptResult and the per-height keys into their own column families cut compaction writes by another 21% but import time not at all.

## Import probe (JProfiler)

`metrics.ImportProbe` is an embedded JProfiler probe; without the agent its calls do nothing and its telemetries are never computed. It ships in the node jar because `Importer` calls it directly: the API jar (`com.jprofiler:jprofiler-probe-embedded`, Apache 2.0) is a 9 kB jar whose methods are empty until the agent replaces them, so it needs no setting and costs nothing in a node that is not profiled. It records the time of each block append as a payload named after its 50,000-block height range, so the probe's hot spots give the append time per range, and these telemetries, polled once per second by the agent:

- Import height, blocks/s, transactions/s, and script complexity/s. Complexity is read after each append from the liquid block's snapshot (`scriptsComplexity`, the sum over its transactions).
- RocksDB time in get, multiGet, write and seek, and stall time, in microseconds per second (1 s means the appender spent the whole second there). SST read and table open IO time count all threads, compactions included, so they can exceed 1 s.
- Block cache hit rate for data, index and filter blocks; 0 in a second with no lookups of that kind.
- Gets served by the memtable, L0, L1 and L2+, and lookups skipped by a bloom filter; table opens/s; keys written/s; bytes/s written, read by gets, to the WAL, by flushes and by compactions.
- Per column family: L0 file count and pending compaction in MB. Totals over all column families: block cache usage and memtable size in MB. Running compactions and flushes.
- Per state cache (the Guava caches in `Caches` and `RocksDBWriter`, named in `Caches.cacheStats`): hit rate, misses/s and evictions/s.

Everything except height, throughput and complexity needs `waves.db.rocksdb.enable-statistics = true`; without it those lines stay at 0. The gauges come from RocksDB properties, which need no statistics. `num-files-at-level<N>` is a string property: `getLongProperty` throws `NotFound` for it, and a throwing telemetry aborts the whole sample.

To record it, start the agent from a config file as above and add a probe recording action to the session's `jvmStart` trigger, next to `startRecording`:

```xml
<startProbeRecording name="com.wavesplatform.metrics.ImportProbe" events="false" />
```

`startProbeRecording` is an action of its own; nested inside `startRecording` it is silently ignored. Keep `events` off: one event per block is millions over a full import. Leave `<allocation>` out of `startRecording` for a full import: allocation recording put 72% of the appender's samples into `JvmtiObjectAllocEventCollector` and cut a mainnet import to about 2,000 blocks in 20 minutes. `asyncBufferPercentage` only sizes the per-thread sampling buffers and cost nothing measurable at 400. The probe and its telemetries are under "JVM & Custom Probes" in the JProfiler UI, and the MCP server serves them as subsystem `custom:com.wavesplatform.metrics.ImportProbe` (hot spots in `performance.hotspots`, telemetries in `telemetry.list`). Telemetry values are stored as 32-bit ints. Do not use `TelemetryFormat.scale`: the MCP server applies it but the JProfiler 16.3 UI did not, so byte rates returned in kB with `scale = -3` showed as 0 MB. Byte rates are plain bytes (an int holds up to 2 GB/s) and anything that reaches gigabytes is a plain number of MB with the unit in the telemetry name.

Script probes (`<scriptProbes>` in the session) did not record when defined by hand in an offline config file: with JProfiler 16.3 neither the probe nor an error appeared, with or without a `startProbeRecording` for it. Per-dApp RIDE time needs them defined in the JProfiler UI or through the MCP server instead (`InvokeScriptTransactionDiff$.apply`, the transaction is `param4`), or an embedded payload.

Past mainnet height 4.5M RIDE's `wavesBalance()` was about 8% of the appender on macOS: it computes the generating balance (the minimum over 1,000 blocks of balance history) on every call, even when the script reads only `available`, and blocks query the same few dApp addresses again and again. `RocksDBWriter` keeps the persisted part of `balanceSnapshots` per address, `from` and target height until the next append or rollback; the import probe's `balanceSnapshots` cache lines show its hit rate.

At mainnet height 4.58M RIDE `pow` (BigDecimalMath at 154 digits) was about 590 calls/s and 7% of the appender, about 116 us per call, measured with a temporary counter; only 8% of calls repeated the arguments of one of the last 10,000, so an argument cache would save under 1%, and the counter was removed. BigDecimalMath must stay the implementation: another library could differ in the last digits, and an exact result such as 1.999...9 against 2 rounds differently, which would break consensus on replay.

## Snapshot import (`-s`)

Applying snapshots skips `BlockDiffer.prepareCaches`, so every account the block touches is read with its own `RocksDB.get` in `Caches.append`, and those point reads mostly hit SST files. On the slice above that made snapshot import over four times slower than executing the transactions. Batch-loading the accounts named in the snapshots (balances, lease balances, order fills) brought it from 1343 s to 228 s; not merged yet.

## The last imported block is not persisted

`import -h N` appends block N, but it stays the liquid block (`ngState`) and is dropped on exit, so the persisted height is N - 1; to persist N, import to N + 1. The same holds when an append fails: if N + 1 is rejected (e.g. `InvalidStateHash`), N is never written, and a later run with another jar starts by re-applying N. Check which run wrote a height with `waves util state-hash <height>` (the `StateHash` key is written in the same batch as the block, so it is missing for blocks appended with `store-state-hashes` off).

## Mainnet import, 12 to 13 December 2026

The run in `../waves-mainnet-data/data/LOG` relative to the main checkout ran from 17:28:35 to 06:04:04, about 12 h 35 min, with RocksDB 11.8.1. This is the baseline before the API index change. The output still has address transaction and lease sequence counters. The last statistics dump recorded 5,451,435 writes, 456,272,234,589 WAL bytes (424.94 GiB), and zero write stalls. It precedes shutdown by about five minutes.

Join `compaction_started` and `compaction_finished` by job, using the start event for CF, reason and input size and the finish event for output size and time. All 2,318 jobs finished. Sum `table_file_creation` sizes outside those jobs for flush bytes. This includes the tail after the last dump. RocksDB's cumulative compaction write line includes flushes. Here amplification is (flush + compaction output) / flush. File moves cost no rewrite.

| CF | Flush GiB | Input GiB | Compaction output GiB | Amplification | Jobs | Job seconds |
|---|---:|---:|---:|---:|---:|---:|
| default | 30.90 | 190.30 | 186.19 | 7.02 | 2032 | 1442.5 |
| api | 9.44 | 50.69 | 48.72 | 6.16 | 271 | 572.3 |
| by-height | 2.09 | 2.82 | 2.66 | 2.27 | 15 | 8.8 |
| tx | 56.38 | 0.00 | 0.00 | 1.00 | 0 | 0.0 |
| tx-snapshot | 53.79 | 0.00 | 0.00 | 1.00 | 0 | 0.0 |
| tx-meta | 9.44 | 0.00 | 0.00 | 1.00 | 0 | 0.0 |
| data-history | 13.71 | 0.00 | 0.00 | 1.00 | 0 | 0.0 |
| invoke-results | 34.81 | 0.00 | 0.00 | 1.00 | 0 | 0.0 |
| Total | 210.56 | 243.82 | 237.57 | 2.13 | 2318 | 2023.6 |

SST writes totalled 448.13 GiB. Job time overlaps the appender and other jobs. With no stalls, fewer writes should help SSD endurance, while the effect on elapsed time needs measurement. Auto-compaction was off for tx-meta, leaving 91 L0 files (9.44 GiB pending). The 86,400 second delay on tx, tx-snapshot and invoke-results outlasted the import. Data-history had zero delay. All four moved files without rewriting them. Measure again after the delay and after compacting tx-meta.

Only LevelMaxLevelSize and LevelL0FilesNum produced output. Their respective GiB were 131.88 and 54.31 for default, 29.92 and 18.79 for api, and 0.73 and 1.93 for by-height. No BottommostFiles jobs ran. Output to L4/L5/L6 was 48.84/60.49/76.86 GiB for default and 10.77/11.77/26.18 for api. By-height wrote 1.64/1.02 to L5/L6.

### Attribution by key tag

Match output file number and size to new-file entries in MANIFEST-000005 from the same DB. Decode the first two user-key bytes of both endpoints using the build's KeyTag ordinals. All default and api compaction outputs had matching endpoint tags thanks to the fixed prefix partitioner. This method excludes mixed files and does not apply to by-height. Retain the manifest alongside the log before rotation. The five interval columns are GiB per 15 successive ten-minute windows, labelled by approximate ending write count in millions. Values below 0.005 round to zero.

| CF | Tag | Total GiB | 2.20 | 3.41 | 4.14 | 4.83 | 5.45 |
|---|---|---:|---:|---:|---:|---:|---:|
| api | AddressTransactionHeightTypeAndNums | 46.17 |  |  |  |  |  |
| default | Data | 37.75 | 4.71 | 7.96 | 6.68 | 6.41 | 12.00 |
| default | AssetBalanceHistory | 36.54 | 15.05 | 10.63 | 3.83 | 3.39 | 3.65 |
| default | FilledVolumeAndFee | 35.71 | 15.02 | 11.63 | 4.12 | 3.43 | 1.51 |
| default | FilledVolumeAndFeeHistory | 34.85 | 14.72 | 11.33 | 3.90 | 3.94 | 0.97 |
| default | WavesBalanceHistory | 17.09 | 5.34 | 4.70 | 2.28 | 3.02 | 1.75 |
| default | AssetBalance | 9.94 | 6.70 | 1.98 | 0.86 | 0.18 | 0.22 |
| default | LeaseDetailsHistory | 2.80 | 0.08 | 0.32 | 0.51 | 0.75 | 1.15 |
| default | HeightOf | 2.49 | 0.94 | 0.75 | 0.15 | 0.20 | 0.45 |
| default | ChangedAssetBalances | 1.87 | 1.04 | 0.45 | 0.14 | 0.15 | 0.10 |
| api | AddressLeaseInfoSeq | 1.56 |  |  |  |  |  |
| default | ChangedAddresses | 1.44 | 0.85 | 0.29 | 0.12 | 0.10 | 0.08 |
| default | AddressId | 1.29 | 0.50 | 0.28 | 0.17 | 0.11 | 0.23 |
| default | LeaseBalanceHistory | 1.01 | 0.08 | 0.18 | 0.19 | 0.27 | 0.29 |
| default | LeaseDetails | 0.86 | 0.04 | 0.13 | 0.17 | 0.25 | 0.28 |
| api | AddressTransactionSeqNr | 0.77 |  |  |  |  |  |
| default | AddressScript | 0.61 | 0.04 | 0.15 | 0.21 | 0.09 | 0.11 |
| default | AssetDetails | 0.52 | 0.06 | 0.13 | 0.12 | 0.10 | 0.11 |
| default | ChangedWavesBalances | 0.51 | 0.22 | 0.14 | 0.06 | 0.06 | 0.04 |
| default | WavesBalance | 0.41 | 0.19 | 0.16 | 0.03 | 0.02 | 0.01 |
| default | IdToAddress | 0.20 | 0.11 | 0.04 | 0.01 | 0.03 | 0.01 |
| default | AssetStaticInfo | 0.15 | 0.02 | 0.04 | 0.03 | 0.02 | 0.04 |
| api | NftPossession | 0.10 |  |  |  |  |  |
| default | AssetDetailsHistory | 0.10 | 0.01 | 0.03 | 0.02 | 0.01 | 0.02 |
| api | GeneratorBalances | 0.08 |  |  |  |  |  |
| default | LeaseBalance | 0.03 | 0.01 | 0.01 | 0.00 | 0.00 | 0.00 |
| default | AddressIdOfAlias | 0.02 | 0.01 | 0.00 | 0.00 | 0.00 | 0.00 |
| api | EthereumTransactionMeta | 0.02 |  |  |  |  |  |
| api | AddressLeaseInfoSeqNr | 0.01 |  |  |  |  |  |
| default | AddressScriptHistory | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 |
| default | Sponsorship | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 |
| default | AssetScript | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 |
| default | SponsorshipHistory | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 |
| api | NftCount | 0.00 |  |  |  |  |  |
| default | AssetScriptHistory | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 |
| default | Height | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 |
| default | SafeRollbackHeight | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 |
| default | FinalizedBlockHeight | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 |
| default | LastAddressId | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 |
| default | ActivatedFeatures | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 |
| default | ApprovedFeatures | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 |
| default | DisabledAliases | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 |
| default | Version | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 |

Default accounted for 78.4% of output. Its top five tags contributed 87% of that. The two order fill tags contributed 70.56 GiB, the two balance histories 53.63 GiB, and current account data 37.75 GiB, including 12 of 23 GiB in the last window. Address transaction lists contributed 46.17 of 48.72 GiB in api. Removing counters and redundant heights still leaves address-first ranges overlapping. Measure the new API separately.

### Follow-up experiments

The three history streams (order fills and both balances) account for 88.48 GiB, 37% of output. Including current order fills and data brings the opportunity to 161.94 GiB. These are baseline costs, not predicted savings. Archive order fills only on replacement, keyed by update height, and count how often orders fill at multiple heights. Start with issued assets for height-first balance history. WAVES still needs efficient generating balance lookups, historical seeks and cleanup. Benchmark distribution and historical reads before extending the layout.

For the overnight trial, keep leveled compaction and the multiplier of 10. Merge four 128 MiB buffers with a maximum of six on default and data-current, and increase the base level target from 256 to 512 MiB on those two CFs. This trades native memory and potentially more WAL retention for fewer flushes and less overlap. Compare with two/four buffers and 256 MiB separately on matched slices. Further experiments include a 1 GiB base, a multiplier of 6, and universal compaction on isolated current order fills. Measure peak disk, RSS, point reads, stalls, deferred work, rollback and import time. Compare logical state across layouts and per-CF digests within one layout.

### Storage version 5

Version 5 renames `asset-history` to `asset-balance-history` and `order-history` to `order-fill-history`. Use the new names in `bottommost-file-compaction-delay`. RocksDB records family names in its manifest, so renaming directories alone cannot upgrade version 4. Rebuild the state in an empty directory or restore a version 5 archive.

### Storage version 4 and the overnight run

Use an empty DB directory. Version 4 requires a rebuild. Before creating column families, `RDB.open` reads the storage version and height from the default family in read-only mode and rejects incompatible non-empty databases. Keep the original DB intact for comparison. The old run already had 203.4 GiB of live SSTs near shutdown, before allowing for WAL, temporary compaction output and the changed layout. Check available disk space before starting another copy.

- `order-history` stores `FilledVolumeAndFeeHistory | updateHeight | orderId`. The current fill stays in default. The first fill at a distinct height only creates a history entry when an older fill exists. That entry stores the previous volume, fee and predecessor height. The current record supplies the previous fill's own height. A rollback of the first fill deletes the current key. Otherwise it restores the archive and deletes it. A block with several matches for the same order creates at most one archive.
- `asset-history` stores `AssetBalanceHistory | height | assetId | addressId`. Rollback scans the height prefix instead of consulting ChangedAssetBalances. Cleanup deletes each superseded node at its previous height. Current balances remain address-first in default. AssetHolder is an empty value indexed by asset and address, written on first appearance and removed on rollback of that appearance. It retains former holders for historical distribution. Distribution and historical point reads follow predecessor heights, so an old query on a frequently updated holder can require many point reads. Measure this separately from import throughput.
- `data-current` holds the same Data keys and values previously in default. Point reads, batched previous-height reads, prefix scans and rollback use this handle. All three new families share the main block cache. The import probe reports their L0 file counts and pending bytes.

Only an import with no extensions and no cleanup interval uses the four-buffer merge and 512 MiB base on default and data-current. The 128 MiB size comes from `waves.db.rocksdb.write-buffer-size`. With six buffers the two families can together use 1.5 GiB of memtables before overhead. The other families have their own buffers. Enable `waves.db.rocksdb.enable-statistics` for the comparison. Capture LOG, OPTIONS and MANIFEST before reopening. Check compaction output for the new families and the AssetHolder tag, and compare the combined writes of default and the three new families with the old default.

RocksDB 11.8.1 returned a null snapshot with in-place updates enabled, even for an iterator on another family. The standalone importer enables them only for data-current. Normal node and tool opens, imports with extensions and imports with cleanup keep snapshots available. Reverse seeks on in-place memtables also failed the WAVES balance-at-height test. Leave in-place updates off for default and api. The standalone importer still uses the shared WAL and a single write batch across all families.

### Version 4 replay check, 13 December

Compared the d7ed908950 jar with the version 4 working tree based on 8c0217904f. Both ran against mainnet-5487700 through import heights 100000, 150001, 350001 and 530001 with restarts between stages. The DBs used a 128 MiB main cache, 2 MiB write buffers, statistics and stored state hashes. The imports ran concurrently on temporary storage, so this checks correctness and exercises flushes. Timing and amplification are not representative of the overnight settings.

All 530,000 persisted StateHash records matched. Iterating by-height tag 49 in key order and hashing each pair as two big-endian int32 lengths (key, value), then the key and value, gave SHA-256 `6ab932e9304020ef53fabafc817d9675b59e4bbc6ea6fb2bf6ca1944d0b297a4` for both. Every one of the 1,114,795 old asset history entries matched the value at its new key. There were 308,565 current asset balances and as many holder keys. All 54,760 current order fills matched. Walking their predecessor chains verified all 7,117 archives against the previous versions in the old DB. The old layout had 61,877 order history entries, so the new layout removed 88.5% of those entries over this range. The range had no account data entries. Test that path separately on a later slice.

Across the four sessions, table creation events showed 3,663.89 versus 2,951.27 MiB of compaction output (19.4% less), and 845.06 versus 825.83 MiB of flushes. Default compactions fell from 1,763.23 to 1,122.78 MiB, api from 433.52 to 304.49 MiB, and by-height rose from 1,467.14 to 1,524.00 MiB. Asset-history flushed 23.22 MiB and order-history 0.15 MiB. Neither rewrote any SSTs. The comparison includes the API change, smaller flushes than production, and all tuning changes together.
