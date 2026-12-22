package com.wavesplatform.settings

import com.typesafe.config.ConfigFactory
import com.wavesplatform.db.TempRDB
import com.wavesplatform.database.RDB
import com.wavesplatform.test.FlatSpec
import org.rocksdb.{Env, OptionsUtil}
import pureconfig.ConfigSource
import com.typesafe.config.ConfigException.BadValue

import java.nio.file.Files
import scala.util.Using

class DbSettingsSpecification extends FlatSpec {
  "SizeInBytes" should "should successfully read bytes values" in {
    val config        = loadConfig(ConfigFactory.parseString("size-in-bytes-value = 512M"))
    val actualValue   = ConfigSource.fromConfig(config).at("size-in-bytes-value").loadOrThrow[SizeInBytes]
    val expectedValue = SizeInBytes(512L * 1024 * 1024)
    actualValue should be(expectedValue)
  }

  "SizeInBytes" should "should fail on invalid values" in {
    val config = loadConfig(ConfigFactory.parseString("size-in-bytes-value = 512X"))
    assertThrows[BadValue] {
      ConfigSource.fromConfig(config).at("size-in-bytes-value").loadOrThrow[SizeInBytes]
    }
  }

  "DbSettingsSpecification" should "read values from config" in {
    val config = loadConfig(ConfigFactory.parseString("""waves.db {
                                                        |  directory = "/data"
                                                        |  store-transactions-by-address = true
                                                        |  store-lease-states-by-address = true
                                                        |  store-invoke-script-results = true
                                                        |  store-transaction-state-snapshots = false
                                                        |  max-cache-size = 100000
                                                        |  max-rollback-depth = 2000
                                                        |  cleanup-interval = 500
                                                        |  tx-bloom-filter-size = 23000
                                                        |  rocksdb {
                                                        |    main-cache-size = 512M
                                                        |    tx-cache-size = 16M
                                                        |    tx-meta-cache-size = 16M
                                                        |    tx-snapshot-cache-size = 16M
                                                        |    api-cache-size=16M
                                                        |    write-buffer-size = 128M
                                                        |    enable-statistics = false
                                                        |    allow-mmap-reads = off
                                                        |    parallelism = 2
                                                        |    max-open-files = 100
                                                        |  }
                                                        |}""".stripMargin))

    val actualDbSettings = ConfigSource.fromConfig(config).at("waves.db").loadOrThrow[DBSettings]

    val expectedDbSettings: DBSettings = DBSettings(
      directory = "/data",
      storeTransactionsByAddress = true,
      storeLeaseStatesByAddress = true,
      storeInvokeScriptResults = true,
      storeTransactionStateSnapshots = false,
      maxCacheSize = 100000,
      maxRollbackDepth = 2000,
      cleanupInterval = Some(500),
      txBloomFilterSize = 23000,
      rocksdb = RocksDBSettings(
        mainCacheSize = SizeInBytes(512L * 1024 * 1024),
        txCacheSize = SizeInBytes(16L * 1024 * 1024),
        txMetaCacheSize = SizeInBytes(16L * 1024 * 1024),
        txSnapshotCacheSize = SizeInBytes(16L * 1024 * 1024),
        apiCacheSize = SizeInBytes(16L * 1024 * 1024),
        writeBufferSize = SizeInBytes(128L * 1024 * 1024),
        maxTotalWalSize = SizeInBytes(2L << 30),
        enableStatistics = false,
        allowMmapReads = false,
        parallelism = 2,
        maxOpenFiles = 100,
        bottommostFileCompactionDelay = Map(RDB.TxCF -> 86400L, RDB.TxSnapshotCF -> 86400L, RDB.InvokeResultsCF -> 86400L)
      )
    )

    actualDbSettings should be(expectedDbSettings)
  }

  "RocksDB" should "apply bottommost compaction delays to the configured column families" in {
    val config = loadConfig(ConfigFactory.parseString(s"""waves.db.rocksdb.bottommost-file-compaction-delay {
                                                        |  ${RDB.TxCF} = 4294967295
                                                        |  ${RDB.TxSnapshotCF} = 86400
                                                        |  ${RDB.AssetBalanceHistoryCF} = 120
                                                        |  ${RDB.OrderFillHistoryCF} = 240
                                                        |}""".stripMargin))
    val settings = ConfigSource.fromConfig(config).at("waves.db").loadOrThrow[DBSettings]

    Using.resource(TempRDB("compaction-delay-", settings)) { db =>
      val filename = OptionsUtil.getLatestOptionsFileName(db.path.toString, Env.getDefault)
      val options  = Files.readString(db.path.resolve(filename))
      val delays   = """(?m)^\[CFOptions "([^"]+)"\][^\[]*?^  bottommost_file_compaction_delay=(\d+)$""".r
        .findAllMatchIn(options)
        .map(m => m.group(1) -> m.group(2).toLong)
        .toMap
      delays(RDB.TxCF) shouldBe 4294967295L
      delays(RDB.TxSnapshotCF) shouldBe 86400L
      delays(RDB.InvokeResultsCF) shouldBe 86400L
      delays(RDB.AssetBalanceHistoryCF) shouldBe 120L
      delays(RDB.OrderFillHistoryCF) shouldBe 240L
    }
  }
}
