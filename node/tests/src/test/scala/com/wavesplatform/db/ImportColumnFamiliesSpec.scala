package com.wavesplatform.db

import com.wavesplatform.database.{Keys, RDB}
import com.wavesplatform.settings.SizeInBytes
import com.wavesplatform.state.{Height, TxNum}
import com.wavesplatform.test.FreeSpec
import org.rocksdb.{Env, OptionsUtil}

import java.nio.file.Files
import scala.util.Using

class ImportColumnFamiliesSpec extends FreeSpec with DBCacheSettings {
  "a key selects its column family independently of the open database" in {
    Keys.transactionAt(Height(1), TxNum(0)).columnFamily shouldBe RDB.CF.Tx
    Keys.stateHash(Height(1)).columnFamily shouldBe RDB.CF.ByHeight
    assertDoesNotCompile("Keys.transactionAt(Height(1), TxNum(0), RDB.CF.TxMeta)")
    assertDoesNotCompile("Keys.stateHash(Height(1), RDB.CF.Tx)")
  }

  "normal opens honor the WAL threshold and imports use automatic sizing" in {
    def check(db: TempRDB, expected: Long): Unit = Using.resource(db) { temp =>
      temp.rdb.db.getDBOptions.maxTotalWalSize() shouldBe expected
    }

    val limit    = 3L << 30
    val settings = dbSettings.copy(cleanupInterval = None, rocksdb = dbSettings.rocksdb.copy(maxTotalWalSize = SizeInBytes(limit)))
    check(TempRDB("live-", dbSettings), 2L << 30)
    check(TempRDB("custom-", settings), limit)
    check(TempRDB("standalone-", settings, RDB.openForImport(_, hasExtensions = false)), 0L)
    check(TempRDB("extensions-", settings, RDB.openForImport(_, hasExtensions = true)), 0L)
    check(TempRDB("cleanup-", settings.copy(cleanupInterval = Some(500)), RDB.openForImport(_, hasExtensions = false)), 0L)
  }

  "the importer flush waits for every column family to reach disk" in {
    Using.resource(TempRDB("flush-", dbSettings.copy(cleanupInterval = None), RDB.openForImport(_, hasExtensions = false))) { temp =>
      val rdb = temp.rdb
      rdb.handles.foreach(handle => rdb.db.put(handle, Array.fill[Byte](16)(1), Array[Byte](2)))
      rdb.flush()
      rdb.handles.foreach(handle => rdb.db.getLongProperty(handle, "rocksdb.total-sst-files-size") should be > 0L)
    }
  }

  "point lookups respect configured cache and table settings" in {
    val capacity = 17L << 20
    val settings = dbSettings.copy(rocksdb = dbSettings.rocksdb.copy(txMetaCacheSize = SizeInBytes(capacity)))
    Using.resource(TempRDB("tx-meta-options-", settings)) { temp =>
      val rdb = temp.rdb
      rdb.db.getLongProperty(rdb.txMetaHandle, "rocksdb.block-cache-capacity") shouldBe capacity
      val filename                      = OptionsUtil.getLatestOptionsFileName(temp.path.toString, Env.getDefault)
      val options                       = Files.readString(temp.path.resolve(filename))
      def section(name: String): String = options.split(java.util.regex.Pattern.quote("[" + name + " \"tx-meta\"]"))(1).takeWhile(_ != '[')
      val table                         = section("TableOptions/BlockBasedTable")
      table should include("partition_filters=true")
      table should include("block_size=2048")
      table should include("pin_l0_filter_and_index_blocks_in_cache=false")
      val cf = section("CFOptions")
      cf should include("memtable_whole_key_filtering=true")
      cf should include("disable_auto_compactions=false")
    }
  }

  "standalone import merges buffers and uses in-place updates only for current data" in {
    Using.resource(TempRDB("standalone-", dbSettings.copy(cleanupInterval = None), RDB.openForImport(_, hasExtensions = false))) { db =>
      val filename = OptionsUtil.getLatestOptionsFileName(db.path.toString, Env.getDefault)
      val options  = Files.readString(db.path.resolve(filename))
      val families = """(?m)^\[CFOptions "([^"]+)"\]([^\[]*)""".r.findAllMatchIn(options).map(m => m.group(1) -> m.group(2)).toMap
      families.keySet shouldBe RDB.CF.values.map(_.name).toSet
      RDB.CF.values.foreach { cf =>
        new String(db.rdb.handle(cf).getName, java.nio.charset.StandardCharsets.UTF_8) shouldBe cf.name
        Files.isDirectory(db.path.resolve(cf.name)) shouldBe true
      }
      families(RDB.TxMetaCF) should include("disable_auto_compactions=true")
      families(RDB.DataCurrentCF) should include("memtable_prefix_bloom_size_ratio=0.1")
      for (
        cf <- Seq(
          RDB.TxCF,
          RDB.TxSnapshotCF,
          RDB.InvokeResultsCF,
          RDB.ByHeightCF,
          RDB.DataHistoryCF,
          RDB.AssetBalanceHistoryCF,
          RDB.OrderFillHistoryCF
        )
      ) {
        families(cf) should include("memtable_prefix_bloom_size_ratio=0.000000")
        families(cf) should include("prefix_extractor=nullptr")
      }
      families.filter(_._2.contains("inplace_update_support=true")).keySet shouldBe Set(RDB.DataCurrentCF)
      for (cf <- Seq(RDB.DefaultCF, RDB.DataCurrentCF)) {
        families(cf) should include("min_write_buffer_number_to_merge=4")
        families(cf) should include("max_write_buffer_number=6")
        families(cf) should include("max_bytes_for_level_base=536870912")
      }
    }
  }

  "normal opens and imports with concurrent readers retain snapshots" in {
    def check(db: TempRDB): Unit = Using.resource(db) { temp =>
      val rocks    = temp.rdb.db
      val snapshot = rocks.getSnapshot
      snapshot should not be null
      rocks.releaseSnapshot(snapshot)
    }

    check(TempRDB("live-", dbSettings))
    check(TempRDB("extensions-", dbSettings.copy(cleanupInterval = None), RDB.openForImport(_, hasExtensions = true)))
    check(TempRDB("cleanup-", dbSettings.copy(cleanupInterval = Some(500)), RDB.openForImport(_, hasExtensions = false)))
  }
}
