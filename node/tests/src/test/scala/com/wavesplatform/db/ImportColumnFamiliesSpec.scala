package com.wavesplatform.db

import com.wavesplatform.database.{Keys, RDB}
import com.wavesplatform.state.{Height, TxNum}
import com.wavesplatform.test.FreeSpec
import org.rocksdb.{Env, OptionsUtil}

import java.nio.file.Files
import scala.util.Using

class ImportColumnFamiliesSpec extends FreeSpec with DBCacheSettings {
  "a handle can only be used for keys in its own column family" in {
    Using.resource(TempRDB("typed-handles-", dbSettings)) { temp =>
      val db = temp.rdb
      Keys.transactionAt(Height(1), TxNum(0), db.txHandle).columnFamilyHandle shouldBe Some(db.handle(RDB.CF.Tx))
      Keys.stateHash(Height(1), db.handle(RDB.CF.ByHeight)).columnFamilyHandle shouldBe Some(db.byHeightHandle)

      assertDoesNotCompile("Keys.transactionAt(Height(1), TxNum(0), db.txMetaHandle)")
      assertDoesNotCompile("Keys.transactionAt(Height(1), TxNum(0), db.db.getDefaultColumnFamily)")
      assertDoesNotCompile("Keys.stateHash(Height(1), db.handle(RDB.CF.Tx))")
      assertDoesNotCompile("new RDB(db.db, db.handles.reverse, Seq.empty)")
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
