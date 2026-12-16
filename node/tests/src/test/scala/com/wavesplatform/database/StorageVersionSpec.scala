package com.wavesplatform.database

import com.wavesplatform.TestHelpers
import com.wavesplatform.db.DBCacheSettings
import com.wavesplatform.state.Height
import com.wavesplatform.test.FreeSpec
import org.rocksdb.{DbPath, FlushOptions, Options, RocksDB}

import java.nio.file.{Files, Path}
import scala.util.Using

class StorageVersionSpec extends FreeSpec with DBCacheSettings {
  private def withDirectory(f: Path => Unit): Unit = {
    val path = Files.createTempDirectory("storage-version-")
    try f(path)
    finally TestHelpers.deleteRecursively(path)
  }

  private def withOldLayout(path: Path)(f: RocksDB => Unit): Unit =
    Using.resource(new Options().setCreateIfMissing(true).setCfPaths(java.util.List.of(new DbPath(path.resolve(RDB.DefaultCF), 0L)))) { options =>
      Using.resource(RocksDB.open(options, path.toString))(f)
    }

  "an incompatible database remains reopenable by the previous node" in withDirectory { path =>
    withOldLayout(path) { db =>
      db.put(Keys.version.keyBytes, Keys.version.encode(4))
      db.put(Keys.height.keyBytes, Keys.height.encode(Height(12)))
      Using.resource(new FlushOptions().setWaitForFlush(true))(db.flush(_))
    }

    RDB.incompatibleVersion(path) shouldBe Some(4)
    withOldLayout(path) { db =>
      db.get(Keys.version) shouldBe 4
      db.get(Keys.height) shouldBe Height(12)
    }
  }

  "a non-empty database without a version is rejected before creating families" in withDirectory { path =>
    withOldLayout(path)(db => db.put(Keys.height.keyBytes, Keys.height.encode(Height(1))))
    RDB.incompatibleVersion(path) shouldBe Some(1)
  }

  "an empty old database can be initialized and reopened after import" in withDirectory { path =>
    withOldLayout(path)(db => db.put(Keys.version.keyBytes, Keys.version.encode(4)))
    val settings = dbSettings.copy(directory = path.toString, cleanupInterval = None)
    Using.resource(RDB.openForImport(settings, hasExtensions = false)) { rdb =>
      rdb.db.get(Keys.version) shouldBe 4
      RDB.initializeVersion(rdb.db)
      rdb.db.get(Keys.version) shouldBe RDB.StorageVersion
      rdb.db.readWrite(_.put(Keys.height, Height(1)))
    }
    Using.resource(RDB.open(settings)) { rdb =>
      rdb.db.get(Keys.version) shouldBe RDB.StorageVersion
      rdb.db.get(Keys.height) shouldBe Height(1)
    }
  }
}
