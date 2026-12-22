package com.wavesplatform.ride.runner.db

import com.wavesplatform.database.{Key, RDB}
import org.rocksdb.{ColumnFamilyHandle, RocksDB}

trait HasDb {
  protected def db: RocksDB

  protected def getCFH(key: Key[?]): ColumnFamilyHandle = {
    require(key.columnFamily == RDB.CF.Default)
    db.getDefaultColumnFamily
  }
  protected def orDefaultCFH(cfh: Option[ColumnFamilyHandle]): ColumnFamilyHandle = cfh.getOrElse(db.getDefaultColumnFamily)
}
