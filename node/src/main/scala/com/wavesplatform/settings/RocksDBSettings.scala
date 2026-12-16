package com.wavesplatform.settings

import pureconfig.*

case class RocksDBSettings(
    mainCacheSize: SizeInBytes,
    txCacheSize: SizeInBytes,
    txMetaCacheSize: SizeInBytes,
    txSnapshotCacheSize: SizeInBytes,
    apiCacheSize: SizeInBytes,
    writeBufferSize: SizeInBytes,
    maxTotalWalSize: SizeInBytes,
    enableStatistics: Boolean,
    allowMmapReads: Boolean,
    parallelism: Int,
    maxOpenFiles: Int,
    bottommostFileCompactionDelay: Map[String, Long] = Map.empty
) derives ConfigReader {
  bottommostFileCompactionDelay.foreach { case (name, seconds) =>
    require(seconds >= 0L && seconds <= 0xffffffffL, s"bottommost-file-compaction-delay.$name must be between 0 and 4294967295 seconds")
  }
}
