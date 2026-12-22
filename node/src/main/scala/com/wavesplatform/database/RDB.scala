package com.wavesplatform.database

import com.typesafe.scalalogging.StrictLogging
import com.wavesplatform.database.RDB.{CF, *}
import com.wavesplatform.settings.{DBSettings, SizeInBytes}
import com.wavesplatform.state.Height
import com.wavesplatform.utils.*
import org.rocksdb.*

import java.io.File
import java.nio.file.{Files, Path}
import java.util
import scala.jdk.CollectionConverters.*
import scala.util.{Failure, Success, Using}

final class RDB private (
    override val db: RocksDB,
    private[wavesplatform] val handles: IndexedSeq[ColumnFamilyHandle],
    acquiredResources: Seq[RocksObject]
) extends DBExt(db)
    with AutoCloseable {
  private[wavesplatform] def withWrappedDb(wrapped: RocksDB): RDB = {
    require(wrapped.getNativeHandle == db.getNativeHandle, "The wrapper must use the same RocksDB instance")
    new RDB(wrapped, handles, Seq.empty)
  }

  override private[database] def resolve(cf: CF): ColumnFamilyHandle = handle(cf)

  def handle(cf: CF): cf.Handle = cf.handle(handles)

  val txMetaHandle: CF.TxMeta.Handle                           = handle(CF.TxMeta)
  val txHandle: CF.Tx.Handle                                   = handle(CF.Tx)
  val txSnapshotHandle: CF.TxSnapshot.Handle                   = handle(CF.TxSnapshot)
  val apiHandle: CF.Api.Handle                                 = handle(CF.Api)
  val dataHistoryHandle: CF.DataHistory.Handle                 = handle(CF.DataHistory)
  val invokeResultsHandle: CF.InvokeResults.Handle             = handle(CF.InvokeResults)
  val byHeightHandle: CF.ByHeight.Handle                       = handle(CF.ByHeight)
  val dataCurrentHandle: CF.DataCurrent.Handle                 = handle(CF.DataCurrent)
  val assetBalanceHistoryHandle: CF.AssetBalanceHistory.Handle = handle(CF.AssetBalanceHistory)
  val orderFillHistoryHandle: CF.OrderFillHistory.Handle       = handle(CF.OrderFillHistory)

  def statistics: Option[Statistics] = acquiredResources.collectFirst { case s: Statistics => s }

  private[wavesplatform] def flush(): Unit =
    Using.resource(new FlushOptions().setWaitForFlush(true))(options => db.flush(options, handles.asJava))

  override def close(): Unit = {
    acquiredResources.foreach(_.close())
    db.close()
  }
}

object RDB extends StrictLogging {
  private[database] val StorageVersion = 6

  // JProfiler telemetry annotations require compile-time constants.
  final val DefaultCF             = "default"
  final val TxMetaCF              = "tx-meta"
  final val TxCF                  = "tx"
  final val TxSnapshotCF          = "tx-snapshot"
  final val ApiCF                 = "api"
  final val DataHistoryCF         = "data-history"
  final val InvokeResultsCF       = "invoke-results"
  final val ByHeightCF            = "by-height"
  final val DataCurrentCF         = "data-current"
  final val AssetBalanceHistoryCF = "asset-balance-history"
  final val OrderFillHistoryCF    = "order-fill-history"

  enum CF(val name: String, val canTruncate: Boolean = false) {
    case Default             extends CF(DefaultCF)
    case TxMeta              extends CF(TxMetaCF)
    case Tx                  extends CF(TxCF)
    case TxSnapshot          extends CF(TxSnapshotCF, canTruncate = true)
    case Api                 extends CF(ApiCF, canTruncate = true)
    case DataHistory         extends CF(DataHistoryCF)
    case InvokeResults       extends CF(InvokeResultsCF, canTruncate = true)
    case ByHeight            extends CF(ByHeightCF)
    case DataCurrent         extends CF(DataCurrentCF)
    case AssetBalanceHistory extends CF(AssetBalanceHistoryCF)
    case OrderFillHistory    extends CF(OrderFillHistoryCF)

    opaque type Handle <: ColumnFamilyHandle = ColumnFamilyHandle

    private[RDB] def handle(handles: IndexedSeq[ColumnFamilyHandle]): Handle = handles(ordinal)

    def paths(root: Path): util.List[DbPath] = util.List.of(new DbPath(root.toAbsolutePath.resolve(name), 0L))
  }

  private val truncatable                     = CF.values.filter(_.canTruncate)
  val NonEssentialColumnFamilies: Seq[String] = truncatable.map(_.name).toSeq

  case class OptionsWithResources[A](options: A, resources: Seq[RocksObject])

  def open(settings: DBSettings): RDB = open(settings, standaloneImport = false, maxTotalWalSize = settings.rocksdb.maxTotalWalSize.longValue)

  // In-place updates on even one CF disable snapshots for the whole DB.
  def openForImport(settings: DBSettings, hasExtensions: Boolean): RDB =
    open(settings, standaloneImport = !hasExtensions && settings.cleanupInterval.isEmpty, maxTotalWalSize = 0L)

  private def open(settings: DBSettings, standaloneImport: Boolean, maxTotalWalSize: Long): RDB = {
    val compactionDelays = settings.rocksdb.bottommostFileCompactionDelay
    val unknownFamilies  = compactionDelays.keySet -- CF.values.iterator.map(_.name)
    require(unknownFamilies.isEmpty, s"Unknown column families in bottommost-file-compaction-delay: ${unknownFamilies.toSeq.sorted.mkString(", ")}")

    val file = new File(settings.directory)
    checkDbDir(file.toPath)
    incompatibleVersion(file.toPath).foreach(rejectVersion)
    logger.debug(s"Open DB at ${settings.directory}")

    val dbOptions = createDbOptions(settings, maxTotalWalSize)
    val dbDir     = file.getAbsoluteFile
    dbDir.getParentFile.mkdirs()

    val handles = new util.ArrayList[ColumnFamilyHandle]()
    // Split families share their original block cache. Memtables are per family.
    val mainCache       = new LRUCache(settings.rocksdb.mainCacheSize.longValue, -1, false, 0.6)
    val apiCache        = newCache(settings.rocksdb.apiCacheSize)
    val txMetaCache     = newCache(settings.rocksdb.txMetaCacheSize)
    val txCache         = newCache(settings.rocksdb.txCacheSize)
    val txSnapshotCache = newCache(settings.rocksdb.txSnapshotCacheSize)

    def optionsFor(cf: CF): OptionsWithResources[ColumnFamilyOptions] = {
      def options(bitsPerKey: Double, blockSize: Long, cache: Cache) =
        newColumnFamilyOptions(
          bitsPerKey,
          blockSize,
          cache,
          settings.rocksdb.writeBufferSize,
          compactionDelays.getOrElse(cf.name, 0L),
          cf = cf
        )

      cf match {
        case CF.Default | CF.DataCurrent =>
          val result = options(12.0, 16 << 10, mainCache)
          // WAVES history uses seekForPrev, which requires pinnable memtable values.
          result.options.setInplaceUpdateSupport(standaloneImport && cf == CF.DataCurrent)
          if (standaloneImport) result.options.setMinWriteBufferNumberToMerge(4).setMaxWriteBufferNumber(6).setMaxBytesForLevelBase(512L << 20)
          else if (cf == CF.Default) result.options.setMinWriteBufferNumberToMerge(2).setMaxWriteBufferNumber(4)
          result
        case CF.TxMeta =>
          val result = options(10.0, 2 << 10, txMetaCache)
          // optimizeForPointLookup replaces the configured block cache and table factory.
          result.options.setMemtableWholeKeyFiltering(true).setMemtablePrefixBloomSizeRatio(0.02).setDisableAutoCompactions(standaloneImport)
          result
        case CF.Tx         => options(10.0, 2 << 10, txCache)
        case CF.TxSnapshot => options(10.0, 2 << 10, txSnapshotCache)
        case CF.Api =>
          val result = options(10.0, 2 << 10, apiCache)
          // Reverse address scans require pinnable memtable values.
          result.options.setInplaceUpdateSupport(false)
          result
        case CF.InvokeResults => options(10.0, 2 << 10, apiCache)
        // Height precedes the tag so each flush appends past the existing data.
        case CF.ByHeight                                                   => options(10.0, 4 << 10, mainCache)
        case CF.DataHistory | CF.AssetBalanceHistory | CF.OrderFillHistory => options(12.0, 16 << 10, mainCache)
      }
    }

    val families = CF.values.toIndexedSeq.map(cf => cf -> optionsFor(cf))
    val descriptors = families.map { (cf, opts) =>
      new ColumnFamilyDescriptor(cf.name.utf8Bytes, opts.options.setCfPaths(cf.paths(dbDir.toPath)))
    }
    val db     = RocksDB.open(dbOptions.options, settings.directory, descriptors.asJava, handles)
    val caches = Seq(mainCache, apiCache, txMetaCache, txCache, txSnapshotCache)
    new RDB(db, handles.asScala.toIndexedSeq, dbOptions.resources ++ families.flatMap(_._2.resources) ++ caches)
  }

  private[wavesplatform] def initializeVersion(db: RocksDB): Unit = db.readWrite { rw =>
    val version = rw.get(Keys.version)
    if (version != StorageVersion) {
      if (rw.get(Keys.height) == Height(0)) rw.put(Keys.version, StorageVersion)
      else rejectVersion(version)
    }
  }

  // A writable open creates missing families, which prevents the previous node from reopening its DB.
  private[database] def incompatibleVersion(path: Path): Option[Int] =
    if (!Files.exists(path.resolve("CURRENT"))) None
    else
      Using.resource(new Options().setCfPaths(CF.Default.paths(path)).setMaxOpenFiles(32)) { options =>
        Using.resource(RocksDB.openReadOnly(options, path.toString)) { db =>
          val version = db.get(Keys.version)
          Option.when(version != StorageVersion && db.get(Keys.height) != Height(0))(version)
        }
      }

  private def rejectVersion(version: Int): Unit = {
    logger.error(
      s"Storage version $version is not compatible with expected version $StorageVersion! Rebuild node state by importing or syncing from scratch."
    )
    forceStopApplication(UnsupportedFeature)
  }

  /** Removes all the data from a non-essential column family by dropping it. It is re-created on the next [[open]], because the DB is opened
    * with `createMissingColumnFamilies`.
    */
  def truncateColumnFamily(settings: DBSettings, cfName: String): Unit = {
    val cf = truncatable.find(_.name == cfName).getOrElse {
      throw new IllegalArgumentException(s"$cfName is not one of ${NonEssentialColumnFamilies.mkString(", ")}")
    }
    Using.resource(openExisting(settings)) { rdb =>
      logger.info(s"Truncating $cfName")
      rdb.db.dropColumnFamily(rdb.handle(cf))
    }
  }

  def compactTxMeta(settings: DBSettings): Unit =
    Using.resource(openExisting(settings))(rdb => compactTxMeta(rdb))

  private[wavesplatform] def compactTxMeta(rdb: RDB): Unit =
    Using.resource(new CompactRangeOptions().setMaxSubcompactions(Runtime.getRuntime.availableProcessors())) { options =>
      val handle = rdb.txMetaHandle
      // defs, not vals: re-read after compaction
      def l0Files  = rdb.db.getProperty(handle, "rocksdb.num-files-at-level0")
      def sstBytes = rdb.db.getProperty(handle, "rocksdb.total-sst-files-size")
      logger.info(s"Compacting $TxMetaCF, $l0Files L0 files, $sstBytes bytes")
      rdb.db.compactRange(handle, null, null, options)
      logger.info(s"Compacted $TxMetaCF, $l0Files L0 files, $sstBytes bytes")
    }

  // open creates a missing DB, so a wrong config would make an offline tool silently work on a fresh empty one
  private def openExisting(settings: DBSettings): RDB =
    if (Files.exists(Path.of(settings.directory, "CURRENT"))) open(settings)
    else throw new IllegalStateException(s"No database at ${settings.directory}")

  private def newCache(capacity: SizeInBytes): LRUCache = new LRUCache(capacity.longValue, -1, false, 0.9)

  // The caller closes blockCache: it may be shared between column families
  private def newColumnFamilyOptions(
      bitsPerKey: Double,
      blockSize: Long,
      blockCache: Cache,
      writeBufferSize: SizeInBytes,
      bottommostFileCompactionDelay: Long,
      cf: CF
  ): OptionsWithResources[ColumnFamilyOptions] = {
    // RocksDB JNI has no dedicated setter for this option.
    val options =
      if (bottommostFileCompactionDelay == 0L) new ColumnFamilyOptions()
      else {
        val properties = new util.Properties()
        properties.setProperty("bottommost_file_compaction_delay", bottommostFileCompactionDelay.toString)
        Option(ColumnFamilyOptions.getColumnFamilyOptionsFromProps(properties))
          .getOrElse(throw new IllegalStateException("RocksDB could not set bottommost_file_compaction_delay"))
      }
    val bloomFilter = new BloomFilter(bitsPerKey)
    // Cuts compaction output at the 2-byte key tag; meaningless when the key starts with a height instead
    val sstPartitionerFactory = Option.when(cf != CF.ByHeight)(new SstPartitionerFixedPrefixFactory(2))

    val prefixScans = cf == CF.Default || cf == CF.Api || cf == CF.DataCurrent
    // Two bytes for the tag and eight for the address ID.
    if (prefixScans) options.useCappedPrefixExtractor(10).setMemtablePrefixBloomSizeRatio(if (cf == CF.DataCurrent) 0.1 else 0.25)

    options
      .setTableFormatConfig(
        new BlockBasedTableConfig()
          .setFilterPolicy(bloomFilter)
          .setOptimizeFiltersForMemory(true)
          .setCacheIndexAndFilterBlocks(true)
          .setPinL0FilterAndIndexBlocksInCache(prefixScans)
          .setFormatVersion(5)
          .setBlockSize(blockSize)
          .setBlockCache(blockCache)
          .setCacheIndexAndFilterBlocksWithHighPriority(true)
          // A full-file filter is megabytes, more than the cache can hold for every file, so each miss reloaded all of it.
          // Partitions let a lookup load only the few kilobytes it needs.
          .setIndexType(IndexType.kTwoLevelIndexSearch)
          .setPartitionFilters(true)
          .setDataBlockIndexType(DataBlockIndexType.kDataBlockBinaryAndHash)
          .setDataBlockHashTableUtilRatio(0.5)
      )
      .setWriteBufferSize(writeBufferSize.longValue)
      .setCompactionStyle(CompactionStyle.LEVEL)
      .setLevelCompactionDynamicLevelBytes(true)
      .setCompressionType(CompressionType.LZ4_COMPRESSION)
    sstPartitionerFactory.foreach(options.setSstPartitionerFactory)

    OptionsWithResources(options, Seq(options, bloomFilter) ++ sstPartitionerFactory)
  }

  private def createDbOptions(settings: DBSettings, maxTotalWalSize: Long): OptionsWithResources[DBOptions] = {
    val dbOptions = new DBOptions()
      .setCreateIfMissing(true)
      .setMaxTotalWalSize(maxTotalWalSize)
      .setIncreaseParallelism(settings.rocksdb.parallelism)
      .setBytesPerSync(2 << 20)
      .setCreateMissingColumnFamilies(true)
      .setMaxOpenFiles(settings.rocksdb.maxOpenFiles)
      .setMaxSubcompactions(2) // Write stalls expected without this option. Can lead to max_background_jobs * max_subcompactions background threads
      .setMaxManifestFileSize(200 << 20)
      .setAllowMmapReads(settings.rocksdb.allowMmapReads)
      .setAllowConcurrentMemtableWrite(false)

    if (settings.rocksdb.enableStatistics) {
      val statistics = new Statistics()
      OptionsWithResources(
        dbOptions.setStatistics(statistics),
        Seq(dbOptions, statistics)
      )
    } else OptionsWithResources(dbOptions, Seq(dbOptions))
  }

  private def checkDbDir(dbPath: Path): Unit =
    if (Files.exists(dbPath)) {
      Using(Files.list(dbPath)) { fileList =>
        fileList.iterator().asScala.exists(_.getFileName.toString.endsWith(".ldb"))
      } match {
        case Failure(exception) =>
          logger.error(s"Could not open data directory ${dbPath.toAbsolutePath.toString}", exception)
          forceStopApplication(FatalDBError)
        case Success(true) =>
          logger.error(
            s"Database directory ${dbPath.toAbsolutePath.toString} contains LevelDB files (.ldb) which is not compatible with current database. Please delete these files and restart node"
          )
          logger.error("FOR THIS REASON THE NODE STOPPED AUTOMATICALLY")
          forceStopApplication(FatalDBError)
        case _ =>
      }
    }
}
