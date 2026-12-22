package com.wavesplatform.database

import com.google.common.collect.Maps
import com.wavesplatform.metrics.RocksDBStats
import com.wavesplatform.metrics.RocksDBStats.DbHistogramExt
import com.wavesplatform.state.Height
import com.wavesplatform.transaction.Asset.IssuedAsset
import org.rocksdb.{ColumnFamilyHandle, ReadOptions, RocksIterator}
import sun.nio.ch.Util

import scala.jdk.CollectionConverters.*
import scala.util.Using

class ReadOnlyDB private[database] (access: DBExt, iteratorCF: ColumnFamilyHandle) {
  private val db          = access.db
  private val snapshot    = db.getSnapshot
  private val readOptions = new ReadOptions().setSnapshot(snapshot).setVerifyChecksums(false)

  protected final def cf(key: Key[?]): ColumnFamilyHandle = access.resolve(key.columnFamily)

  private def read(key: Key[?]): Array[Byte] = {
    val bytes = db.get(cf(key), readOptions, key.keyBytes)
    RocksDBStats.read.recordTagged(key, bytes)
    bytes
  }

  def get[V](key: Key[V]): V             = key.parse(read(key))
  def get(key: Array[Byte]): Array[Byte] = db.get(readOptions, key)
  def has(key: Key[?]): Boolean          = read(key) != null

  def fromHistory[A](historyKey: Key[Seq[Height]], valueKey: Height => Key[A]): Option[A] =
    get(historyKey).headOption.map(h => get(valueKey(h)))

  def hasInHistory(historyKey: Key[Seq[Height]], valueKey: Height => Key[?]): Boolean =
    get(historyKey).headOption.exists(h => has(valueKey(h)))

  def assetBalanceAtHeight(aid: AddressId, asset: IssuedAsset, height: Int): Option[(Int, Long)] =
    CurrentBalance.atHeight(get(Keys.assetBalance(aid, asset)), height, h => get(Keys.assetBalanceAt(aid, asset, h)))

  // Keep one result per input key. Callers zip these with transaction numbers and asset IDs.
  def multiGet[A](keys: collection.IndexedSeq[Key[A]], valBufferSize: Int): Seq[Option[A]] =
    readBatch(keys, _ => valBufferSize)((key, bytes) => Some(key.parse(bytes)))

  def multiGet[A](keys: collection.IndexedSeq[Key[A]], valBufSizes: collection.IndexedSeq[Int]): Seq[Option[A]] = {
    require(keys.size == valBufSizes.size)
    readBatch(keys, valBufSizes)((key, bytes) => Some(key.parse(bytes)))
  }

  def multiGetOpt[A](keys: collection.IndexedSeq[Key[Option[A]]], valBufferSize: Int): Seq[Option[A]] =
    readBatch(keys, _ => valBufferSize)((key, bytes) => key.parse(bytes))

  def multiGetOpt[A](keys: collection.IndexedSeq[Key[Option[A]]], valBufSizes: collection.IndexedSeq[Int]): Seq[Option[A]] = {
    require(keys.size == valBufSizes.size)
    readBatch(keys, valBufSizes)((key, bytes) => key.parse(bytes))
  }

  private def readBatch[A, B](keys: collection.IndexedSeq[Key[A]], size: Int => Int)(
      decode: (Key[A], Array[Byte]) => Option[B]
  ): Seq[Option[B]] = {
    if (keys.isEmpty) return Seq.empty
    val keyBuffers = getKeyBuffersFromKeys(keys)
    val values = Vector.tabulate(keys.size) { i =>
      val buffer = Util.getTemporaryDirectBuffer(size(i))
      buffer.clear()
    }
    try {
      val results = db.multiGetByteBuffers(readOptions, keys.map(cf).asJava, keyBuffers.asJava, values.asJava)
      Vector.tabulate(keys.size) { i =>
        val result = results.get(i)
        if (!found(result.status)) None
        else {
          val bytes =
            if (result.requiredSize > result.value.remaining()) read(keys(i))
            else {
              val arr = new Array[Byte](result.requiredSize)
              result.value.get(arr)
              arr
            }
          decode(keys(i), bytes)
        }
      }
    } finally {
      keyBuffers.foreach(Util.releaseTemporaryDirectBuffer)
      values.foreach(Util.releaseTemporaryDirectBuffer)
    }
  }

  private var closed                        = false
  private var prefixIterator: RocksIterator = null
  private var fullIterator: RocksIterator   = null

  // Cancellation can race with the first seek or a later batch. Protect both creation and use with the same lock as close.
  def withPrefixIterator[A](use: RocksIterator => A)(ifClosed: => A): A = synchronized {
    if (closed) ifClosed
    else {
      if (prefixIterator == null) prefixIterator = db.newIterator(iteratorCF, prefixOptions)
      use(prefixIterator)
    }
  }

  def withFullIterator[A](use: RocksIterator => A)(ifClosed: => A): A = synchronized {
    if (closed) ifClosed
    else {
      if (fullIterator == null) fullIterator = db.newIterator(iteratorCF, fullOptions)
      use(fullIterator)
    }
  }

  private[database] def close(): Unit = synchronized {
    if (!closed) {
      closed = true
      if (prefixIterator != null) prefixIterator.close()
      if (fullIterator != null) fullIterator.close()
      readOptions.close()
      db.releaseSnapshot(snapshot)
    }
  }

  private def fullOptions   = readOptions.setTotalOrderSeek(true).setPrefixSameAsStart(false)
  private def prefixOptions = readOptions.setTotalOrderSeek(false).setPrefixSameAsStart(true)

  def newIterator: RocksIterator = db.newIterator(iteratorCF, fullOptions)

  def iterateOverWithSeek(prefix: Array[Byte], seek: Array[Byte], cfh: Option[ColumnFamilyHandle] = None, fillCache: Boolean = true)(
      f: DBEntry => Boolean
  ): Unit =
    Using.resource(new ReadOptions(fullOptions).setFillCache(fillCache)) { options =>
      Using.resource(db.newIterator(cfh.getOrElse(iteratorCF), options)) { iter =>
        iter.seek(seek)
        var continue = true
        while (continue && iter.isValid) {
          val key = iter.key()
          continue = key.startsWith(prefix) && f(Maps.immutableEntry(key, iter.value()))
          if (continue) iter.next()
        }
        iter.status()
      }
    }

  def iterateOver(prefix: Array[Byte], cfh: Option[ColumnFamilyHandle] = None, fillCache: Boolean = true)(f: DBEntry => Unit): Unit =
    iterateOverWithSeek(prefix, prefix, cfh, fillCache) { entry =>
      f(entry)
      true
    }

  /** Tries to find the exact key if prefix.length < 10.
    * @see
    *   RDB.newColumnFamilyOptions
    */
  def prefixExists(prefix: Array[Byte], cfh: ColumnFamilyHandle): Boolean =
    Using.resource(db.newIterator(cfh, prefixOptions)) { iter =>
      iter.seek(prefix)
      iter.status()
      iter.isValid
    }
}
