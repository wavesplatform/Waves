package com.wavesplatform.database

import com.google.common.primitives.{Ints, Longs}
import com.wavesplatform.account.Address
import com.wavesplatform.transaction.Asset

object BalanceDistribution {
  def iterator(rdb: RDB, resource: ReadOnlyDB, asset: Asset, height: Int, after: Option[AddressId]): Iterator[(Address, Long)] = {
    val prefix = asset match {
      case a: Asset.IssuedAsset => KeyTag.AssetHolder.prefixBytes ++ a.id.arr
      case Asset.Waves          => KeyTag.WavesBalanceHistory.prefixBytes
    }
    resource.withFullIterator(_.seek(prefix ++ after.fold(Array.emptyByteArray)(id => Longs.toByteArray(id.toLong + 1))))(())

    new Iterator[(Address, Long)] {
      override def hasNext: Boolean = resource.withFullIterator(iter => iter.isValid && iter.key().startsWith(prefix))(false)

      override def next(): (Address, Long) = resource.withFullIterator { iter =>
        if (!iter.isValid || !iter.key().startsWith(prefix)) throw new NoSuchElementException("end of balance distribution")
        val key = iter.key()
        val aid = AddressId.fromByteArray(key.slice(prefix.length, prefix.length + Longs.BYTES))
        val balance = asset match {
          case a: Asset.IssuedAsset =>
            iter.next()
            resource.assetBalanceAtHeight(aid, a, height, rdb.assetBalanceHistoryHandle).fold(0L)(_._2)
          case Asset.Waves =>
            val addressPrefix = key.dropRight(Ints.BYTES)
            var amount        = 0L
            while (iter.isValid && iter.key().startsWith(addressPrefix)) {
              if (Ints.fromByteArray(iter.key().takeRight(Ints.BYTES)) <= height)
                amount = Longs.fromByteArray(iter.value())
              iter.next()
            }
            amount
        }
        resource.get(Keys.idToAddress(aid)) -> balance
      }(throw new NoSuchElementException("closed balance distribution"))
    }
  }
}
