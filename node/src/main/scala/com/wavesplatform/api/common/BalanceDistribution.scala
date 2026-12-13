package com.wavesplatform.api.common

import com.google.common.collect.AbstractIterator
import com.google.common.primitives.{Ints, Longs}
import com.wavesplatform.account.Address
import com.wavesplatform.database.{AddressId, CurrentBalance, DBResource, Keys, RDB}
import com.wavesplatform.transaction.Asset

import scala.annotation.tailrec

object BalanceDistribution {
  class BalanceIterator(
      resource: DBResource,
      history: RDB.AssetHistoryHandle,
      globalPrefix: Array[Byte],
      addressId: Array[Byte] => AddressId,
      asset: Asset,
      height: Int,
      private var pendingPortfolios: Map[(Address, Asset), Long]
  ) extends AbstractIterator[(Address, Long)] {
    @inline
    private def stillSameAddress(expected: AddressId): Boolean = resource.fullIterator.isValid && {
      val maybeNext = resource.fullIterator.key()
      maybeNext.startsWith(globalPrefix) && addressId(maybeNext) == expected
    }
    @tailrec
    private def findNextBalance(): Option[(Address, Long)] = {
      if (!resource.fullIterator.isValid) None
      else {
        val key = resource.fullIterator.key()
        if (!key.startsWith(globalPrefix)) None
        else {
          val aid     = addressId(key)
          val address = resource.get(Keys.idToAddress(aid))
          val balance = asset match {
            case issued: Asset.IssuedAsset =>
              resource.fullIterator.next()
              CurrentBalance
                .atHeight(resource.get(Keys.assetBalance(aid, issued)), height, h => resource.get(Keys.assetBalanceAt(aid, issued, h, history)))
                .fold(0L)(_._2)
            case Asset.Waves =>
              var amount = 0L
              while (stillSameAddress(aid)) {
                if (Ints.fromByteArray(resource.fullIterator.key.takeRight(4)) <= height)
                  amount = Longs.fromByteArray(resource.fullIterator.value())
                resource.fullIterator.next()
              }
              amount
          }

          val adjustedBalance = pendingPortfolios.getOrElse((address, asset), balance)
          pendingPortfolios = pendingPortfolios.removed((address, asset))

          if (adjustedBalance > 0)
            Some(address -> adjustedBalance)
          else
            findNextBalance()
        }
      }
    }

    override def computeNext(): (Address, Long) = findNextBalance() match {
      case Some(balance) => balance
      case None =>
        pendingPortfolios.headOption
          .collect { case (key @ (address, `asset`), balance) =>
            pendingPortfolios -= key
            address -> balance
          }
          .getOrElse(endOfData())
    }
  }
}
