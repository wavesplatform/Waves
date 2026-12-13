package com.wavesplatform.api

import com.google.common.primitives.Longs
import com.wavesplatform.account.Address
import com.wavesplatform.common.state.ByteStr
import com.wavesplatform.database.{AddressId, DBExt, Keys, RDB}
import com.wavesplatform.state.{Height, StateSnapshot, TxMeta}
import com.wavesplatform.transaction.{Asset, CreateAliasTransaction, Transaction, TransactionType}
import monix.eval.Task
import monix.reactive.Observable

import scala.jdk.CollectionConverters.*

package object common {
  import AddressTransactions.*
  import BalanceDistribution.*

  def addressTransactions(
      rdb: RDB,
      maybeDiff: Option[(Height, StateSnapshot)],
      subject: Address,
      sender: Option[Address],
      types: Set[Transaction.Type],
      fromId: Option[ByteStr]
  ): Observable[TransactionMeta] =
    allAddressTransactions(rdb, maybeDiff, subject, sender, types, fromId).map { case (m, transaction, txNum) =>
      def loadISR(t: Transaction) =
        maybeDiff
          .flatMap { case (_, diff) => diff.scriptResults.get(t.id()) }
          .orElse(loadInvokeScriptResult(rdb.db, rdb.invokeResultsHandle, m.height, txNum))

      def loadETM(t: Transaction) =
        maybeDiff
          .flatMap { case (_, diff) => diff.ethereumTransactionMeta.get(t.id()) }
          .orElse(loadEthereumMetadata(rdb.db, rdb.apiHandle, m.height, txNum))

      TransactionMeta.create(
        m.height,
        transaction,
        m.status,
        m.spentComplexity,
        loadISR,
        loadETM
      )
    }

  def balanceDistribution(
      rdb: RDB,
      height: Int,
      after: Option[Address],
      overrides: Map[(Address, Asset), Long],
      globalPrefix: Array[Byte],
      addressId: Array[Byte] => AddressId,
      asset: Asset
  ): Observable[(Address, Long)] =
    rdb.db.resourceObservable
      .flatMap { resource =>
        val cursor = after.flatMap(address => resource.get(Keys.addressId(address)))
        resource.fullIterator.seek(globalPrefix ++ cursor.fold(Array.emptyByteArray)(id => Longs.toByteArray(id.toLong + 1)))
        val pending = overrides.filter { case ((address, a), _) =>
          a == asset && cursor.forall(id => resource.get(Keys.addressId(address)).forall(_.toLong > id.toLong))
        }
        Observable.fromIterator(
          Task(new BalanceIterator(resource, rdb.assetHistoryHandle, globalPrefix, addressId, asset, height, pending).asScala.filter(_._2 > 0))
        )
      }

  def aliasesOfAddress(
      rdb: RDB,
      maybeDiff: => Option[(Height, StateSnapshot)],
      address: Address
  ): Observable[(Height, CreateAliasTransaction)] = {
    val disabledAliases = rdb.db.get(Keys.disabledAliases)
    addressTransactions(rdb, maybeDiff, address, Some(address), Set(TransactionType.CreateAlias), None)
      .collect {
        case TransactionMeta(height, cat: CreateAliasTransaction, TxMeta.Status.Succeeded)
            if disabledAliases.isEmpty || !disabledAliases(cat.alias) =>
          height -> cat
      }
  }

  def loadTransactionMeta(rdb: RDB, maybeSnapshot: => Option[(Height, StateSnapshot)])(
      tuple: (TxMeta, Transaction)
  ): TransactionMeta = {
    val (meta, transaction) = tuple
    TransactionMeta.create(
      meta.height,
      transaction,
      meta.status,
      meta.spentComplexity,
      ist =>
        maybeSnapshot
          .flatMap { case (_, s) => s.scriptResults.get(ist.id()) }
          .orElse(loadInvokeScriptResult(rdb.db, rdb.txMetaHandle, rdb.invokeResultsHandle, ist.id())),
      et =>
        maybeSnapshot
          .flatMap { case (_, s) => s.ethereumTransactionMeta.get(et.id()) }
          .orElse(loadEthereumMetadata(rdb.db, rdb.txMetaHandle, rdb.apiHandle, et.id()))
    )
  }
}
