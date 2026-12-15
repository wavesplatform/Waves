package com.wavesplatform.api

import com.wavesplatform.account.Address
import com.wavesplatform.common.state.ByteStr
import com.wavesplatform.database.{BalanceDistribution, DBExt, Keys, RDB}
import com.wavesplatform.state.{Height, StateSnapshot, TxMeta}
import com.wavesplatform.transaction.{Asset, CreateAliasTransaction, Transaction, TransactionType}
import monix.eval.Task
import monix.reactive.Observable

package object common {
  import AddressTransactions.*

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
      asset: Asset
  ): Observable[(Address, Long)] =
    rdb.db.resourceObservable
      .flatMap { resource =>
        val cursor = after.flatMap(address => resource.get(Keys.addressId(address)))
        Observable.fromIterator(Task {
          var pending = overrides.collect {
            case ((address, `asset`), value) if cursor.forall(id => resource.get(Keys.addressId(address)).forall(_.toLong > id.toLong)) =>
              address -> value
          }
          val balances = BalanceDistribution.iterator(rdb, resource, asset, height, cursor).map { case (address, balance) =>
            val adjusted = pending.getOrElse(address, balance)
            pending = pending.removed(address)
            address -> adjusted
          }
          (balances ++ pending.iterator).filter(_._2 > 0)
        })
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
