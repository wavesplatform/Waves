package com.wavesplatform.api.common

import com.google.common.primitives.Ints
import com.google.common.collect.AbstractIterator
import com.wavesplatform.account.Address
import com.wavesplatform.api.common.AddressTransactions.TxByAddressIterator.BatchSize
import com.wavesplatform.common.state.ByteStr
import com.wavesplatform.database.RDB.CF
import com.wavesplatform.database.protobuf.EthereumTransactionMeta
import com.wavesplatform.database.{AddressId, ReadOnlyDB, Key, Keys, RDB, readTransactionHNSeqAndType}
import com.wavesplatform.state.{Height, InvokeScriptResult, StateSnapshot, TransactionId, TxMeta, TxNum}
import com.wavesplatform.transaction.{Authorized, EthereumTransaction, GenesisTransaction, Transaction, TransactionType}
import monix.eval.Task
import monix.reactive.Observable

import scala.collection.mutable.ArrayBuffer
import scala.jdk.CollectionConverters.*

object AddressTransactions {
  private def loadTransactions(
      db: ReadOnlyDB,
      keys: ArrayBuffer[Key[Option[(TxMeta, Transaction)]]],
      nums: ArrayBuffer[TxNum],
      sizes: ArrayBuffer[Int],
      sender: Option[Address]
  ): Seq[(TxMeta, Transaction, TxNum)] =
    db.multiGetOpt(keys, sizes)
      .view
      .zip(nums)
      .flatMap {
        case (Some((m, tx: Authorized)), txNum) if sender.forall(_ == tx.sender.toAddress)         => Some((m, tx, txNum))
        case (Some((m, gt: GenesisTransaction)), txNum) if sender.isEmpty                          => Some((m, gt, txNum))
        case (Some((m, et: EthereumTransaction)), txNum) if sender.forall(_ == et.senderAddress()) => Some((m, et, txNum))
        case _                                                                                     => None
      }
      .toSeq

  def loadInvokeScriptResult(rdb: RDB, txId: ByteStr): Option[InvokeScriptResult] =
    rdb.readOnly { ro =>
      for {
        tm     <- ro.get(Keys.transactionMetaById(TransactionId(txId), rdb.txMetaHandle))
        result <- ro.get(Keys.invokeScriptResult(Height(tm.height), TxNum(tm.num.toShort), rdb.invokeResultsHandle))
      } yield result
    }

  def loadInvokeScriptResult(rdb: RDB, height: Height, txNum: TxNum): Option[InvokeScriptResult] =
    rdb.get(Keys.invokeScriptResult(height, txNum, rdb.invokeResultsHandle))

  def loadEthereumMetadata(rdb: RDB, txId: ByteStr): Option[EthereumTransactionMeta] =
    rdb.readOnly { ro =>
      for {
        tm <- ro.get(Keys.transactionMetaById(TransactionId(txId), rdb.txMetaHandle))
        m  <- ro.get(Keys.ethereumTransactionMeta(Height(tm.height), TxNum(tm.num.toShort), rdb.apiHandle))
      } yield m
    }

  def loadEthereumMetadata(rdb: RDB, height: Height, txNum: TxNum): Option[EthereumTransactionMeta] =
    rdb.get(Keys.ethereumTransactionMeta(height, txNum, rdb.apiHandle))

  def allAddressTransactions(
      rdb: RDB,
      maybeSnapshot: Option[(Height, StateSnapshot)],
      subject: Address,
      sender: Option[Address],
      types: Set[Transaction.Type],
      fromId: Option[ByteStr]
  ): Observable[(TxMeta, Transaction, TxNum)] = {
    val diffTxs = transactionsFromSnapshot(maybeSnapshot, subject, sender, types, fromId)

    val dbTxs = transactionsFromDB(
      rdb,
      subject,
      sender,
      types,
      fromId.filterNot(id => maybeSnapshot.exists(_._2.transactions.contains(id)))
    )

    // TODO: temporary
    Observable.fromIterable(diffTxs) ++ dbTxs.filterNot { case (_, dbTx, _) =>
      diffTxs.exists { case (_, diffTx, _) => diffTx.id() == dbTx.id() }
    }
  }

  def transactionsFromDB(
      rdb: RDB,
      subject: Address,
      sender: Option[Address],
      types: Set[Transaction.Type],
      fromId: Option[ByteStr]
  ): Observable[(TxMeta, Transaction, TxNum)] =
    rdb.readOnlyObservable(rdb.apiHandle).flatMap { dbResource =>
      dbResource
        .get(Keys.addressId(subject))
        .fold(Observable.empty[(TxMeta, Transaction, TxNum)]) { addressId =>
          val (maxHeight, maxTxNum) =
            fromId
              .flatMap(id => dbResource.get(Keys.transactionMetaById(TransactionId(id), rdb.txMetaHandle)))
              .fold[(Height, TxNum)](Height(Int.MaxValue) -> TxNum(Short.MaxValue)) { tm =>
                Height(tm.height) -> TxNum(tm.num.toShort)
              }

          Observable
            .fromIterator(
              Task(new TxByAddressIterator(dbResource, rdb.txHandle, rdb.apiHandle, addressId, maxHeight, maxTxNum, sender, types).asScala)
            )
            .concatMapIterable(identity)
        }
    }

  private def transactionsFromSnapshot(
      maybeSnapshot: Option[(Height, StateSnapshot)],
      subject: Address,
      sender: Option[Address],
      types: Set[Transaction.Type],
      fromId: Option[ByteStr]
  ): Seq[(TxMeta, Transaction, TxNum)] =
    (for {
      (height, snapshot) <- maybeSnapshot.toSeq
      (nti, idx)         <- snapshot.transactions.values.toSeq.zipWithIndex.reverse
      if nti.affected(subject)
    } yield (TxMeta(height, nti.status, nti.spentComplexity), nti.transaction, idx))
      .dropWhile { case (_, tx, _) => fromId.isDefined && !fromId.contains(tx.id()) }
      .dropWhile { case (_, tx, _) => fromId.contains(tx.id()) }
      .filter { case (_, tx, _) => types.isEmpty || types.contains(tx.tpe) }
      .collect { case (m, tx: Authorized, idx) if sender.forall(_ == tx.sender.toAddress) => (m, tx, TxNum(idx.toShort)) }

  private class TxByAddressIterator(
      db: ReadOnlyDB,
      txHandle: CF.Tx.Handle,
      apiHandle: CF.Api.Handle,
      addressId: AddressId,
      maxHeight: Height,
      maxTxNum: TxNum,
      sender: Option[Address],
      types: Set[Transaction.Type]
  ) extends AbstractIterator[Seq[(TxMeta, Transaction, TxNum)]] {
    db.withPrefixIterator(_.seekForPrev(Keys.addressTransactionHN(addressId, maxHeight, apiHandle).keyBytes))(())

    final override def computeNext(): Seq[(TxMeta, Transaction, TxNum)] = db.withPrefixIterator { dbIterator =>
      val keysBuffer  = new ArrayBuffer[Key[Option[(TxMeta, Transaction)]]]()
      val numsBuffer  = new ArrayBuffer[TxNum]()
      val sizesBuffer = new ArrayBuffer[Int]()
      while (dbIterator.isValid && keysBuffer.length < BatchSize) {
        val height = Height(Ints.fromByteArray(dbIterator.key().takeRight(Ints.BYTES)))
        val txs    = readTransactionHNSeqAndType(dbIterator.value())
        dbIterator.prev()
        val page = if (height == maxHeight) txs.dropWhile(_._2 >= maxTxNum) else txs
        page.foreach { case (tp, txNum, size) =>
          if (types.isEmpty || types(TransactionType.fromId(tp))) {
            keysBuffer.addOne(Keys.transactionAt(height, txNum, txHandle))
            numsBuffer.addOne(txNum)
            sizesBuffer.addOne(size)
          }
        }
      }
      if (keysBuffer.nonEmpty) {
        loadTransactions(db, keysBuffer, numsBuffer, sizesBuffer, sender)
      } else
        endOfData()
    }(endOfData())
  }

  object TxByAddressIterator {
    val BatchSize = 50
  }
}
