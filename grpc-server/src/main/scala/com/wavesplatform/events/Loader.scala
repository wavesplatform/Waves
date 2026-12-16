package com.wavesplatform.events

import com.wavesplatform.api.common.CommonBlocksApi
import com.wavesplatform.api.grpc.*
import com.wavesplatform.common.state.ByteStr
import com.wavesplatform.common.utils.Base58
import com.wavesplatform.database.{DBExt, ReadOnlyDB}
import com.wavesplatform.events.protobuf.BlockchainUpdated as PBBlockchainUpdated
import com.wavesplatform.events.protobuf.BlockchainUpdated.Append.Body
import com.wavesplatform.protobuf.*
import com.wavesplatform.protobuf.block.PBBlock
import com.wavesplatform.state.Height
import com.wavesplatform.utils.ScorexLogging
import monix.reactive.Observable
import org.rocksdb.RocksDB

import scala.collection.mutable.ArrayBuffer

class Loader(db: RocksDB, blocksApi: CommonBlocksApi, target: Option[(Int, ByteStr)], streamId: String) extends ScorexLogging {
  private def loadBatch(fromHeight: Height): Seq[PBBlockchainUpdated] = db.readOnly { res =>
    res.withFullIterator { iter =>
      iter.seek(fromHeight.toByteArray)
      val buffer = ArrayBuffer[PBBlockchainUpdated]()

      while (iter.isValid && buffer.size < 100 && target.forall { case (h, _) => fromHeight + buffer.size <= Height(h) }) {
        buffer.append(Loader.parseUpdate(iter.value(), blocksApi, fromHeight + buffer.size))
        iter.next()
      }

      for ((h, id) <- target if h == fromHeight.toInt + buffer.size - 1; u <- buffer.lastOption) {
        require(
          u.id.toByteArray.sameElements(id.arr),
          s"Stored update ${Base58.encode(u.id.toByteArray)} at ${u.height} does not match target $id at $h"
        )
      }

      buffer.toSeq
    }(Seq.empty)
  }

  private def streamFrom(fromHeight: Height): Observable[PBBlockchainUpdated] = Observable.defer {
    val nextBatch = loadBatch(fromHeight)
    if (nextBatch.isEmpty) Observable.empty
    else Observable.fromIterable(nextBatch) ++ streamFrom(fromHeight + nextBatch.size)
  }

  def loadUpdates(fromHeight: Height): Observable[PBBlockchainUpdated] = {
    log.trace(s"[$streamId] Loading stored updates from $fromHeight up to ${target.fold("the most recent one") { case (h, id) => s"$id at $h" }}")
    streamFrom(fromHeight)
  }
}

object Loader {
  def parseUpdate(bs: Array[Byte], blocksApi: CommonBlocksApi, height: Height): PBBlockchainUpdated =
    PBBlockchainUpdated
      .parseFrom(bs)
      .update(
        _.append.update(
          _.body.modify {
            case Body.Block(value) =>
              Body.Block(value.copy(block = blocksApi.blockAtHeight(height).map { case (meta, txs) =>
                PBBlock(Some(meta.header.toPBHeader), meta.signature.toByteString, txs.map(_._2.toPB))
              }))
            case other => other
          }
        )
      )

  def loadUpdate(res: ReadOnlyDB, blocksApi: CommonBlocksApi, height: Height): PBBlockchainUpdated =
    parseUpdate(res.get(Repo.keyForHeight(height)), blocksApi, height)

}
