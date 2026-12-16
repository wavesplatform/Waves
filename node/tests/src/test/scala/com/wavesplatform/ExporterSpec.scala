package com.wavesplatform

import com.google.common.primitives.Ints
import com.wavesplatform.block.Block
import com.wavesplatform.database.{KeyTag, Keys, loadBlock, writeTransaction}
import com.wavesplatform.db.WithDomain
import com.wavesplatform.db.WithState.AddrWithBalance
import com.wavesplatform.history.Domain
import com.wavesplatform.protobuf.block.PBBlocks
import com.wavesplatform.state.{Height, TxMeta, TxNum}
import com.wavesplatform.test.*
import com.wavesplatform.test.DomainPresets.WavesSettingsOps
import com.wavesplatform.transaction.{EthTxGenerator, TxHelpers}
import com.wavesplatform.transaction.Asset.Waves

import java.io.ByteArrayOutputStream

class ExporterSpec extends FreeSpec with WithDomain with MixedChain {
  private def lengthPrefixed(records: Seq[Array[Byte]]): Array[Byte] =
    records.flatMap(r => Ints.toByteArray(r.length) ++ r).toArray

  private def storedSnapshots(d: Domain, height: Int): Seq[Array[Byte]] = {
    val records = Seq.newBuilder[Array[Byte]]
    val prefix  = KeyTag.NthTransactionStateSnapshotAtHeight.prefixBytes ++ Ints.toByteArray(height)
    d.rdb.iterateOver(prefix, Some(d.rdb.txSnapshotHandle))(e => records += e.getValue)
    records.result()
  }

  "exports every persisted block after genesis" - {
    "as length-prefixed block bytes" in withMixedChain { d =>
      val height = d.rocksDBWriter.height
      val out    = new ByteArrayOutputStream()

      Exporter.exportBlocks(d.rdb, height, legacy = true, out, None)

      val blocks = (2 to height).map(h => loadBlock(Height(h), d.rdb).get)
      blocks.map(_.header.version) should contain allOf (Block.NgBlockVersion, Block.ProtoBlockVersion)
      out.toByteArray shouldBe lengthPrefixed(blocks.map(_.bytes()))
    }

    "as length-prefixed protobuf blocks without chain id in the protobuf format" in withMixedChain { d =>
      val height = d.rocksDBWriter.height
      val out    = new ByteArrayOutputStream()

      Exporter.exportBlocks(d.rdb, height, legacy = false, out, None)

      val expected = (2 to height).map(h => PBBlocks.clearChainId(PBBlocks.protobuf(loadBlock(Height(h), d.rdb).get)).toByteArray)
      out.toByteArray shouldBe lengthPrefixed(expected)
    }

    "refusing an Ethereum transaction stored in a legacy block" in withMixedChain { d =>
      val eth = EthTxGenerator.generateEthTransfer(TxHelpers.defaultEthSigner, TxHelpers.secondAddress, 1, Waves)
      val key = Keys.transactionAt(Height(2), TxNum(0.toShort), d.rdb.txHandle)
      d.rdb.db.put(d.rdb.txHandle, key.keyBytes, writeTransaction(TxMeta(Height(2), TxMeta.Status.Succeeded, 0) -> eth))

      (the[IllegalStateException] thrownBy Exporter.exportBlocks(
        d.rdb,
        d.rocksDBWriter.height,
        legacy = true,
        new ByteArrayOutputStream(),
        None
      )).getMessage should include("height 2")
    }

    "exports blocks without stored snapshots and explains why snapshot export is unavailable" in {
      withDomain(mixedChainSettings.withoutTransactionStateSnapshots, Seq(AddrWithBalance(TxHelpers.defaultAddress))) { d =>
        d.appendBlock(Block.NgBlockVersion, TxHelpers.transfer())
        d.appendBlock(Block.NgBlockVersion)
        val out = new ByteArrayOutputStream()
        Exporter.exportBlocks(d.rdb, 2, legacy = true, out, None)
        out.size() should be > 0
        val error = intercept[IllegalStateException] {
          Exporter.exportBlocks(d.rdb, 2, legacy = true, out, Some(new ByteArrayOutputStream()))
        }
        error.getMessage should include("store-transaction-state-snapshots")
      }
    }

    "with each block's stored transaction snapshots" in withMixedChain { d =>
      val height    = d.rocksDBWriter.height
      val snapshots = new ByteArrayOutputStream()

      Exporter.exportBlocks(d.rdb, height, legacy = true, new ByteArrayOutputStream(), Some(snapshots))

      val expected = (2 to height).map(h => lengthPrefixed(storedSnapshots(d, h)))
      snapshots.toByteArray shouldBe lengthPrefixed(expected)
    }
  }
}
