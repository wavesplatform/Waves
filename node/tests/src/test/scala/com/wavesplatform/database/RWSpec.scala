package com.wavesplatform.database

import com.wavesplatform.db.WithState
import com.wavesplatform.state.{Height, TxNum}
import com.wavesplatform.test.FreeSpec
import com.wavesplatform.utils.*
import monix.execution.schedulers.TestScheduler
import monix.reactive.Observable
import org.rocksdb.{RocksDBException, RocksIterator, Status}

import scala.collection.mutable.ArrayBuffer

class RWSpec extends FreeSpec with WithState {
  private def bytes(s: String): Array[Byte] = s.utf8Bytes

  private def valueOf(rdb: RDB, key: String): Option[String] = Option(rdb.db.get(bytes(key))).map(new String(_, "UTF-8"))

  "storage version 6 keeps the persisted key tag ordinals" in {
    val names = """
                  |Version Height HeightOf WavesBalance WavesBalanceHistory AssetBalanceHistory AssetBalance AssetDetailsHistory
                  |AssetDetails LeaseBalanceHistory LeaseBalance LeaseDetailsHistory LeaseDetails FilledVolumeAndFeeHistory
                  |FilledVolumeAndFee ChangedAddresses ChangedWavesBalances AddressIdOfAlias LastAddressId AddressId IdToAddress
                  |AddressScriptHistory AddressScript ApprovedFeatures ActivatedFeatures DataHistory Data SponsorshipHistory
                  |Sponsorship CarryFee AssetScriptHistory AssetScript SafeRollbackHeight LastCleanupHeight BlockInfoAtHeight
                  |NthTransactionInfoAtHeight AddressTransactionHeightTypeAndNums TransactionMetaById InvokeScriptResult
                  |DisabledAliases AssetStaticInfo NftPossession IssuedAssets UpdatedAssets SponsoredAssets StateHash
                  |EthereumTransactionMeta NthTransactionStateSnapshotAtHeight MaliciousMinerBanHeights BlockStateHash
                  |AddressLeaseInfoSeq FinalizedBlockHeight FinalizedBlockHeightAt CommittedGenerators ConflictGenerators
                  |CommitmentTransactions GeneratorBalances AssetHolder
                  |""".stripMargin.trim.split("\\s+").toList
    RDB.StorageVersion shouldBe 6
    KeyTag.values.take(names.size).map(_.toString).toList shouldBe names
  }

  "address transaction entries occupy seven bytes apiece" in {
    val entries = Seq((1.toByte, TxNum(42), 1024), (7.toByte, TxNum(0), 65536))
    val encoded = writeTransactionHNSeqAndType(entries)
    encoded.length shouldBe 14
    readTransactionHNSeqAndType(encoded) shouldBe entries
    readTransactionHNSeqAndType(Array.emptyByteArray) shouldBe empty
    intercept[IllegalArgumentException](readTransactionHNSeqAndType(encoded.drop(1)))
  }

  "only NotFound is a missing key" in {
    def status(code: Status.Code) = new Status(code, Status.SubCode.None, "test")
    found(status(Status.Code.Ok)) shouldBe true
    found(status(Status.Code.NotFound)) shouldBe false
    intercept[RocksDBException](found(status(Status.Code.IOError)))
    intercept[RocksDBException](found(status(Status.Code.Corruption)))
  }

  "keys with identical bytes in different families are distinct" in {
    val height = Height(1)
    val a      = Key.fromBytes(KeyTag.Height, height.toByteArray, identity, identity)
    val b      = Key.fromBytes(KeyTag.BlockStateHash, height.toByteArray, identity, identity)
    Set(a, b).size shouldBe 2
  }

  "multi-get keeps missing keys in place" in tempDb { rdb =>
    val keys = ArrayBuffer(Keys.height, Keys.safeRollbackHeight, Keys.lastCleanupHeight)
    rdb.readWrite { rw =>
      rw.put(keys.head, Height(7))
      rw.delete(keys(1))
      rw.put(keys.last, Height(3))
    }
    rdb.readOnly { ro =>
      ro.multiGet(keys, 4).toList shouldBe List(Some(Height(7)), None, Some(Height(3)))
    }
  }

  "multi-get reads mixed column families from one snapshot" in tempDb { rdb =>
    val keys =
      Vector(Keys.finalizedHeight, Keys.finalizedHeightAt(Height(4)), Keys.finalizedHeightAt(Height(5)))
    rdb.readWrite { rw =>
      rw.put(keys.head, Some(Height(3)))
      rw.put(keys.last, Some(Height(4)))
    }
    rdb.readOnly { ro =>
      rdb.readWrite(_.put(keys.head, Some(Height(5))))
      val expected = Seq(Some(Height(3)), None, Some(Height(4)))
      ro.multiGetOpt(keys, 4) shouldBe expected
      ro.multiGetOpt(keys, Vector(4, 4, 4)) shouldBe expected
      ro.get(keys.head) shouldBe expected.head
      ro.has(keys(1)) shouldBe false
    }
    rdb.get(keys.head) shouldBe Some(Height(5))
  }

  "closing a reader closes its iterator and prevents another seek" in tempDb { rdb =>
    val (reader, iterator) = rdb.readOnly { ro =>
      ro.withPrefixIterator(it => (ro, it))(fail("closed too early"))
    }
    iterator.isOwningHandle shouldBe false
    reader.withPrefixIterator(_ => fail("reopened"))(())
    reader.withFullIterator(_ => fail("opened after close"))(())
  }

  "cancelling a stream releases its snapshot and iterator" in tempDb { rdb =>
    implicit val scheduler: TestScheduler = TestScheduler()
    var iterator: RocksIterator           = null
    val snapshots                         = rdb.db.getLongProperty("rocksdb.num-snapshots")
    val stream = rdb
      .readOnlyObservable(RDB.CF.Api)
      .flatMap { ro =>
        ro.withPrefixIterator(it => iterator = it)(fail("closed too early"))
        Observable.never[Unit]
      }
      .completedL
      .runToFuture
    scheduler.tick()
    iterator.isOwningHandle shouldBe true
    rdb.db.getLongProperty("rocksdb.num-snapshots") shouldBe snapshots + 1
    stream.cancel()
    scheduler.tick()
    iterator.isOwningHandle shouldBe false
    rdb.db.getLongProperty("rocksdb.num-snapshots") shouldBe snapshots
  }

  "batch reads see committed values and a failed callback discards writes" in tempDb { rdb =>
    rdb.readWrite(_.put(Keys.height, Height(1)))
    intercept[IllegalStateException] {
      rdb.readWrite { rw =>
        rw.put(Keys.height, Height(2))
        rw.get(Keys.height) shouldBe Height(1)
        throw new IllegalStateException("abort")
      }
    }
    rdb.get(Keys.height) shouldBe Height(1)
  }

  "a batch leaves the same state as its operations applied in order" - {
    "the last write to a key wins" in tempDb { rdb =>
      rdb.readWrite { rw =>
        rw.put(bytes("b"), bytes("first"))
        rw.put(bytes("a"), bytes("other"))
        rw.delete(bytes("b"))
        rw.put(bytes("b"), bytes("last"))
        rw.put(bytes("c"), bytes("deleted"))
        rw.delete(bytes("c"))
      }

      (valueOf(rdb, "a"), valueOf(rdb, "b"), valueOf(rdb, "c")) shouldBe (Some("other"), Some("last"), None)
    }

    "a write after a range delete over its key survives" in tempDb { rdb =>
      rdb.readWrite { rw =>
        rw.put(bytes("k1"), bytes("before"))
        rw.deleteRange(bytes("k0"), bytes("k9"))
        rw.put(bytes("k2"), bytes("after"))
      }

      (valueOf(rdb, "k1"), valueOf(rdb, "k2")) shouldBe (None, Some("after"))
    }
  }
}
