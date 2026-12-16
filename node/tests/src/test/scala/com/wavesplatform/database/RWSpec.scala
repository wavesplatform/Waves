package com.wavesplatform.database

import com.wavesplatform.db.WithState
import com.wavesplatform.state.Height
import com.wavesplatform.test.FreeSpec
import com.wavesplatform.utils.*
import monix.execution.schedulers.TestScheduler
import monix.reactive.Observable
import org.rocksdb.RocksIterator

import scala.collection.mutable.ArrayBuffer

class RWSpec extends FreeSpec with WithState {
  private def bytes(s: String): Array[Byte] = s.utf8Bytes

  private def valueOf(rdb: RDB, key: String): Option[String] = Option(rdb.db.get(bytes(key))).map(new String(_, "UTF-8"))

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
      Vector(Keys.finalizedHeight, Keys.finalizedHeightAt(Height(4), rdb.byHeightHandle), Keys.finalizedHeightAt(Height(5), rdb.byHeightHandle))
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
      .readOnlyObservable(rdb.apiHandle)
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
