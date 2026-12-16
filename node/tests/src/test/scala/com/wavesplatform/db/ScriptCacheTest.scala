package com.wavesplatform.db

import com.typesafe.config.ConfigFactory
import com.wavesplatform.WithNewDBForEachTest
import com.wavesplatform.account.KeyPair
import com.wavesplatform.block.Block
import com.wavesplatform.common.utils.EitherExt2.*
import com.wavesplatform.database.StateCache
import com.wavesplatform.lagonaki.mocks.TestBlock
import com.wavesplatform.lang.script.Script
import com.wavesplatform.lang.v1.estimator.v2.ScriptEstimatorV2
import com.wavesplatform.settings.{TestFunctionalitySettings, WavesSettings, loadConfig}
import com.wavesplatform.state.*
import com.wavesplatform.state.utils.TestRocksDB
import com.wavesplatform.test.FreeSpec
import com.wavesplatform.transaction.smart.script.ScriptCompiler
import com.wavesplatform.transaction.{GenesisTransaction, Transaction, TxHelpers}
import com.wavesplatform.utils.Time
import org.scalacheck.Gen

class ScriptCacheTest extends FreeSpec with WithNewDBForEachTest {

  val CACHE_SIZE = 1
  val AMOUNT     = 10000000000L
  val FEE        = 5000000

  def mkScripts(num: Int): List[(Script, Long)] = {
    (0 until num).map { ind =>
      ScriptCompiler
        .compile(
          s"""
             |let ind = $ind
             |true
          """.stripMargin,
          ScriptEstimatorV2
        )
        .explicitGet()
    }.toList
  }

  def blockGen(scripts: List[(Script, Long)], t: Time): Gen[(Seq[KeyPair], Seq[Block])] = {
    val ts = t.correctedTime()
    Gen
      .listOfN(scripts.length, accountGen)
      .map { accounts =>
        for {
          account <- accounts
          i = accounts.indexOf(account)
        } yield (account, GenesisTransaction.create(account.toAddress, AMOUNT, ts + i).explicitGet())
      }
      .map { ag =>
        val (accounts, genesisTxs) = ag.unzip

        val setScriptTxs =
          (accounts zip scripts)
            .map { case (account, (script, _)) =>
              TxHelpers.setScript(account, script, FEE, timestamp = ts + accounts.length + accounts.indexOf(account) + 1)
            }

        val genesisBlock = TestBlock.create(genesisTxs).block

        val nextBlock =
          TestBlock
            .create(
              time = setScriptTxs.last.timestamp + 1,
              ref = genesisBlock.id(),
              txs = setScriptTxs
            )
            .block

        (accounts, genesisBlock +: nextBlock +: Nil)
      }
  }

  "ScriptCache" - {
    "does not cache missing account scripts" in {
      val writer = TestRocksDB.withFunctionalitySettings(db, TestFunctionalitySettings.Stub)
      try {
        val address = TxHelpers.signer(1).toAddress
        writer.accountScript(address) shouldBe None
        writer.accountScript(address) shouldBe None

        writer.cacheStats.toMap.apply(StateCache.AccountScript).missCount() shouldBe 2L
      } finally writer.close()
    }

    "updates and invalidates persisted scripts across replacement, removal and rollback" in {
      val scripts = mkScripts(2)
      withBlockchain(blockGen(scripts.take(1), _)) { case (accounts, bcu) =>
        val account = accounts.head
        val address = account.toAddress
        val writer  = bcu.rocksdb
        def stats   = writer.cacheStats.toMap.apply(StateCache.AccountScript)

        def append(txs: Transaction*): Block = {
          val prev  = bcu.lastBlockHeader.get
          val block = TestBlock.create(time = prev.header.timestamp + 2, ref = prev.id(), txs = txs).block
          bcu.processBlock(block, block.header.generationSignature, snapshot = None, generatorSet = Seq.empty).explicitGet()
          block
        }

        // The writer sees each script change only after the following block.
        val original    = bcu.lastBlockHeader.get
        val replacement = scripts.last._1
        val changed     = append(TxHelpers.setScript(account, replacement, FEE, timestamp = original.header.timestamp + 1))
        writer.accountScript(address).map(_.script) shouldBe Some(scripts.head._1)

        append(TxHelpers.removeScript(account, FEE, timestamp = changed.header.timestamp + 1))
        writer.accountScript(address).map(_.script) shouldBe Some(replacement)
        append()
        writer.hasAccountScript(address) shouldBe false
        val misses = stats.missCount()
        writer.accountScript(address) shouldBe None
        stats.missCount() shouldBe misses + 1

        bcu.removeAfter(changed.id()).explicitGet()
        writer.accountScript(address).map(_.script) shouldBe Some(replacement)
        val hits = stats.hitCount()
        writer.accountScript(address).map(_.script) shouldBe Some(replacement)
        stats.hitCount() shouldBe hits + 1
        bcu.removeAfter(original.id()).explicitGet()
        writer.accountScript(address).map(_.script) shouldBe Some(scripts.head._1)
      }
    }

    "return correct script after overflow" in {
      val scripts = mkScripts(CACHE_SIZE * 10)

      withBlockchain(blockGen(scripts, _)) { case (accounts, bc) =>
        val allScriptCorrect = (accounts zip scripts)
          .map { case (account, (script, _)) =>
            val address = account.toAddress

            val scriptFromCache =
              bc.accountScript(address)
                .map(_.script)
                .toRight(s"No script for acc: $account")
                .explicitGet()

            scriptFromCache == script && bc.hasAccountScript(address)
          }
          .forall(identity)

        allScriptCorrect shouldBe true
      }
    }

    "Return correct script after rollback" in {
      val scripts              = mkScripts(1)
      val (script, complexity) = scripts.head

      withBlockchain(blockGen(scripts, _)) { case (accounts, bcu) =>
        val account = accounts.head
        bcu.accountScript(account.toAddress) shouldEqual Some(AccountScriptInfo(account.publicKey, script, complexity))

        val lastBlockHeader = bcu.lastBlockHeader.get

        val newScriptTx = TxHelpers.removeScript(account, FEE, timestamp = lastBlockHeader.header.timestamp + 1)

        val blockWithEmptyScriptTx = TestBlock
          .create(
            time = lastBlockHeader.header.timestamp + 2,
            ref = lastBlockHeader.id(),
            txs = Seq(newScriptTx)
          )
          .block

        bcu
          .processBlock(blockWithEmptyScriptTx, blockWithEmptyScriptTx.header.generationSignature, snapshot = None, generatorSet = Seq.empty)
          .explicitGet()

        bcu.accountScript(account.toAddress) shouldEqual None
        bcu.removeAfter(lastBlockHeader.id())
        bcu.accountScript(account.toAddress).map(_.script) shouldEqual Some(script)
      }
    }

  }

  def withBlockchain(gen: Time => Gen[(Seq[KeyPair], Seq[Block])])(f: (Seq[KeyPair], BlockchainUpdaterImpl) => Unit): Unit = {
    val settings0 = WavesSettings.fromRootConfig(loadConfig(ConfigFactory.load()))
    val settings  = settings0.copy(featuresSettings = settings0.featuresSettings.copy(autoShutdownOnUnsupportedFeature = false))
    val defaultWriter = TestRocksDB.withFunctionalitySettings(
      db,
      TestFunctionalitySettings.Stub
    )
    val bcu =
      new BlockchainUpdaterImpl(defaultWriter, settings, ntpTime, ignoreBlockchainUpdateTriggers, (_, _) => Map.empty)
    try {
      val (accounts, blocks) = gen(ntpTime).sample.get

      blocks.foreach { block =>
        bcu.processBlock(block, block.header.generationSignature, snapshot = None, generatorSet = Seq.empty) should beRight
      }

      f(accounts, bcu)
    } finally {
      bcu.shutdown()
      defaultWriter.close()
    }
  }
}
