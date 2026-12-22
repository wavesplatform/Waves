package com.wavesplatform.state.rollback

import com.wavesplatform.db.WithDomain
import com.wavesplatform.api.common.AddressTransactions
import com.wavesplatform.test.FlatSpec
import com.wavesplatform.transaction.Asset.Waves
import com.wavesplatform.transaction.{EthTxGenerator, TxHelpers}
import com.wavesplatform.utils.EthHelpers

class EthereumTransactionRollbackSpec extends FlatSpec with WithDomain with EthHelpers {
  "Ethereum transfer" should "rollback" in withDomain(DomainPresets.RideV6) { d =>
    val transaction = EthTxGenerator.generateEthTransfer(TxHelpers.defaultEthSigner, TxHelpers.secondAddress, 1, Waves)

    withClue("genesis") {
      d.helpers.creditWavesToDefaultSigner(1 + 100000)
      d.balance(TxHelpers.defaultEthAddress) shouldBe (1 + 100000)
      d.balance(TxHelpers.secondAddress) shouldBe 0
    }

    val (initHeight, initStateSnapshot) = d.makeStateSolid()
    withClue("after transaction") {
      d.appendBlock(transaction)
      d.balance(TxHelpers.defaultEthAddress) shouldBe 0
      d.balance(TxHelpers.secondAddress) shouldBe 1
    }

    withClue("after rollback") {
      d.rollbackTo(initHeight)
      d.balance(TxHelpers.defaultEthAddress) shouldBe (1 + 100000)
      d.balance(TxHelpers.secondAddress) shouldBe 0
      d.solidStateSnapshot() shouldBe initStateSnapshot
      d.liquidState shouldBe None
    }
  }

  "Persisted Ethereum invoke" should "keep its complexity and leave no state changes for a replacement transfer" in withDomain(DomainPresets.RideV6) {
    d =>
      d.helpers.creditWavesToDefaultSigner()
      d.helpers.setScript(
        TxHelpers.defaultSigner,
        TxHelpers.scriptV5("""@Callable(i)
                             |func foo() = [IntegerEntry("answer", 42)]
                             |""".stripMargin)
      )
      val target = d.blockchain.height
      val invoke = EthTxGenerator.generateEthInvoke(TxHelpers.defaultEthSigner, TxHelpers.defaultAddress, "foo", Nil, Nil)
      d.appendBlock(invoke)
      val liquid = d.blockchain.transactionMeta(invoke.id()).get
      liquid.spentComplexity should be > 0L
      d.appendBlock()
      d.blockchain.transactionMeta(invoke.id()) shouldBe Some(liquid)
      AddressTransactions.loadInvokeScriptResult(d.rdb, invoke.id()).isDefined shouldBe true

      d.rollbackTo(target)
      val transfer = EthTxGenerator.generateEthTransfer(TxHelpers.defaultEthSigner, TxHelpers.secondAddress, 1, Waves)
      d.appendBlock(transfer)
      d.appendBlock()
      d.blockchain.transactionInfo(invoke.id()) shouldBe None
      d.blockchain.transactionInfo(transfer.id()).isDefined shouldBe true
      AddressTransactions.loadInvokeScriptResult(d.rdb, transfer.id()) shouldBe None
  }

  "Waves invoke" should "rollback" in withDomain(DomainPresets.RideV6) { d =>
    d.helpers.creditWavesToDefaultSigner()
    d.helpers.creditWavesFromDefaultSigner(TxHelpers.secondAddress)

    val asset = d.helpers.issueAsset()
    val script = TxHelpers.scriptV5(s"""
                                       | @Callable(i)
                                       | func foo() = {
                                       |   [
                                       |     IntegerEntry("key", 1),
                                       |     BooleanEntry("key", true),
                                       |     StringEntry("key", "str"),
                                       |     BinaryEntry("key", base58''),
                                       |     DeleteEntry("key"),
                                       |     ScriptTransfer(Address(base58'${TxHelpers.secondAddress}'), 1, unit),
                                       |     ScriptTransfer(Address(base58'${TxHelpers.secondAddress}'), 1, base58'$asset'),
                                       |     Issue("name", "description", 1000, 4, true, unit, 0),
                                       |     Reissue(base58'$asset', 1, false),
                                       |     Burn(base58'$asset', 1),
                                       |     SponsorFee(base58'$asset', 1)
                                       |   ]
                                       | }
                                       |""".stripMargin)
    d.helpers.setScript(TxHelpers.defaultSigner, script)

    val (initHeight, initStateSnapshot) = d.makeStateSolid()
    val invoke                          = TxHelpers.invoke(TxHelpers.defaultAddress, Some("foo"), fee = 1_0050_0000)
    d.appendBlock(invoke)

    d.rollbackTo(initHeight)
    d.solidStateSnapshot() shouldBe initStateSnapshot
    d.liquidState shouldBe None
  }
}
