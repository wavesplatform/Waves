package com.wavesplatform.state.diffs.ci

import com.wavesplatform.account.Address
import com.wavesplatform.db.WithDomain
import com.wavesplatform.db.WithState.AddrWithBalance
import com.wavesplatform.features.BlockchainFeatures
import com.wavesplatform.history.Domain
import com.wavesplatform.lang.directives.values.{V9, V10}
import com.wavesplatform.lang.v1.compiler.Terms.{CONST_LONG, CONST_STRING}
import com.wavesplatform.lang.v1.compiler.TestCompiler
import com.wavesplatform.common.utils.EitherExt2.*
import com.wavesplatform.test.*
import com.wavesplatform.test.DomainPresets.WavesSettingsOps
import com.wavesplatform.transaction.TxHelpers.*

class GenerationPeriodFunctionsTest extends FreeSpec with WithDomain {
  private def probeSource(version: Int) =
    s"""
       |{-# STDLIB_VERSION $version #-}
       |{-# CONTENT_TYPE DAPP #-}
       |{-# SCRIPT_TYPE ACCOUNT #-}
       |@Callable(i)
       |func probe(h: Int, generator: String, at: Int) = {
       |  let period    = generationPeriod(h)
       |  let committed = BooleanEntry("committed", isCommittedGenerator(addressFromStringValue(generator), at))
       |  if (isDefined(period)) then {
       |    let (start, end) = period.value()
       |    [BooleanEntry("defined", true), IntegerEntry("start", start), IntegerEntry("end", end), committed]
       |  } else [BooleanEntry("defined", false), DeleteEntry("start"), DeleteEntry("end"), committed]
       |}
       |""".stripMargin

  private val settings = DomainPresets.settingsForRide(V10).configure(_.copy(generationPeriodLength = 8))

  extension (d: Domain) {
    private def probe(h: Long, generator: Address, at: Long): Map[String, Any] = {
      d.appendAndAssertSucceed(
        invoke(
          secondAddress,
          Some("probe"),
          Seq(CONST_LONG(h), CONST_STRING(generator.toString).explicitGet(), CONST_LONG(at)),
          timestamp = d.lastBlock.header.timestamp
        )
      )
      Seq("defined", "start", "end", "committed").flatMap(key => d.blockchain.accountData(secondAddress, key).map(key -> _.value)).toMap
    }

    private def setProbe(): Unit =
      d.appendAndAssertSucceed(
        setScript(secondSigner, TestCompiler(V10).compileContract(probeSource(10)), fee = 0.05.waves, timestamp = d.lastBlock.header.timestamp)
      )
  }

  private val balances = AddrWithBalance.enoughBalances(defaultSigner, secondSigner)

  "generationPeriod" - {
    "returns the first and last height of the period containing the height" in withDomain(settings, balances) { d =>
      d.setProbe()
      val period = d.nextBlockPeriod
      d.probe(d.blockchain.height.toLong, defaultAddress, 0L) should contain allOf (
        "defined" -> true,
        "start"   -> period.start.toInt.toLong,
        "end"     -> period.end.toInt.toLong
      )
    }

    "returns unit below the deterministic finality activation height and for heights beyond Int" in withDomain(
      settings.setFeaturesHeight(BlockchainFeatures.DeterministicFinality -> 3),
      balances
    ) { d =>
      d.appendBlock()
      d.appendBlock()
      d.setProbe()
      d.probe(2L, defaultAddress, 0L)("defined") shouldBe false
      d.probe(Long.MaxValue, defaultAddress, 0L)("defined") shouldBe false
      d.probe(-1L, defaultAddress, 0L)("defined") shouldBe false
    }
  }

  "isCommittedGenerator" - {
    "is true for any height of a current or next period the generator committed to" in withDomain(settings, balances) { d =>
      d.setProbe()
      val current = d.nextBlockPeriod
      val next    = current.next
      d.appendBlock(commitToGeneration(next.start, defaultSigner, timestamp = d.lastBlock.header.timestamp))
      def committed(generator: Address, at: Long) = d.probe(1L, generator, at)("committed")

      committed(defaultAddress, next.start.toInt.toLong) shouldBe true
      committed(defaultAddress, next.end.toInt.toLong) shouldBe true
      committed(secondAddress, next.start.toInt.toLong) shouldBe false
      // Committed for the next period only, and nothing is known about the one after it.
      committed(defaultAddress, d.blockchain.height.toLong) shouldBe false
      committed(defaultAddress, next.end.toInt.toLong + 1) shouldBe false
      committed(defaultAddress, -1L) shouldBe false
      committed(defaultAddress, Long.MaxValue) shouldBe false

      while (d.blockchain.height < next.start.toInt) d.appendBlock()
      committed(defaultAddress, d.blockchain.height.toLong) shouldBe true

      // Once the committed period is two periods back, it is neither current nor next.
      while (d.blockchain.height < next.next.next.start.toInt) d.appendBlock()
      committed(defaultAddress, next.start.toInt.toLong) shouldBe false
    }
  }

  "Ride V9 has neither function" in {
    TestCompiler(V9).compile(probeSource(9)) should produce("generationPeriod")
  }
}
