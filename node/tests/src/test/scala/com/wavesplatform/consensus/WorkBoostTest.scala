package com.wavesplatform.consensus

import com.wavesplatform.account.{Address, KeyPair}
import com.wavesplatform.block.Block
import com.wavesplatform.common.state.ByteStr
import com.wavesplatform.crypto.DigestLength
import com.wavesplatform.common.utils.EitherExt2.explicitGet
import com.wavesplatform.db.WithDomain
import com.wavesplatform.db.WithState.AddrWithBalance
import com.wavesplatform.features.BlockchainFeatures
import com.wavesplatform.history.Domain
import com.wavesplatform.history.Domain.BlockchainUpdaterExt
import com.wavesplatform.state.{GenerationPeriod, Height, IntegerDataEntry}
import com.wavesplatform.test.*
import com.wavesplatform.test.DomainPresets.{DeterministicFinality, WavesSettingsOps}
import com.wavesplatform.transaction.TxHelpers.*

class WorkBoostTest extends FreeSpec with WithDomain {
  "WorkBoost" - {
    "adds up to MaxBoost multiples of the balance in proportion to the generator's share of the work" in {
      WorkBoost(1000L, work = 60L, totalWork = 60L) shouldBe 3000L
      WorkBoost(1000L, work = 1L, totalWork = 4L) shouldBe 1500L
    }

    "floors the boost" in {
      WorkBoost(10L, work = 1L, totalWork = 3L) shouldBe 16L
    }

    "leaves the balance unchanged without work, total work or balance" in {
      WorkBoost(1000L, work = 0L, totalWork = 10L) shouldBe 1000L
      WorkBoost(1000L, work = 10L, totalWork = 0L) shouldBe 1000L
      WorkBoost(0L, work = 10L, totalWork = 10L) shouldBe 0L
    }

    "caps the boost at MaxBoost when a generator's work exceeds the total" in {
      WorkBoost(1000L, work = 100L, totalWork = 10L) shouldBe 3000L
    }

    "rejects a boost that overflows a Long" in {
      an[IllegalArgumentException] should be thrownBy WorkBoost(Long.MaxValue, work = 1L, totalWork = 1L)
    }
  }

  // Any account can stand in for the registry: consensus only reads its integer work entries.
  private val registry = signer(20)
  private val impostor = signer(21)

  private def settings(registryAddress: Option[Address] = Some(registry.toAddress)) =
    DeterministicFinality
      .addFeatures(BlockchainFeatures.FinalityImprovements)
      .configure(_.copy(generationPeriodLength = 32, hearthRegistryAddress = registryAddress.map(_.toString)))

  extension (d: Domain) {
    private def advanceTo(height: Int): Unit = while (d.blockchain.height < height) d.appendBlock()

    private def workTx(writer: KeyPair, period: GenerationPeriod, work: (KeyPair, Long)*) = {
      val entries = work.map { case (generator, amount) => IntegerDataEntry(WorkBoost.workKey(period.start, generator.toAddress), amount) }
      data(writer, entries :+ IntegerDataEntry(WorkBoost.totalWorkKey(period.start), work.map(_._2).sum), timestamp = d.lastBlock.header.timestamp)
    }

    private def recordWork(writer: KeyPair, period: GenerationPeriod, work: (KeyPair, Long)*): Unit =
      d.appendBlock(workTx(writer, period, work*))

    private def unboosted(generator: KeyPair): Long = d.blockchain.effectiveBalance(generator.toAddress, 1000)
  }

  "Work boost in consensus" - {
    val first  = signer(22)
    val second = signer(23)
    val balances = Seq(
      AddrWithBalance(registry.toAddress, 10.waves),
      AddrWithBalance(impostor.toAddress, 10.waves),
      AddrWithBalance(first.toAddress, 1000.waves),
      AddrWithBalance(second.toAddress, 2000.waves)
    )

    "ignores recorded work when only feature 25 is active" in {
      withDomain(settings().setFeaturesHeight(BlockchainFeatures.FinalityImprovements -> 100), balances) { d =>
        val period = d.nextBlockPeriod
        d.recordWork(registry, period, first -> 1L)
        d.advanceTo(period.end.toInt)
        d.blockchain.generatingBalance(first.toAddress) shouldBe d.unboosted(first)
      }
    }

    "splits the boost by each generator's share and reads only the registry's entries" in withDomain(settings(), balances) { d =>
      val period     = d.nextBlockPeriod
      d.recordWork(impostor, period, first -> 3L, second -> 3L)
      val beforeWork = d.lastBlockId
      d.recordWork(registry, period, first -> 1L, second -> 3L)

      d.blockchain.generatingBalance(first.toAddress) shouldBe d.unboosted(first)
      d.advanceTo(period.end.toInt)
      d.blockchain.generatingBalance(first.toAddress) shouldBe d.unboosted(first) * 3 / 2
      d.blockchain.generatingBalance(second.toAddress) shouldBe d.unboosted(second) * 5 / 2
      d.blockchain.generatingBalance(impostor.toAddress) shouldBe d.unboosted(impostor)

      // A balance read at an earlier block uses the work period of the block that followed it.
      d.blockchain.generatingBalance(first.toAddress, Some(beforeWork)) shouldBe
        d.blockchain.effectiveBalance(first.toAddress, 1000, Some(beforeWork))

      d.rollbackTo(beforeWork)
      d.advanceTo(period.end.toInt)
      d.blockchain.generatingBalance(first.toAddress) shouldBe d.unboosted(first)
    }

    "boosts both the challenging and the challenged miner of a challenging block" in withDomain(
      settings().configure(_.copy(lightNodeBlockFieldsAbsenceInterval = 0)),
      balances :+ AddrWithBalance(defaultSigner.toAddress)
    ) { d =>
      val zero = d.nextBlockPeriod
      d.recordWork(registry, zero, first -> 1L, second -> 3L)
      d.advanceTo(zero.end.toInt)

      val challenged  = d.createBlock(generator = second, stateHash = Some(Some(ByteStr.fill(DigestLength)(1))))
      val reference   = challenged.header.reference
      val expected    = d.unboosted(first) * 3 / 2 + d.unboosted(second) * 5 / 2
      val challenging = d.createChallengingBlock(first, challenged, timestamp = Some(d.nextBlockTime(first)))
      d.appendBlockE(challenging) shouldBe a[Right[?, ?]]
      d.blockchain.lastBlockHeader.value.header.challengedHeader shouldBe defined
      d.blockchain.generatingBalance(first.toAddress, Some(reference)) shouldBe expected
    }

    "lets a committed generator below the minimum balance mine only with the boost" in {
      val generator = signer(24)
      // The work lands in a microblock of the zero period's last block; `includeWork` picks the reference past or before it.
      def run(withWork: Boolean, includeWork: Boolean = true) = withDomain(
        settings(),
        balances :+ AddrWithBalance(defaultSigner.toAddress) :+ AddrWithBalance(generator.toAddress, 15000.waves)
      ) { d =>
        val zero = d.nextBlockPeriod
        d.commitForNextPeriod(defaultSigner, generator)
        d.appendBlock(transfer(generator, defaultSigner.toAddress, 10000.waves, timestamp = d.lastBlock.header.timestamp))
        d.advanceTo(zero.end.toInt - 1)
        d.appendKeyBlock()
        val beforeWork = d.lastBlockId
        val reference  = if (withWork) Some(d.appendMicroBlock(d.workTx(registry, zero, generator -> 1L))) else None

        val minimum = GeneratingBalanceProvider.minMiningBalance(d.blockchain, Height(d.blockchain.height))
        d.unboosted(generator) should be < minimum
        val ref = reference.filter(_ => includeWork).getOrElse(beforeWork)
        d.blockchain.processBlock(d.createBlock(ref = Some(ref), generator = generator, version = Block.NgBlockVersion))
      }

      run(withWork = false) should produce("is not allowed to generate a block")
      run(withWork = true).explicitGet()
      // A node already holding the later microblock must not count work the block's reference excludes.
      run(withWork = true, includeWork = false) should produce("is not allowed to generate a block")
    }
  }
}
