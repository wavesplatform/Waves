package com.wavesplatform.transaction

import com.wavesplatform.block.Block
import com.wavesplatform.common.utils.EitherExt2.*
import com.wavesplatform.db.WithDomain
import com.wavesplatform.features.BlockchainFeatureStatus
import com.wavesplatform.features.BlockchainFeatures.{DeterministicFinality, FinalityImprovements}
import com.wavesplatform.history
import com.wavesplatform.history.Domain.BlockchainUpdaterExt
import com.wavesplatform.state.*
import com.wavesplatform.test.DomainPresets.{RideV6, WavesSettingsOps}
import com.wavesplatform.test.{FreeSpec, HasSecurityManager}
import com.wavesplatform.utils.UnsupportedFeature
import org.scalactic.source.Position

import java.util.concurrent.TimeUnit
import scala.util.Try

class BlockchainUpdaterTest extends FreeSpec with HistoryTest with WithDomain with HasSecurityManager {

  private val ApprovalPeriod      = 100
  private val BlocksForActivation = (ApprovalPeriod * 0.9).toInt

  private val WavesSettings = history.DefaultWavesSettings.copy(
    blockchainSettings = history.DefaultWavesSettings.blockchainSettings.copy(
      functionalitySettings = history.DefaultWavesSettings.blockchainSettings.functionalitySettings
        .copy(featureCheckBlocksPeriod = ApprovalPeriod, blocksForFeatureActivation = BlocksForActivation, preActivatedFeatures = Map.empty)
    ),
    featuresSettings = history.DefaultWavesSettings.featuresSettings.copy(autoShutdownOnUnsupportedFeature = true)
  )

  private val WavesSettingsWithDoubling = WavesSettings.copy(
    blockchainSettings = WavesSettings.blockchainSettings.copy(
      functionalitySettings =
        WavesSettings.blockchainSettings.functionalitySettings.copy(preActivatedFeatures = Map.empty, doubleFeaturesPeriodsAfterHeight = 300)
    )
  )

  private def fm(elems: (Int, Int)*): Map[Short, Height] = elems.map { case (id, h) => id.toShort -> Height(h)}.toMap
  
  def appendBlock(block: Block, blockchainUpdater: BlockchainUpdater & Blockchain): Unit = {
    blockchainUpdater.processBlock(block)
  }

  "features approved and accepted as height grows" in withDomain(WavesSettings) { domain =>
    val b = domain.blockchainUpdater

    b.processBlock(genesisBlock)

    b.featureStatus(1, 1) shouldBe BlockchainFeatureStatus.Undefined
    b.featureStatus(2, 1) shouldBe BlockchainFeatureStatus.Undefined
    b.featureStatus(3, 1) shouldBe BlockchainFeatureStatus.Undefined

    (1 until ApprovalPeriod).foreach { _ =>
      b.processBlock(getNextTestBlockWithVotes(b, Seq(1)))
    }

    b.height shouldBe ApprovalPeriod
    b.featureStatus(1, ApprovalPeriod) shouldBe BlockchainFeatureStatus.Approved
    b.featureStatus(2, ApprovalPeriod) shouldBe BlockchainFeatureStatus.Undefined
    b.featureStatus(3, ApprovalPeriod) shouldBe BlockchainFeatureStatus.Undefined

    (1 to ApprovalPeriod).foreach { _ =>
      b.processBlock(getNextTestBlockWithVotes(b, Seq(2)))
    }

    b.height shouldBe 2 * ApprovalPeriod
    b.featureStatus(1, 2 * ApprovalPeriod) shouldBe BlockchainFeatureStatus.Activated
    b.featureStatus(2, 2 * ApprovalPeriod) shouldBe BlockchainFeatureStatus.Approved
    b.featureStatus(3, 2 * ApprovalPeriod) shouldBe BlockchainFeatureStatus.Undefined

    (1 to ApprovalPeriod).foreach { _ =>
      b.processBlock(getNextTestBlock(b))
    }

    b.height shouldBe 3 * ApprovalPeriod
    b.featureStatus(1, 3 * ApprovalPeriod) shouldBe BlockchainFeatureStatus.Activated
    b.featureStatus(2, 3 * ApprovalPeriod) shouldBe BlockchainFeatureStatus.Activated
    b.featureStatus(3, 3 * ApprovalPeriod) shouldBe BlockchainFeatureStatus.Undefined
  }

  "voting for feature 27 schedules finality until the approval is rolled back" in {
    withDomain(WavesSettings.configure(_.copy(featureCheckBlocksPeriod = 3, blocksForFeatureActivation = 2))) { d =>
      val b = d.blockchainUpdater
      d.appendBlock(genesisBlock)
      (1 to 2).foreach(_ => d.appendBlock(getNextTestBlockWithVotes(b, Seq(FinalityImprovements.id))))

      b.featureActivationHeight(DeterministicFinality) shouldBe Some(Height(6))
      d.appendBlock(getNextTestBlock(b))
      b.featureActivationHeight(DeterministicFinality) shouldBe Some(Height(6))
      b.supportsFinalizationVoting(5) shouldBe false
      b.supportsFinalizationVoting(6) shouldBe true

      b.removeAfter(genesisBlock.id()).explicitGet()
      b.featureActivationHeight(DeterministicFinality) shouldBe None
    }
  }

  "a vote can activate finality before a scheduled feature 27" in {
    val settings = WavesSettings
      .configure(_.copy(featureCheckBlocksPeriod = 3, blocksForFeatureActivation = 2))
      .setFeaturesHeight(FinalityImprovements -> 9)
    withDomain(settings) { d =>
      val b = d.blockchainUpdater
      d.appendBlock(genesisBlock)
      (1 to 2).foreach(_ => d.appendBlock(getNextTestBlockWithVotes(b, Seq(DeterministicFinality.id))))

      b.featureActivationHeight(DeterministicFinality) shouldBe Some(Height(6))
      d.appendBlock(getNextTestBlock(b))
      b.featureActivationHeight(DeterministicFinality) shouldBe Some(Height(6))
    }
  }

  "feature 27 lowers the vote threshold to two thirds of the window at its activation height" in {
    val settings = WavesSettings.configure(_.copy(featureCheckBlocksPeriod = 5, blocksForFeatureActivation = 4))
    withDomain(settings) { d =>
      val b = d.blockchainUpdater
      d.appendBlock(genesisBlock)
      (1 to 3).foreach(_ => d.appendBlock(getNextTestBlockWithVotes(b, Seq(1, FinalityImprovements.id))))
      d.appendBlock(getNextTestBlockWithVotes(b, Seq(FinalityImprovements.id)))
      b.featureActivationHeight(FinalityImprovements) shouldBe Some(Height(10))
      b.featureApprovalHeight(1) shouldBe None

      (1 to 2).foreach(_ => d.appendBlock(getNextTestBlockWithVotes(b, Seq(1, 2))))
      (1 to 2).foreach(_ => d.appendBlock(getNextTestBlock(b)))
      d.appendBlock(getNextTestBlockWithVotes(b, Seq(1)))
      b.featureApprovalHeight(1) shouldBe Some(Height(10))
      b.featureApprovalHeight(2) shouldBe None

      d.appendBlock(getNextTestBlock(b))
      b.featureActivationHeight(1.toShort) shouldBe Some(Height(15))
      b.featureApprovalHeight(2) shouldBe None
    }
  }

  "feature 27 uses the doubled interval before rounding the threshold down" in {
    val settings = WavesSettings
      .configure(_.copy(featureCheckBlocksPeriod = 4, blocksForFeatureActivation = 4, doubleFeaturesPeriodsAfterHeight = 8))
      .setFeaturesHeight(FinalityImprovements -> 5)
    withDomain(settings) { d =>
      d.blockchain.blocksForFeatureActivation(4) shouldBe 4
      d.blockchain.blocksForFeatureActivation(5) shouldBe 2
      d.blockchain.blocksForFeatureActivation(9) shouldBe 5
    }
  }

  "feature 27 keeps the threshold between one vote and the configured minimum" in {
    for ((window, votes) <- Seq((1, 1), (100, 40))) {
      val settings = WavesSettings
        .configure(_.copy(featureCheckBlocksPeriod = window, blocksForFeatureActivation = votes))
        .setFeaturesHeight(FinalityImprovements -> 0)
      withDomain(settings) { d =>
        d.blockchain.blocksForFeatureActivation(window) shouldBe votes
      }
    }
  }

  "feature 27 counts a single deciding vote in the last block of a two-block window" in {
    val settings = WavesSettings.withActivationPeriod(2).setFeaturesHeight(FinalityImprovements -> 0)
    withDomain(settings) { d =>
      d.appendBlock(genesisBlock)
      d.appendBlock(getNextTestBlockWithVotes(d.blockchain, Seq(1)))
      d.blockchain.featureApprovalHeight(1) shouldBe Some(Height(2))
      d.appendBlock(getNextTestBlock(d.blockchain))
      d.blockchain.featureActivationHeight(1.toShort) shouldBe Some(Height(4))
    }
  }

  "features rollback with block rollback" in withDomain(WavesSettings) { domain =>
    val b = domain.blockchainUpdater
    b.processBlock(genesisBlock)

    b.featureStatus(1, 1) shouldBe BlockchainFeatureStatus.Undefined
    b.featureStatus(2, 1) shouldBe BlockchainFeatureStatus.Undefined

    (1 until ApprovalPeriod).foreach { _ =>
      b.processBlock(getNextTestBlockWithVotes(b, Seq(1))) should beRight
    }

    b.height shouldBe ApprovalPeriod
    b.featureStatus(1, ApprovalPeriod) shouldBe BlockchainFeatureStatus.Approved
    b.featureStatus(2, ApprovalPeriod) shouldBe BlockchainFeatureStatus.Undefined

    b.removeAfter(b.blockHeader(ApprovalPeriod - 1).get.id()).explicitGet()

    b.height shouldBe ApprovalPeriod - 1
    b.featureStatus(1, ApprovalPeriod - 1) shouldBe BlockchainFeatureStatus.Undefined
    b.featureStatus(2, ApprovalPeriod - 1) shouldBe BlockchainFeatureStatus.Undefined

    (1 to ApprovalPeriod + 1).foreach { _ =>
      b.processBlock(getNextTestBlockWithVotes(b, Seq(2))) should beRight
    }

    b.height shouldBe 2 * ApprovalPeriod
    b.featureStatus(1, 2 * ApprovalPeriod) shouldBe BlockchainFeatureStatus.Activated
    b.featureStatus(2, 2 * ApprovalPeriod) shouldBe BlockchainFeatureStatus.Approved

    b.removeAfter(b.blockHeader(b.height - 1).get.id()).explicitGet()

    b.height shouldBe 2 * ApprovalPeriod - 1
    b.featureStatus(1, 2 * ApprovalPeriod - 1) shouldBe BlockchainFeatureStatus.Approved
    b.featureStatus(2, 2 * ApprovalPeriod - 1) shouldBe BlockchainFeatureStatus.Undefined

    b.processBlock(getNextTestBlockWithVotes(b, Seq.empty)) should beRight

    b.height shouldBe 2 * ApprovalPeriod
    b.featureStatus(1, 2 * ApprovalPeriod) shouldBe BlockchainFeatureStatus.Activated
    b.featureStatus(2, 2 * ApprovalPeriod) shouldBe BlockchainFeatureStatus.Approved

    b.removeAfter(b.blockHeader(b.height - 1).get.id()).explicitGet()

    b.height shouldBe 2 * ApprovalPeriod - 1
    b.featureStatus(1, 2 * ApprovalPeriod - 1) shouldBe BlockchainFeatureStatus.Approved
    b.featureStatus(2, 2 * ApprovalPeriod - 1) shouldBe BlockchainFeatureStatus.Undefined

    b.removeAfter(b.blockHeader(ApprovalPeriod - 1).get.id()).explicitGet()

    b.height shouldBe ApprovalPeriod - 1
    b.featureStatus(1, ApprovalPeriod - 1) shouldBe BlockchainFeatureStatus.Undefined
    b.featureStatus(2, ApprovalPeriod - 1) shouldBe BlockchainFeatureStatus.Undefined
  }

  "multiple features activation: one after another" - {
    def appendBlocks(b: CompleteBlockchainUpdater, blocks: Int, votes: Short*): Unit = (1 to blocks).foreach { _ =>
      b.processBlock(getNextTestBlockWithVotes(b, votes)) should beRight
    }

    def check(
        b: CompleteBlockchainUpdater,
        height: Int,
        approvedFeatures: Map[Short, Height] = Map.empty,
        activatedFeatures: Map[Short, Height] = Map.empty
    )(implicit pos: Position): Unit = {
      b.height shouldBe height
      withClue("approved:") {
        b.approvedFeatures shouldBe approvedFeatures
      }
      withClue("activated:") {
        b.activatedFeatures shouldBe activatedFeatures
      }
    }

    "without votes for already activated feature" in withDomain(WavesSettings) { domain =>
      val b = domain.blockchainUpdater
      b.processBlock(genesisBlock)

      check(b, 1)

      markup("Approving the first feature")
      appendBlocks(b, blocks = ApprovalPeriod - 1, votes = 1)
      check(
        b,
        ApprovalPeriod,
        approvedFeatures = fm(1 -> ApprovalPeriod),
        activatedFeatures = fm(1 -> ApprovalPeriod * 2)
      )

      markup("Approving the second feature without voting for first feature")
      appendBlocks(b, blocks = ApprovalPeriod, votes = 2)
      check(
        b,
        ApprovalPeriod * 2,
        approvedFeatures = fm(1 -> ApprovalPeriod, 2 -> ApprovalPeriod * 2),
        activatedFeatures = fm(1 -> ApprovalPeriod * 2, 2 -> ApprovalPeriod * 3)
      )

      markup("Activating the second feature")
      appendBlocks(b, blocks = ApprovalPeriod)
      check(
        b,
        ApprovalPeriod * 3,
        approvedFeatures = fm(1 -> ApprovalPeriod, 2 -> ApprovalPeriod * 2),
        activatedFeatures = fm(1 -> ApprovalPeriod * 2, 2 -> ApprovalPeriod * 3)
      )
    }

    "with votes for already activated feature" in withDomain(WavesSettings) { domain =>
      val b = domain.blockchainUpdater
      b.processBlock(genesisBlock)

      markup("Approving the first feature")
      appendBlocks(b, blocks = ApprovalPeriod - 1, votes = 1)

      markup("Approving the second feature, still voting for first feature")
      appendBlocks(b, blocks = ApprovalPeriod, votes = 1, 2)
      check(
        b,
        ApprovalPeriod * 2,
        approvedFeatures = fm(1 -> ApprovalPeriod, 2 -> ApprovalPeriod * 2),
        activatedFeatures = fm(1 -> ApprovalPeriod * 2, 2 -> ApprovalPeriod * 3)
      )

      markup("Activating the second feature")
      appendBlocks(b, blocks = ApprovalPeriod)
      check(
        b,
        ApprovalPeriod * 3,
        approvedFeatures = fm(1 -> ApprovalPeriod, 2 -> ApprovalPeriod * 2),
        activatedFeatures = fm(1 -> ApprovalPeriod * 2, 2 -> ApprovalPeriod * 3)
      )
    }

    "with multiple voting periods rollback" in withDomain(WavesSettings) { domain =>
      val b = domain.blockchainUpdater
      b.processBlock(genesisBlock)

      markup("Approving the first feature")
      appendBlocks(b, blocks = ApprovalPeriod - 1, votes = 1)

      markup("Approving the second feature")
      appendBlocks(b, blocks = ApprovalPeriod, votes = 2)

      markup("Approving the third feature")
      appendBlocks(b, blocks = ApprovalPeriod, votes = 3)

      markup("Approving the fourth feature")
      appendBlocks(b, blocks = ApprovalPeriod, votes = 4)
      check(
        b,
        ApprovalPeriod * 4,
        approvedFeatures = fm(
          1 -> ApprovalPeriod,
          2 -> ApprovalPeriod * 2,
          3 -> ApprovalPeriod * 3,
          4 -> ApprovalPeriod * 4
        ),
        activatedFeatures = fm(
          1 -> ApprovalPeriod * 2,
          2 -> ApprovalPeriod * 3,
          3 -> ApprovalPeriod * 4,
          4 -> ApprovalPeriod * 5 // Actually, it is not activated, because we haven't reach this height
        )
      )

      markup("Rollback")
      val rollbackHeight = ApprovalPeriod * 2 + 1
      b.removeAfter(b.blockHeader(rollbackHeight).get.id()).explicitGet()
      check(
        b,
        rollbackHeight,
        approvedFeatures = fm(1 -> ApprovalPeriod, 2 -> ApprovalPeriod * 2),
        activatedFeatures = fm(1 -> ApprovalPeriod * 2, 2 -> ApprovalPeriod * 3)
      )

      markup("Appending blocks without votes to reach the previous height")
      appendBlocks(b, blocks = ApprovalPeriod * 2 - 1)
      check(
        b,
        ApprovalPeriod * 4,
        approvedFeatures = fm(1 -> ApprovalPeriod, 2 -> ApprovalPeriod * 2),
        activatedFeatures = fm(1 -> ApprovalPeriod * 2, 2 -> ApprovalPeriod * 3)
      )
    }
  }

  "features activation after rollback and appending blocks" - {
    def appendAndRollback(b: CompleteBlockchainUpdater, rollbackToHeight: Int): Unit = {
      b.processBlock(genesisBlock)

      markup("Approving the feature")
      b.featureStatus(1, 1) shouldBe BlockchainFeatureStatus.Undefined
      (1 until ApprovalPeriod).foreach { _ =>
        b.processBlock(getNextTestBlockWithVotes(b, Seq(1))) should beRight
      }

      b.height shouldBe ApprovalPeriod
      b.featureStatus(1, ApprovalPeriod) shouldBe BlockchainFeatureStatus.Approved

      markup("Appending blocks without votes after approval")
      (1 to 2).foreach { _ =>
        b.processBlock(getNextTestBlock(b)) should beRight
      }

      markup("Rollback before approval height")
      b.removeAfter(b.blockHeader(rollbackToHeight).get.id()).explicitGet()
      b.featureStatus(1, rollbackToHeight) shouldBe BlockchainFeatureStatus.Undefined
    }

    "when not enough votes after rollback - should not approve and activate the feature" in withDomain(WavesSettings) { domain =>
      val b = domain.blockchainUpdater
      appendAndRollback(b, BlocksForActivation) // 1st blocks is genesis, BlocksForActivation - 1 votes

      markup("Appending blocks to reach ApprovalPeriod height")
      (b.height until ApprovalPeriod).foreach { _ =>
        b.processBlock(getNextTestBlock(b)) should beRight
      }

      b.height shouldBe ApprovalPeriod
      b.featureStatus(1, ApprovalPeriod) shouldBe BlockchainFeatureStatus.Undefined

      markup("Appending blocks to reach ApprovalPeriod * 2")
      (1 to ApprovalPeriod).foreach { _ =>
        b.processBlock(getNextTestBlock(b)) should beRight
      }

      val newHeight = ApprovalPeriod * 2
      b.height shouldBe newHeight
      b.featureStatus(1, newHeight) shouldBe BlockchainFeatureStatus.Undefined
    }

    "when enough votes after rollback - should approve and activate the feature" in withDomain(WavesSettings) { domain =>
      val b = domain.blockchainUpdater
      appendAndRollback(b, BlocksForActivation + 1) // 1st blocks is genesis, BlocksForActivation - 1 + 1 votes

      markup("Appending blocks to reach ApprovalPeriod height")
      (b.height until ApprovalPeriod).foreach { _ =>
        b.processBlock(getNextTestBlock(b)) should beRight
      }

      b.height shouldBe ApprovalPeriod
      b.featureStatus(1, ApprovalPeriod) shouldBe BlockchainFeatureStatus.Approved

      markup("Appending blocks to reach ApprovalPeriod * 2")
      (1 to ApprovalPeriod).foreach { _ =>
        b.processBlock(getNextTestBlock(b)) should beRight
      }

      val activationHeight = ApprovalPeriod * 2
      b.height shouldBe activationHeight
      b.featureStatus(1, activationHeight) shouldBe BlockchainFeatureStatus.Activated
    }
  }

  "feature activation height is not overridden with further periods" in withDomain(WavesSettings) { domain =>
    val b = domain.blockchainUpdater

    b.processBlock(genesisBlock)

    b.featureStatus(1, 1) shouldBe BlockchainFeatureStatus.Undefined

    b.featureActivationHeight(1.toShort) shouldBe None

    (1 until ApprovalPeriod).foreach { _ =>
      b.processBlock(getNextTestBlockWithVotes(b, Seq(1))) should beRight
    }

    b.featureActivationHeight(1.toShort) shouldBe Some(Height(ApprovalPeriod * 2))

    (1 to ApprovalPeriod).foreach { _ =>
      b.processBlock(getNextTestBlockWithVotes(b, Seq(1))) should beRight
    }

    b.featureActivationHeight(1.toShort) shouldBe Some(Height(ApprovalPeriod * 2))
  }

  "feature activated only by 90% of blocks" - {
    "negative with insufficient votes" in withDomain(WavesSettings) { domain =>
      val b = domain.blockchainUpdater
      b.processBlock(genesisBlock)

      (1 until BlocksForActivation).foreach { _ =>
        b.processBlock(getNextTestBlockWithVotes(b, Seq(1))) should beRight
      }

      (BlocksForActivation to ApprovalPeriod).foreach { _ =>
        b.processBlock(getNextTestBlock(b)) should beRight
      }

      b.featureStatus(1, ApprovalPeriod) shouldBe BlockchainFeatureStatus.Undefined

      (1 to ApprovalPeriod).foreach { _ =>
        b.processBlock(getNextTestBlock(b)) should beRight
      }

      b.featureStatus(1, ApprovalPeriod * 2) shouldBe BlockchainFeatureStatus.Undefined
    }

    "positive" in withDomain(WavesSettings) { domain =>
      val b = domain.blockchainUpdater
      b.processBlock(genesisBlock)

      (1 to ApprovalPeriod).foreach { i =>
        b.processBlock(getNextTestBlockWithVotes(b, if (i % 10 == 0) Seq() else Seq(1))) should beRight
      }
      b.featureStatus(1, ApprovalPeriod) shouldBe BlockchainFeatureStatus.Approved

      (1 to ApprovalPeriod).foreach { _ =>
        b.processBlock(getNextTestBlock(b)) should beRight
      }
      b.featureStatus(1, ApprovalPeriod * 2) shouldBe BlockchainFeatureStatus.Activated
    }
  }

  "features votes resets when voting window changes" in withDomain(WavesSettings) { domain =>
    val b = domain.blockchainUpdater

    b.processBlock(genesisBlock)

    b.featureVotes(Height(b.height)) shouldBe Map.empty

    b.featureStatus(1, b.height) shouldBe BlockchainFeatureStatus.Undefined

    (1 until ApprovalPeriod).foreach { i =>
      b.processBlock(getNextTestBlockWithVotes(b, Seq(1)))
      b.featureVotes(Height(b.height)) shouldBe Map(1.toShort -> i)
    }

    b.featureStatus(1, b.height) shouldBe BlockchainFeatureStatus.Approved

    b.processBlock(getNextTestBlockWithVotes(b, Seq(1)))
    b.featureVotes(Height(b.height)) shouldBe Map(1.toShort -> 1)

    b.featureStatus(1, b.height) shouldBe BlockchainFeatureStatus.Approved
  }

  "block processing should fail if unimplemented feature was activated on blockchain when autoShutdownOnUnsupportedFeature = yes and exit with code 38" in withDomain(
    WavesSettings
  ) { domain =>
    val b = domain.blockchainUpdater
    withSecurityManager(UnsupportedFeature) { signal =>
      b.processBlock(genesisBlock)

      (1 to ApprovalPeriod * 2 - 2).foreach { _ =>
        b.processBlock(getNextTestBlockWithVotes(b, Seq(-1))) should beRight
      }

      Try(b.processBlock(getNextTestBlockWithVotes(b, Seq(-1)))).recover[Any] { case _: SecurityException => // NOP
      }

      signal.tryAcquire(10, TimeUnit.SECONDS)
    }
  }

  "sunny day test when known feature activated" in withDomain(WavesSettings) { domain =>
    val b = domain.blockchainUpdater
    b.processBlock(genesisBlock)

    (1 until ApprovalPeriod * 2 - 1).foreach { _ =>
      b.processBlock(getNextTestBlockWithVotes(b, Seq(1))) should beRight
    }

    b.featureStatus(1, b.height) should be(BlockchainFeatureStatus.Approved)
    b.processBlock(getNextTestBlockWithVotes(b, Seq(1))) should beRight
    b.featureStatus(1, b.height) should be(BlockchainFeatureStatus.Activated)
  }

  "empty blocks should not disable activation" in withDomain(WavesSettings) { domain =>
    val b = domain.blockchainUpdater

    b.processBlock(genesisBlock)
    // Start from 1 because of the genesis block
    (1 until ApprovalPeriod - 1).foreach { _ =>
      b.processBlock(getNextTestBlockWithVotes(b, Seq(1))) should beRight
    }

    b.featureStatus(1, b.height) should be(BlockchainFeatureStatus.Undefined)
    b.processBlock(getNextTestBlockWithVotes(b, Seq(1))) should beRight
    b.featureStatus(1, b.height) should be(BlockchainFeatureStatus.Approved)

    (0 until ApprovalPeriod - 1).foreach { _ =>
      b.processBlock(getNextTestBlock(b)) should beRight
    }

    b.featureStatus(1, b.height) should be(BlockchainFeatureStatus.Approved)
    b.processBlock(getNextTestBlock(b)) should beRight
    b.featureStatus(1, b.height) should be(BlockchainFeatureStatus.Activated)

    (0 until ApprovalPeriod * 2).foreach { _ =>
      b.processBlock(getNextTestBlock(b)) should beRight
    }

    (0 until ApprovalPeriod - 1).foreach { _ =>
      b.processBlock(getNextTestBlockWithVotes(b, Seq(2))) should beRight
    }
    b.featureStatus(2, b.height) should be(BlockchainFeatureStatus.Undefined)
    b.processBlock(getNextTestBlockWithVotes(b, Seq(2))) should beRight
    b.featureStatus(2, b.height) should be(BlockchainFeatureStatus.Approved)

    (0 until ApprovalPeriod - 1).foreach { _ =>
      b.processBlock(getNextTestBlock(b)) should beRight
    }
    b.featureStatus(2, b.height) should be(BlockchainFeatureStatus.Approved)
    b.processBlock(getNextTestBlock(b)) should beRight
    b.featureStatus(2, b.height) should be(BlockchainFeatureStatus.Activated)
  }

  "doubling of feature periods works in the middle of activation period" in withDomain(WavesSettingsWithDoubling) { domain =>
    val b = domain.blockchainUpdater

    b.processBlock(genesisBlock)
    // Start from 1 because of the genesis block
    (1 until ApprovalPeriod * 2 - 1).foreach { _ =>
      b.processBlock(getNextTestBlockWithVotes(b, Seq(1))) should beRight
    }

    b.featureStatus(1, b.height) should be(BlockchainFeatureStatus.Approved)
    b.processBlock(getNextTestBlockWithVotes(b, Seq(1))) should beRight
    b.featureStatus(1, b.height) should be(BlockchainFeatureStatus.Activated)

    // 200 blocks passed
    (0 until ApprovalPeriod - 1).foreach { _ =>
      b.processBlock(getNextTestBlockWithVotes(b, Seq(2))) should beRight
    }
    b.featureStatus(2, b.height) should be(BlockchainFeatureStatus.Undefined)
    b.processBlock(getNextTestBlockWithVotes(b, Seq(2))) should beRight
    b.featureStatus(2, b.height) should be(BlockchainFeatureStatus.Approved)

    // 300 blocks passed, the activation period should be doubled now
    (0 until ApprovalPeriod - 1).foreach { _ =>
      b.processBlock(getNextTestBlock(b)) should beRight
    }
    b.featureStatus(2, b.height) should be(BlockchainFeatureStatus.Approved)
    b.processBlock(getNextTestBlock(b)) should beRight
    b.featureStatus(2, b.height) should be(BlockchainFeatureStatus.Activated)
  }

  "doubling of feature periods should work after defined height" in withDomain(WavesSettingsWithDoubling) { domain =>
    val b = domain.blockchainUpdater

    b.processBlock(genesisBlock)
    // Start from 1 because of the genesis block
    (1 until ApprovalPeriod - 1).foreach { _ =>
      b.processBlock(getNextTestBlockWithVotes(b, Seq(1))) should beRight
    }

    b.featureStatus(1, b.height) should be(BlockchainFeatureStatus.Undefined)
    b.processBlock(getNextTestBlockWithVotes(b, Seq(1))) should beRight
    b.featureStatus(1, b.height) should be(BlockchainFeatureStatus.Approved)

    (0 until ApprovalPeriod - 1).foreach { _ =>
      b.processBlock(getNextTestBlock(b)) should beRight
    }

    b.featureStatus(1, b.height) should be(BlockchainFeatureStatus.Approved)
    b.processBlock(getNextTestBlock(b)) should beRight
    b.featureStatus(1, b.height) should be(BlockchainFeatureStatus.Activated)

    (0 until ApprovalPeriod * 2).foreach { _ =>
      b.processBlock(getNextTestBlock(b)) should beRight
    }

    (0 until ApprovalPeriod * 2 - 1).foreach { _ =>
      b.processBlock(getNextTestBlockWithVotes(b, Seq(2))) should beRight
    }
    b.featureStatus(2, b.height) should be(BlockchainFeatureStatus.Undefined)
    b.processBlock(getNextTestBlockWithVotes(b, Seq(2))) should beRight
    b.featureStatus(2, b.height) should be(BlockchainFeatureStatus.Approved)

    (0 until ApprovalPeriod * 2 - 1).foreach { _ =>
      b.processBlock(getNextTestBlock(b)) should beRight
    }
    b.featureStatus(2, b.height) should be(BlockchainFeatureStatus.Approved)
    b.processBlock(getNextTestBlock(b)) should beRight
    b.featureStatus(2, b.height) should be(BlockchainFeatureStatus.Activated)
  }

  "correct calculate hit source in tests" in
    withDomain(RideV6) { d =>
      d.appendBlock()
      d.appendBlock()
      d.appendBlock()
      d.rollbackTo(2)
      d.appendBlock()
    }
}
