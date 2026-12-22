package com.wavesplatform.features

import com.wavesplatform.db.WithDomain
import com.wavesplatform.db.WithState.AddrWithBalance
import com.wavesplatform.features.BlockchainFeatures.*
import com.wavesplatform.features.RideVersionProvider.*
import com.wavesplatform.lang.directives.values.{V8, V10}
import com.wavesplatform.state.Height
import com.wavesplatform.test.DomainPresets.{TransactionStateSnapshot, WavesSettingsOps}
import com.wavesplatform.test.FreeSpec
import com.wavesplatform.transaction.TxHelpers

class Feature27Spec extends FreeSpec with WithDomain {
  "feature 27 activates finality and Ride V10 at the same height" in {
    withDomain(TransactionStateSnapshot.setFeaturesHeight(FinalityImprovements -> 2), AddrWithBalance.enoughBalances(TxHelpers.defaultSigner)) { d =>
      val supported = Seq[Short](25, 27, 28, 29)
      d.blockchain.featuresToVote(supported) shouldBe Seq(DeterministicFinality.id)
      d.blockchain.actualRideVersion shouldBe V8
      d.blockchain.isFeatureActivated(DeterministicFinality) shouldBe false

      d.appendBlock()

      d.blockchain.featureActivationHeight(DeterministicFinality) shouldBe Some(Height(2))
      d.blockchain.isFeatureActivated(DeterministicFinality) shouldBe true
      d.blockchain.actualRideVersion shouldBe V10
      d.blockchain.featuresToVote(supported) shouldBe empty
    }
  }

  "feature 27 preserves earlier finality and brings later finality forward" in {
    for (height <- Seq(1, 3)) {
      val settings = TransactionStateSnapshot.setFeaturesHeight(DeterministicFinality -> height, FinalityImprovements -> 2)
      withDomain(settings) { d =>
        d.blockchain.generationPeriodOf(Height(2)).value.activation shouldBe Height(height.min(2))
      }
    }
  }

  "only feature 27 is available for voting on the combined changes" in {
    BlockchainFeatures.feature(27) shouldBe Some(FinalityImprovements)
    BlockchainFeatures.feature(28) shouldBe None
    BlockchainFeatures.feature(29) shouldBe None
  }
}
