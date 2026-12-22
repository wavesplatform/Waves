package com.wavesplatform.api.grpc.test

import com.wavesplatform.api.grpc.{ActivationStatusRequest, BlockchainApiGrpcImpl}
import com.wavesplatform.db.WithDomain
import com.wavesplatform.db.WithState.AddrWithBalance
import com.wavesplatform.features.BlockchainFeatures.FinalityImprovements
import com.wavesplatform.test.DomainPresets.WavesSettingsOps
import com.wavesplatform.test.FreeSpec
import com.wavesplatform.transaction.TxHelpers
import monix.execution.Scheduler.Implicits.global

import scala.concurrent.Await
import scala.concurrent.duration.*

class BlockchainApiGrpcSpec extends FreeSpec with WithDomain {
  "activation status uses the voting threshold at the requested height" in {
    val settings = DomainPresets.RideV6.withActivationPeriod(5).setFeaturesHeight(FinalityImprovements -> 2)
    withDomain(settings, AddrWithBalance.enoughBalances(TxHelpers.defaultSigner)) { d =>
      val api = new BlockchainApiGrpcImpl(d.blockchain, settings.featuresSettings)
      d.appendBlock()

      def threshold(height: Int): Int =
        Await.result(api.getActivationStatus(ActivationStatusRequest(height)), 10.seconds).votingThreshold

      threshold(1) shouldBe 5
      threshold(2) shouldBe 3
    }
  }
}
