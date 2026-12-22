package com.wavesplatform.http

import com.wavesplatform.db.WithDomain
import com.wavesplatform.db.WithState.AddrWithBalance
import com.wavesplatform.features.BlockchainFeatures.FinalityImprovements
import com.wavesplatform.features.api.ActivationApiRoute
import com.wavesplatform.test.DomainPresets.WavesSettingsOps
import com.wavesplatform.transaction.TxHelpers
import play.api.libs.json.JsObject

class ActivationApiRouteSpec extends RouteSpec("/activation") with WithDomain {
  "status reports the lower voting threshold starting at feature 27 activation" in {
    val settings = DomainPresets.RideV6.withActivationPeriod(5).setFeaturesHeight(FinalityImprovements -> 2)
    withDomain(settings, AddrWithBalance.enoughBalances(TxHelpers.defaultSigner)) { d =>
      val route = ActivationApiRoute(settings.restAPISettings, settings.featuresSettings, d.blockchain).route

      def checkThreshold(expected: Int): Unit =
        Get(routePath("/status")) ~> route ~> check {
          (responseAs[JsObject] \ "votingThreshold").as[Int] shouldBe expected
        }

      checkThreshold(5)
      d.appendBlock()
      checkThreshold(3)
    }
  }
}
