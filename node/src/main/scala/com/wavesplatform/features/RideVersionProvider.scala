package com.wavesplatform.features

import com.wavesplatform.features.BlockchainFeatures.*
import com.wavesplatform.lang.directives.DirectiveDictionary
import com.wavesplatform.lang.directives.values.*
import com.wavesplatform.state.Blockchain

object RideVersionProvider {

  /** Ordered from the latest version down. A version may come with several features, any of which activates it. */
  val actualVersionByFeature: Seq[(BlockchainFeature, StdLibVersion)] =
    List(
      RideV10                 -> V10,
      FinalityImprovements    -> V9,
      DeterministicFinality   -> V9,
      LightNode               -> V8,
      BlockRewardDistribution -> V7,
      RideV6                  -> V6,
      SynchronousCalls        -> V5,
      BlockV5                 -> V4,
      Ride4DApps              -> V3
    )

  DirectiveDictionary[StdLibVersion].all
    .filter(_ >= V3)
    .foreach { v =>
      if (!actualVersionByFeature.map(_._2).contains(v))
        throw new RuntimeException(s"Blockchain feature related to RIDE $v is not found")
    }

  implicit class RideVersionBlockchainExt(b: Blockchain) {
    def actualRideVersion: StdLibVersion =
      actualVersionByFeature
        .collectFirst { case (feature, version) if b.isFeatureActivated(feature) => version }
        .getOrElse(V3)
  }
}
