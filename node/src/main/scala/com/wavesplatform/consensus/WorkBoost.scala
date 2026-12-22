package com.wavesplatform.consensus

import com.wavesplatform.account.Address
import com.wavesplatform.features.BlockchainFeatures
import com.wavesplatform.state.{Blockchain, Height, IntegerDataEntry}

/** Boosts a generator's balance by its share of the Hearth work settled in the previous generation period:
  * `balance + balance * MaxBoost * work / totalWork`. The registry dApp named by `hearth-registry-address` writes
  * `work:<periodStart>:<generator>` and `work:total:<periodStart>`, keyed by native generation period starts.
  */
object WorkBoost {
  // Hearth's conservative end of the spec's 2-3 range: an attacker then needs more than 1/4 of stake to control forging.
  val MaxBoost = 2

  def workKey(periodStart: Height, generator: Address): String = s"work:$periodStart:$generator"
  def totalWorkKey(periodStart: Height): String                = s"work:total:$periodStart"

  def apply(balance: Long, work: Long, totalWork: Long): Long =
    if (balance <= 0 || work <= 0 || totalWork <= 0) balance
    else {
      // Clamp so a registry entry exceeding the total cannot break the (1 + MaxBoost) bound.
      val boosted = BigInt(balance) + BigInt(balance) * MaxBoost * work.min(totalWork) / totalWork
      require(boosted.isValidLong, s"Work boost overflowed a Long: balance=$balance, work=$work, totalWork=$totalWork")
      boosted.toLong
    }

  /** Boost for balances read at `height`, which generate the block at `height + 1`. Work comes from the period before
    * that block's period, which closed at or below `height`, so every node reads the same final entries.
    */
  def at(blockchain: Blockchain, height: Height): (Address, Long) => Long = {
    val context =
      if (!blockchain.isFeatureActivated(BlockchainFeatures.FinalityImprovements, height.toInt + 1)) None
      else
        for {
          registry   <- registryAddress(blockchain)
          period     <- blockchain.generationPeriodOf(height.next)
          workPeriod <- period.prev
          total      <- integer(blockchain, registry, totalWorkKey(workPeriod.start))
          if total > 0
        } yield (registry, workPeriod.start, total)

    context.fold((_: Address, balance: Long) => balance) { case (registry, periodStart, total) =>
      (generator, balance) => apply(balance, integer(blockchain, registry, workKey(periodStart, generator)).getOrElse(0L), total)
    }
  }

  // Application validates the address at startup, after the address scheme is set.
  private def registryAddress(blockchain: Blockchain): Option[Address] =
    blockchain.settings.functionalitySettings.hearthRegistryAddressParsed.fold(e => throw new IllegalStateException(e), identity)

  private def integer(blockchain: Blockchain, registry: Address, key: String): Option[Long] =
    blockchain.accountData(registry, key).collect { case IntegerDataEntry(_, value) => value }
}
