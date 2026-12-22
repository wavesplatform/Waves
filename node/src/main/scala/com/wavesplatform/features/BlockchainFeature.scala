package com.wavesplatform.features

import com.wavesplatform.state.Height

case class BlockchainFeature(id: Short, description: String)

object BlockchainFeatures {

  val SmallerMinimalGeneratingBalance = BlockchainFeature(1, "Minimum Generating Balance of 1000 WAVES")
  val NG                              = BlockchainFeature(2, "NG Protocol")
  val MassTransfer                    = BlockchainFeature(3, "Mass Transfer Transaction")
  val SmartAccounts                   = BlockchainFeature(4, "Smart Accounts")
  val DataTransaction                 = BlockchainFeature(5, "Data Transaction")
  val BurnAnyTokens                   = BlockchainFeature(6, "Burn Any Tokens")
  val FeeSponsorship                  = BlockchainFeature(7, "Fee Sponsorship")
  val FairPoS                         = BlockchainFeature(8, "Fair PoS")
  val SmartAssets                     = BlockchainFeature(9, "Smart Assets")
  val SmartAccountTrading             = BlockchainFeature(10, "Smart Account Trading")
  val Ride4DApps                      = BlockchainFeature(11, "RIDE 4 DAPPS")
  val OrderV3                         = BlockchainFeature(12, "Order Version 3")
  val ReduceNFTFee                    = BlockchainFeature(13, "Reduce NFT fee")
  val BlockReward                     = BlockchainFeature(14, "Block Reward and Community Driven Monetary Policy")
  val BlockV5                         = BlockchainFeature(15, "Ride V4, VRF, Protobuf, Failed transactions")
  val SynchronousCalls                = BlockchainFeature(16, "Ride V5, dApp-to-dApp invocations")
  val RideV6                          = BlockchainFeature(17, "Ride V6, MetaMask support")
  val ConsensusImprovements           = BlockchainFeature(18, "Consensus and MetaMask updates")
  val BlockRewardDistribution         = BlockchainFeature(19, "Block Reward Distribution")
  val CappedReward                    = BlockchainFeature(20, "Capped XTN buy-back & DAO amounts")
  val CeaseXtnBuyback                 = BlockchainFeature(21, "Cease XTN buy-back")
  val LightNode                       = BlockchainFeature(22, "Light Node")
  val BoostBlockReward                = BlockchainFeature(23, "Boost Block Reward")
  val EcrecoverFix                    = BlockchainFeature(24, "ecrecover fix")
  val DeterministicFinality           = BlockchainFeature(25, "Deterministic Finality & RIDE V9")
  val AdjustedBlockRewardDistribution = BlockchainFeature(26, "Adjusted Block Reward Distribution")
  val FinalityImprovements            = BlockchainFeature(27, "Finality Improvements, Ride V10, Work Boost and Block Reward Distribution")

  // Not exposed
  val LeaseExpiration         = BlockchainFeature(30, "Lease Expiration")
  val ContinuationTransaction = BlockchainFeature(31, "Continuation Transaction")

  // When next fork-parameter is created, you must replace all uses of the DummyFeature with the new one.
  val Dummy = BlockchainFeature(-1, "Non Votable!")

  private val dict = Seq(
    SmallerMinimalGeneratingBalance,
    NG,
    MassTransfer,
    SmartAccounts,
    DataTransaction,
    BurnAnyTokens,
    FeeSponsorship,
    FairPoS,
    SmartAccountTrading,
    SmartAssets,
    Ride4DApps,
    OrderV3,
    ReduceNFTFee,
    BlockReward,
    BlockV5,
    SynchronousCalls,
    RideV6,
    ConsensusImprovements,
    BlockRewardDistribution,
    CappedReward,
    CeaseXtnBuyback,
    LightNode,
    BoostBlockReward,
    EcrecoverFix,
    DeterministicFinality,
    AdjustedBlockRewardDistribution,
    FinalityImprovements
  ).map(f => f.id -> f).toMap

  val implemented: Set[Short] = dict.keySet

  def feature(id: Short): Option[BlockchainFeature] = dict.get(id)

  // Derive finality on read so rolling back feature 27 restores the independent activation of 25.
  def withFinality(features: Map[Short, Height]): Map[Short, Height] =
    features.get(FinalityImprovements.id) match {
      case Some(height) if features.get(DeterministicFinality.id).forall(_ > height) => features.updated(DeterministicFinality.id, height)
      case _                                                                         => features
    }
}
