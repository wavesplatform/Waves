package com.wavesplatform.database

import com.google.common.primitives.Shorts
import com.wavesplatform.database.RDB.CF

// Ordinals are part of the on-disk format. Append new tags or bump StorageVersion.
enum KeyTag {
  case Version,
    Height,
    HeightOf,
    WavesBalance,
    WavesBalanceHistory,
    AssetBalanceHistory,
    AssetBalance,
    AssetDetailsHistory,
    AssetDetails,
    LeaseBalanceHistory,
    LeaseBalance,
    LeaseDetailsHistory,
    LeaseDetails,
    FilledVolumeAndFeeHistory,
    FilledVolumeAndFee,
    ChangedAddresses,
    ChangedWavesBalances,
    AddressIdOfAlias,
    LastAddressId,
    AddressId,
    IdToAddress,
    AddressScriptHistory,
    AddressScript,
    ApprovedFeatures,
    ActivatedFeatures,
    DataHistory,
    Data,
    SponsorshipHistory,
    Sponsorship,
    CarryFee,
    AssetScriptHistory,
    AssetScript,
    SafeRollbackHeight,
    LastCleanupHeight,
    BlockInfoAtHeight,
    NthTransactionInfoAtHeight,
    AddressTransactionHeightTypeAndNums,
    TransactionMetaById,
    InvokeScriptResult,
    DisabledAliases,
    AssetStaticInfo,
    NftPossession,
    IssuedAssets,
    UpdatedAssets,
    SponsoredAssets,
    StateHash,
    EthereumTransactionMeta,
    NthTransactionStateSnapshotAtHeight,
    MaliciousMinerBanHeights,
    BlockStateHash,
    AddressLeaseInfoSeq,
    FinalizedBlockHeight,
    FinalizedBlockHeightAt,
    CommittedGenerators,
    ConflictGenerators,
    CommitmentTransactions,
    GeneratorBalances,
    AssetHolder

  def columnFamily: CF = this match {
    case TransactionMetaById                                                                                                     => CF.TxMeta
    case NthTransactionInfoAtHeight                                                                                              => CF.Tx
    case NthTransactionStateSnapshotAtHeight                                                                                     => CF.TxSnapshot
    case AddressTransactionHeightTypeAndNums | AddressLeaseInfoSeq | EthereumTransactionMeta | NftPossession | GeneratorBalances => CF.Api
    case DataHistory                                                                                                             => CF.DataHistory
    case InvokeScriptResult                                                                                                      => CF.InvokeResults
    case BlockInfoAtHeight | IssuedAssets | UpdatedAssets | SponsoredAssets | CarryFee | StateHash | BlockStateHash | FinalizedBlockHeightAt =>
      CF.ByHeight
    case Data                      => CF.DataCurrent
    case AssetBalanceHistory       => CF.AssetBalanceHistory
    case FilledVolumeAndFeeHistory => CF.OrderFillHistory
    case _                         => CF.Default
  }

  def prefixBytes: Array[Byte] = Shorts.toByteArray(ordinal.toShort)
}
