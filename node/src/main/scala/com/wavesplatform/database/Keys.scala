package com.wavesplatform.database

import com.google.common.primitives.{Ints, Longs, Shorts}
import com.wavesplatform.account.{Address, Alias}
import com.wavesplatform.common.state.ByteStr
import com.wavesplatform.common.utils.EitherExt2.*
import com.wavesplatform.crypto.bls.BlsPublicKey
import com.wavesplatform.database.RDB.CF
import com.wavesplatform.database.protobuf.{EthereumTransactionMeta, StaticAssetInfo, TransactionMeta, BlockMeta as PBBlockMeta}
import com.wavesplatform.protobuf.snapshot.TransactionStateSnapshot
import com.wavesplatform.state.*
import com.wavesplatform.transaction.Asset.IssuedAsset
import com.wavesplatform.transaction.{ERC20Address, Transaction}
import com.wavesplatform.utils.*

case class CurrentBalance(balance: Long, height: Height, prevHeight: Height)
object CurrentBalance {
  def atHeight(current: CurrentBalance, target: Int, load: Height => BalanceNode): Option[(Int, Long)] = {
    @scala.annotation.tailrec
    def previous(h: Height): Option[(Int, Long)] =
      if (h == Height(0)) None
      else {
        val node = load(h)
        // readBalanceNode returns the singleton for a pruned key. A stored zero balance is a distinct node.
        if (node eq BalanceNode.Empty) None
        else if (h.toInt <= target) Some(h.toInt -> node.balance)
        else previous(node.prevHeight)
      }

    if (current.height == Height(0)) None
    else if (current.height.toInt <= target) Some(current.height.toInt -> current.balance)
    else previous(current.prevHeight)
  }

  val Unavailable: CurrentBalance = CurrentBalance(0L, Height(0), Height(0))
}

case class BalanceNode(balance: Long, prevHeight: Height)
object BalanceNode {
  val Empty: BalanceNode = BalanceNode(0, Height(0))
  val SizeInBytes: Int   = 12
}

case class CurrentVolumeAndFee(volume: Long, fee: Long, height: Height, prevHeight: Height)
object CurrentVolumeAndFee {
  val Unavailable: CurrentVolumeAndFee = CurrentVolumeAndFee(0, 0, Height(0), Height(0))
}

case class VolumeAndFeeNode(volume: Long, fee: Long, prevHeight: Height)
object VolumeAndFeeNode {
  val Empty: VolumeAndFeeNode = VolumeAndFeeNode(0, 0, Height(0))
}

case class CurrentLeaseBalance(in: Long, out: Long, height: Height, prevHeight: Height)
object CurrentLeaseBalance {
  val Unavailable: CurrentLeaseBalance = CurrentLeaseBalance(0, 0, Height(0), Height(0))
}

case class LeaseBalanceNode(in: Long, out: Long, prevHeight: Height)
object LeaseBalanceNode {
  val Empty: LeaseBalanceNode = LeaseBalanceNode(0, 0, Height(0))
}

// The height of the previous entry is kept only in the history node, which rollback and cleanup read
case class CurrentData(entry: DataEntry[?], height: Height)
object CurrentData {
  def empty(key: String): CurrentData = CurrentData(EmptyDataEntry(key), Height(0))
}

case class DataNode(entry: DataEntry[?], prevHeight: Height)
object DataNode {
  def empty(key: String): DataNode = DataNode(EmptyDataEntry(key), Height(0))
}

object Keys {
  import KeyHelpers.*
  import KeyTag.{
    AddressId as AddressIdTag,
    EthereumTransactionMeta as EthereumTransactionMetaTag,
    InvokeScriptResult as InvokeScriptResultTag,
    LeaseDetails as LeaseDetailsTag,
    *
  }

  val version: Key[Int]   = intKey(Version, default = 1)
  val height: Key[Height] = heightKey(Height)

  def heightOf(blockId: ByteStr): Key[Option[Int]] = Key.opt[Int](HeightOf, blockId.arr, Ints.fromByteArray, Ints.toByteArray)

  def wavesBalance(addressId: AddressId): Key[CurrentBalance] =
    Key(WavesBalance, addressId.toByteArray, readCurrentBalance, writeCurrentBalance)

  def wavesBalanceAt(addressId: AddressId, height: Height): Key[BalanceNode] =
    Key(WavesBalanceHistory, hBytes(addressId.toByteArray, height), readBalanceNode, writeBalanceNode)

  def assetBalance(addressId: AddressId, asset: IssuedAsset): Key[CurrentBalance] =
    Key(AssetBalance, addressId.toByteArray ++ asset.id.arr, readCurrentBalance, writeCurrentBalance)

  def assetBalanceAt(addressId: AddressId, asset: IssuedAsset, height: Height, cfh: CF.AssetBalanceHistory.Handle): Key[BalanceNode] =
    Key(AssetBalanceHistory, h(height) ++ asset.id.arr ++ addressId.toByteArray, readBalanceNode, writeBalanceNode, Some(cfh))

  def assetBalanceHistoryPrefix(height: Height): Array[Byte] = AssetBalanceHistory.prefixBytes ++ h(height)

  // Distribution needs asset order, including holders whose current balance is zero.
  def assetHolder(asset: IssuedAsset, addressId: AddressId): Key[Unit] =
    Key(AssetHolder, asset.id.arr ++ addressId.toByteArray, _ => (), _ => Array.emptyByteArray)

  def assetDetailsHistory(asset: IssuedAsset): Key[Seq[Height]] = historyKey(AssetDetailsHistory, asset.id.arr)
  def assetDetails(asset: IssuedAsset)(height: Height): Key[(AssetInfo, AssetVolumeInfo)] =
    Key(AssetDetails, hBytes(asset.id.arr, height), readAssetDetails, writeAssetDetails)

  def issuedAssets(height: Height, cfh: CF.ByHeight.Handle): Key[Seq[IssuedAsset]] =
    byHeight(IssuedAssets, height, d => readAssetIds(d).map(IssuedAsset(_)), ias => writeAssetIds(ias.map(_.id)), cfh)
  def updatedAssets(height: Height, cfh: CF.ByHeight.Handle): Key[Seq[IssuedAsset]] =
    byHeight(UpdatedAssets, height, d => readAssetIds(d).map(IssuedAsset(_)), ias => writeAssetIds(ias.map(_.id)), cfh)
  def sponsorshipAssets(height: Height, cfh: CF.ByHeight.Handle): Key[Seq[IssuedAsset]] =
    byHeight(SponsoredAssets, height, d => readAssetIds(d).map(IssuedAsset(_)), ias => writeAssetIds(ias.map(_.id)), cfh)
  def leaseBalanceAt(addressId: AddressId, height: Height): Key[LeaseBalanceNode] =
    Key(LeaseBalanceHistory, hBytes(addressId.toByteArray, height), readLeaseBalanceNode, writeLeaseBalanceNode)

  def leaseBalance(addressId: AddressId): Key[CurrentLeaseBalance] =
    Key(LeaseBalance, addressId.toByteArray, readLeaseBalance, writeLeaseBalance)

  def leaseDetailsHistory(leaseId: ByteStr): Key[Seq[Height]] = historyKey(LeaseDetailsHistory, leaseId.arr)
  def leaseDetails(leaseId: ByteStr)(height: Height): Key[Option[LeaseDetails]] =
    Key.opt(LeaseDetailsTag, height.toByteArray ++ leaseId.arr, readLeaseDetails, writeLeaseDetails)

  def previousOrderFill(orderId: ByteStr, updateHeight: Height, cfh: CF.OrderFillHistory.Handle): Key[Option[VolumeAndFeeNode]] =
    Key.opt(FilledVolumeAndFeeHistory, h(updateHeight) ++ orderId.arr, readVolumeAndFeeNode, writeVolumeAndFeeNode, Some(cfh))

  def filledVolumeAndFee(orderId: ByteStr): Key[CurrentVolumeAndFee] =
    Key(FilledVolumeAndFee, orderId.arr, readVolumeAndFee, writeVolumeAndFee)

  def changedAddresses(height: Height): Key[Seq[AddressId]] = Key(ChangedAddresses, h(height), readAddressIds, writeAddressIds)

  def changedWavesBalances(height: Height): Key[Seq[AddressId]] =
    Key(ChangedWavesBalances, h(height), readAddressIds, writeAddressIds)

  def addressIdOfAlias(alias: Alias): Key[Option[AddressId]] = Key.opt(AddressIdOfAlias, alias.bytes, AddressId.fromByteArray, _.toByteArray)

  val lastAddressId: Key[Option[Long]] = Key.opt(LastAddressId, Array.emptyByteArray, Longs.fromByteArray, _.toByteArray)

  def addressId(address: Address): Key[Option[AddressId]] = Key.opt(AddressIdTag, address.bytes, AddressId.fromByteArray, _.toByteArray)
  def idToAddress(addressId: AddressId): Key[Address]     = Key(IdToAddress, addressId.toByteArray, Address.fromBytes(_).explicitGet(), _.bytes)

  def addressScriptHistory(addressId: AddressId): Key[Seq[Height]] = historyKey(AddressScriptHistory, addressId.toByteArray)
  def addressScript(addressId: AddressId)(height: Height): Key[Option[AccountScriptInfo]] =
    Key.opt(AddressScript, hAddr(height, addressId), readAccountScriptInfo, writeAccountScriptInfo)

  val approvedFeatures: Key[Map[Short, Height]]  = Key(ApprovedFeatures, Array.emptyByteArray, readFeatureMap, writeFeatureMap)
  val activatedFeatures: Key[Map[Short, Height]] = Key(ActivatedFeatures, Array.emptyByteArray, readFeatureMap, writeFeatureMap)

  def data(addressId: AddressId, key: String, cfh: CF.DataCurrent.Handle): Key[CurrentData] =
    Key(Data, addressId.toByteArray ++ key.utf8Bytes, readCurrentData(key), writeCurrentData, Some(cfh))

  // Height first: the nodes of one height are the keys changed at it, so rollback and cleanup iterate them by prefix
  def dataAt(addressId: AddressId, key: String, cfh: CF.DataHistory.Handle)(height: Height): Key[DataNode] =
    Key(DataHistory, h(height) ++ addressId.toByteArray ++ key.utf8Bytes, readDataNode(key), writeDataNode, Some(cfh))

  def dataHistoryAtPrefix(height: Height): Array[Byte] = KeyTag.DataHistory.prefixBytes ++ h(height)

  def sponsorshipHistory(asset: IssuedAsset): Key[Seq[Height]] = historyKey(SponsorshipHistory, asset.id.arr)
  def sponsorship(asset: IssuedAsset)(height: Height): Key[SponsorshipValue] =
    Key(Sponsorship, hBytes(asset.id.arr, height), readSponsorship, writeSponsorship)

  def carryFee(height: Height, cfh: CF.ByHeight.Handle): Key[Long] =
    byHeight(CarryFee, height, Option(_).fold(0L)(Longs.fromByteArray), Longs.toByteArray, cfh)

  def assetScriptHistory(asset: IssuedAsset): Key[Seq[Height]] = historyKey(AssetScriptHistory, asset.id.arr)
  def assetScript(asset: IssuedAsset)(height: Height): Key[Option[AssetScriptInfo]] =
    Key.opt(AssetScript, hBytes(asset.id.arr, height), readAssetScript, writeAssetScript)
  def assetScriptPresent(asset: IssuedAsset)(height: Height): Key[Option[Unit]] =
    Key.opt(AssetScript, hBytes(asset.id.arr, height), _ => (), _ => Array[Byte]())

  val safeRollbackHeight: Key[Height] = heightKey(SafeRollbackHeight)
  val lastCleanupHeight: Key[Height]  = heightKey(LastCleanupHeight)

  def blockMetaAt(height: Height, cfh: CF.ByHeight.Handle): Key[Option[PBBlockMeta]] =
    byHeightOpt(BlockInfoAtHeight, height, readBlockMeta, writeBlockMeta, cfh)

  def blockInfoBytesAt(height: Height, cfh: CF.ByHeight.Handle): Key[Option[Array[Byte]]] =
    byHeightOpt(BlockInfoAtHeight, height, identity, unsupported("Can not explicitly write block bytes"), cfh)

  def transactionAt(height: Height, n: TxNum, cfHandle: CF.Tx.Handle): Key[Option[(TxMeta, Transaction)]] =
    Key.opt[(TxMeta, Transaction)](
      NthTransactionInfoAtHeight,
      hNum(height, n),
      readTransaction(height),
      writeTransaction,
      Some(cfHandle)
    )

  def transactionStateSnapshotAt(height: Height, n: TxNum, cfHandle: CF.TxSnapshot.Handle): Key[Option[TransactionStateSnapshot]] =
    Key.opt[TransactionStateSnapshot](
      NthTransactionStateSnapshotAtHeight,
      hNum(height, n),
      TransactionStateSnapshot.parseFrom,
      _.toByteArray,
      Some(cfHandle)
    )

  def addressTransactionHN(addressId: AddressId, height: Height, cfh: CF.Api.Handle): Key[Option[Seq[(Byte, TxNum, Int)]]] =
    Key.opt(
      AddressTransactionHeightTypeAndNums,
      hAddr(height, addressId),
      readTransactionHNSeqAndType,
      writeTransactionHNSeqAndType,
      Some(cfh)
    )

  def addressLeaseSeq(addressId: AddressId, height: Height, cfh: CF.Api.Handle): Key[Option[Seq[ByteStr]]] =
    Key.opt(
      AddressLeaseInfoSeq,
      hAddr(height, addressId),
      readLeaseIdSeq,
      writeLeaseIdSeq,
      Some(cfh)
    )

  def transactionMetaById(txId: TransactionId, cfh: CF.TxMeta.Handle): Key[Option[TransactionMeta]] =
    Key.opt(
      TransactionMetaById,
      txId.arr,
      TransactionMeta.parseFrom,
      _.toByteArray,
      Some(cfh)
    )

  def invokeScriptResult(height: Height, txNum: TxNum, cfh: CF.InvokeResults.Handle): Key[Option[InvokeScriptResult]] =
    Key.opt(InvokeScriptResultTag, hNum(height, txNum), InvokeScriptResult.fromBytes, InvokeScriptResult.toBytes, Some(cfh))

  val disabledAliases: Key[Set[Alias]] = Key(
    DisabledAliases,
    Array.emptyByteArray,
    b => readStrings(b).map(s => Alias.create(s).explicitGet()).toSet,
    as => writeStrings(as.map(_.name).toSeq)
  )

  def assetStaticInfo(asset: IssuedAsset): Key[Option[StaticAssetInfo]] =
    Key.opt(AssetStaticInfo, asset.id.arr.take(20), StaticAssetInfo.parseFrom, _.toByteArray)

  def assetStaticInfo(addr: ERC20Address): Key[Option[StaticAssetInfo]] =
    Key.opt(AssetStaticInfo, addr.arr, StaticAssetInfo.parseFrom, _.toByteArray)

  def nftAt(addressId: AddressId, height: Height, ordinal: Int, assetId: IssuedAsset, cfh: CF.Api.Handle): Key[Option[Unit]] =
    Key.opt(NftPossession, intBytes(hAddr(height, addressId), ordinal) ++ assetId.id.arr, _ => (), _ => Array.emptyByteArray, Some(cfh))

  def stateHash(height: Height, cfh: CF.ByHeight.Handle): Key[Option[StateHash]] =
    byHeightOpt(StateHash, height, readStateHash, writeStateHash, cfh)

  def blockStateHash(height: Height, cfh: CF.ByHeight.Handle): Key[ByteStr] =
    byHeight(BlockStateHash, height, Option(_).fold(TxStateSnapshotHashBuilder.InitStateHash)(ByteStr(_)), _.arr, cfh)

  def ethereumTransactionMeta(height: Height, txNum: TxNum, cfh: CF.Api.Handle): Key[Option[EthereumTransactionMeta]] =
    Key.opt(EthereumTransactionMetaTag, hNum(height, txNum), EthereumTransactionMeta.parseFrom, _.toByteArray, Some(cfh))

  def maliciousMinerBanHeights(addressBytes: Array[Byte]): Key[Seq[Height]] =
    historyKey(MaliciousMinerBanHeights, addressBytes)

  // Writes only after DeterministicFinality activation
  val finalizedHeight: Key[Option[Height]] = Key(
    FinalizedBlockHeight,
    keySuffix = Array.emptyByteArray,
    readFinalizedHeight,
    _.fold(Array.emptyByteArray)(_.toByteArray)
  )

  def finalizedHeightAt(at: Height, cfh: CF.ByHeight.Handle): Key[Option[Height]] =
    byHeight(FinalizedBlockHeightAt, at, readFinalizedHeight, _.fold(Array.emptyByteArray)(_.toByteArray), cfh)

  private def byHeight[V](tag: KeyTag, height: Height, parser: Array[Byte] => V, encoder: V => Array[Byte], cfh: CF.ByHeight.Handle): Key[V] =
    Key.fromBytes(tag, byHeightPrefix(height, tag), parser, encoder, Some(cfh))

  private def byHeightOpt[V](
      tag: KeyTag,
      height: Height,
      parser: Array[Byte] => V,
      encoder: V => Array[Byte],
      cfh: CF.ByHeight.Handle
  ): Key[Option[V]] =
    byHeight[Option[V]](tag, height, Option(_).map(parser), _.fold(Array.emptyByteArray)(encoder), cfh)

  private def byHeightPrefix(height: Height, tag: KeyTag): Array[Byte] = h(height) ++ tag.prefixBytes

  /** The height and tag of a by-height column family key */
  def parseByHeightKey(key: Array[Byte]): (Height, Short) =
    (com.wavesplatform.state.Height(Ints.fromByteArray(key)), Shorts.fromBytes(key(Ints.BYTES), key(Ints.BYTES + 1)))

  private def readFinalizedHeight(bytes: Array[Byte]): Option[Height] =
    Option(bytes).collect { case bs if bs.length == Ints.BYTES => com.wavesplatform.state.Height(Ints.fromByteArray(bytes)) }

  /** Key: Int(committedPeriod.start) ++ Int(commitmentHeight)
    * @note
    *   committedPeriod.start >= commitmentHeight, because a generator can commit only for a next period
    */
  def committedGenerators(committedPeriod: GenerationPeriod, commitmentHeight: Height): Key[Option[Seq[(AddressId, BlsPublicKey)]]] =
    Key.opt(
      CommittedGenerators,
      h(committedPeriod.start) ++ h(commitmentHeight),
      readCommittedGenerators,
      writeCommittedGenerators
    )

  def conflictGenerators(committedPeriod: GenerationPeriod, conflictEndorsementHeight: Height): Key[Seq[GeneratorIndex]] =
    Key(
      ConflictGenerators,
      h(committedPeriod.start) ++ h(conflictEndorsementHeight),
      readConflictGenerators,
      writeConflictGenerators
    )

  def commitmentTransactions(committedPeriod: GenerationPeriod, commitmentHeight: Height): Key[Seq[TransactionId]] =
    Key(
      CommitmentTransactions,
      h(committedPeriod.start) ++ h(commitmentHeight),
      readCommitmentTransactions,
      writeCommitmentTransactions
    )

  def generatorBalances(at: Height, cfh: CF.Api.Handle): Key[Option[Seq[(GeneratorIndex, Long)]]] =
    Key.opt(GeneratorBalances, h(at), readGeneratorBalances, writeGeneratorBalances, Some(cfh))
}
