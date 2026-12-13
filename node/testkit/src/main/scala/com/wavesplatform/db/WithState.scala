package com.wavesplatform.db

import cats.syntax.traverse.*
import com.wavesplatform.account.{Address, KeyPair}
import com.wavesplatform.block.Block
import com.wavesplatform.block.Block.{GenesisBlockVersion, GenesisGenerationSignature, GenesisGenerator, GenesisReference}
import com.wavesplatform.common.state.ByteStr
import com.wavesplatform.common.utils.EitherExt2.*
import com.wavesplatform.database.{DBExt, RDB, RocksDBWriter, TestStorageFactory, loadActiveLeases}
import com.wavesplatform.db.WithState.AddrWithBalance
import com.wavesplatform.events.BlockchainUpdateTriggers
import com.wavesplatform.features.BlockchainFeatures
import com.wavesplatform.history.Domain
import com.wavesplatform.lagonaki.mocks.TestBlock
import com.wavesplatform.lagonaki.mocks.TestBlock.BlockWithSigner
import com.wavesplatform.lang.ValidationError
import com.wavesplatform.lang.directives.DirectiveDictionary
import com.wavesplatform.lang.directives.values.*
import com.wavesplatform.mining.{Miner, MiningConstraint}
import com.wavesplatform.settings.{TestFunctionalitySettings as TFS, *}
import com.wavesplatform.state.diffs.{BlockDiffer, ENOUGH_AMT}
import com.wavesplatform.state.utils.TestRocksDB
import com.wavesplatform.state.{
  Blockchain,
  BlockchainUpdaterImpl,
  CompleteBlockchainUpdater,
  FinalizationState,
  GenesisBlockHeight,
  Height,
  NgState,
  SnapshotBlockchain,
  StateSnapshot,
  TxStateSnapshotHashBuilder
}
import com.wavesplatform.test.*
import com.wavesplatform.transaction.Asset.Waves
import com.wavesplatform.transaction.TxHelpers.defaultAddress
import com.wavesplatform.transaction.smart.script.trace.TracedResult
import com.wavesplatform.transaction.{BlockchainUpdater, GenesisTransaction, Transaction, TxHelpers}
import com.wavesplatform.{NTPTime, TestHelpers}
import org.rocksdb.RocksDB
import org.scalatest.matchers.should.Matchers
import org.scalatest.{BeforeAndAfterAll, Suite}

import scala.concurrent.duration.*
import scala.util.Using

trait WithState extends BeforeAndAfterAll with ClosesAfterRun with DBCacheSettings with Matchers with NTPTime { suite: Suite =>
  protected val ignoreBlockchainUpdateTriggers: BlockchainUpdateTriggers = BlockchainUpdateTriggers.noop

  private val tempRdb    = OnFirstUse(TempRDB(s"rocks-temp-${getClass.getSimpleName}", dbSettings))
  protected def rdb: RDB = tempRdb.get.rdb

  override protected def closeAfterRun(): Unit = TestHelpers.closeAll(() => super.closeAfterRun(), () => tempRdb.close())

  // In-place memtable updates can reuse a value hidden by a range tombstone in the next test.
  private def clearState(): Unit = rdb.db.readWrite { rw =>
    Seq(
      rdb.db.getDefaultColumnFamily,
      rdb.txHandle.handle,
      rdb.txMetaHandle.handle,
      rdb.txSnapshotHandle.handle,
      rdb.apiHandle.handle,
      rdb.dataHistoryHandle.handle,
      rdb.invokeResultsHandle.handle,
      rdb.dataCurrentHandle.handle,
      rdb.assetHistoryHandle.handle,
      rdb.orderHistoryHandle.handle,
      rdb.byHeightHandle.handle
    ).foreach { cf =>
      rw.iterateOver(Array.emptyByteArray, Some(cf))(e => rw.delete(cf, e.getKey))
    }
  }

  protected def tempDb[A](f: RDB => A): A =
    Using.resource(TempRDB(s"rocks-temp-tmp-${getClass.getSimpleName}", dbSettings))(db => f(db.rdb))

  protected def withRocksDBWriter[A](ws: WavesSettings)(test: RocksDBWriter => A): A = {
    try {
      val (_, rdw) = TestStorageFactory(
        ws,
        rdb,
        ntpTime,
        ignoreBlockchainUpdateTriggers
      )
      Using.resource(rdw)(test)
    } finally clearState()
  }

  protected def withRocksDBWriter[A](bs: BlockchainSettings)(test: RocksDBWriter => A): A =
    withRocksDBWriter(TestSettings.Default.copy(blockchainSettings = bs))(test)

  def withRocksDBWriter[A](fs: FunctionalitySettings)(test: RocksDBWriter => A): A =
    withRocksDBWriter(TestRocksDB.createTestBlockchainSettings(fs))(test)

  protected def withTestState[A](ws: WavesSettings)(test: (BlockchainUpdaterImpl, RocksDBWriter) => A): A = {
    try {
      val (bcu, rdw) = TestStorageFactory(
        ws,
        rdb,
        ntpTime,
        ignoreBlockchainUpdateTriggers
      )
      Using.resource(rdw)(test(bcu, _))
    } finally clearState()
  }

  protected def withTestState[A](bs: BlockchainSettings)(test: (BlockchainUpdaterImpl, RocksDBWriter) => A): A =
    withTestState(TestSettings.Default.copy(blockchainSettings = bs))(test(_, _))

  def withTestState[A](fs: FunctionalitySettings)(test: (BlockchainUpdaterImpl, RocksDBWriter) => A): A =
    withTestState(TestRocksDB.createTestBlockchainSettings(fs))(test)

  def assertDiffEi(
      preconditions: Seq[BlockWithSigner],
      block: BlockWithSigner,
      fs: FunctionalitySettings = TFS.Enabled,
      enableExecutionLog: Boolean = false
  )(
      assertion: Either[ValidationError, StateSnapshot] => Unit
  ): Unit = withTestState(fs) { (bcu, state) =>
    assertDiffEi(preconditions, block, bcu, state, enableExecutionLog)(assertion)
  }

  def assertDiffEi(
      preconditions: Seq[BlockWithSigner],
      block: BlockWithSigner,
      bcu: BlockchainUpdaterImpl,
      state: RocksDBWriter,
      enableExecutionLog: Boolean
  )(
      assertion: Either[ValidationError, StateSnapshot] => Unit
  ): Unit = {
    def differ(blockchain: Blockchain, b: Block) =
      BlockDiffer.fromBlock(
        blockchain,
        None,
        b,
        None,
        MiningConstraint.Unlimited,
        b.header.generationSignature,
        enableExecutionLog = enableExecutionLog
      )

    preconditions.foreach { precondition =>
      val preconditionBlock = blockWithComputedStateHash(precondition.block, precondition.signer, bcu).resultE.explicitGet()
      val BlockDiffer.Result(snapshot, carryFee, totalFee, _, _, computedStateHash) = differ(state, preconditionBlock).explicitGet()
      state.append(
        snapshot,
        carryFee,
        totalFee,
        reward = None,
        preconditionBlock.header.generationSignature,
        computedStateHash,
        preconditionBlock,
        newFinalizedHeight = GenesisBlockHeight,
        generatorSet = Seq.empty
      )
    }
    val snapshot =
      blockWithComputedStateHash(block.block, block.signer, bcu).resultE
        .flatMap(differ(state, _))
        .map(_.snapshot)
    assertion(snapshot)
  }

  def assertDiffEiTraced(
      preconditions: Seq[BlockWithSigner],
      block: BlockWithSigner,
      fs: FunctionalitySettings = TFS.Enabled,
      enableExecutionLog: Boolean = false
  )(
      assertion: TracedResult[ValidationError, StateSnapshot] => Unit
  ): Unit = withTestState(fs) { (bcu, state) =>
    def getCompBlockchain(blockchain: Blockchain) = {
      val reward = if (blockchain.height > 0) bcu.computeNextReward else None
      SnapshotBlockchain(blockchain, reward)
    }

    def differ(blockchain: Blockchain, prevBlock: Option[Block], b: Block) =
      BlockDiffer.fromBlockTraced(
        getCompBlockchain(blockchain),
        prevBlock,
        b,
        None,
        MiningConstraint.Unlimited,
        b.header.generationSignature,
        (_, _) => (),
        verify = true,
        enableExecutionLog = enableExecutionLog,
        txSignParCheck = true
      )

    preconditions.foreach { precondition =>
      (for {
        preconditionBlock <- blockWithComputedStateHash(precondition.block, precondition.signer, bcu).resultE
        diffResult        <- differ(state, state.lastBlock, preconditionBlock).resultE
      } yield state.append(
        diffResult.snapshot,
        diffResult.carry,
        diffResult.totalFee,
        reward = None,
        preconditionBlock.header.generationSignature,
        diffResult.computedStateHash,
        preconditionBlock,
        newFinalizedHeight = GenesisBlockHeight,
        generatorSet = Seq.empty
      )).explicitGet()
    }

    val snapshot1 =
      (blockWithComputedStateHash(block.block, block.signer, bcu) match {
        case right @ TracedResult(Right(_), _, _) => right.copy(trace = Nil)
        case err                                  => err
      }).flatMap(differ(state, state.lastBlock, _))

    assertion(snapshot1.map(_.snapshot))
  }

  private def assertDiffAndState(preconditions: Seq[BlockWithSigner], block: BlockWithSigner, fs: FunctionalitySettings, withNg: Boolean)(
      assertion: (StateSnapshot, Blockchain) => Unit
  ): Unit = withTestState(fs) { (bcu, state) =>
    def getCompBlockchain(blockchain: Blockchain) =
      if (withNg && fs.preActivatedFeatures.get(BlockchainFeatures.BlockReward.id).exists(_ <= blockchain.height)) {
        val reward = if (blockchain.height > 0) bcu.computeNextReward else None
        SnapshotBlockchain(blockchain, reward)
      } else blockchain

    def differ(blockchain: Blockchain, prevBlock: Option[Block], b: Block): Either[ValidationError, BlockDiffer.Result] =
      BlockDiffer.fromBlock(
        getCompBlockchain(blockchain),
        if (withNg) prevBlock else None,
        b,
        None,
        MiningConstraint.Unlimited,
        b.header.generationSignature
      )

    preconditions.foldLeft[Option[Block]](None) { (prevBlock, curBlock) =>
      (for {
        preconditionBlock <- blockWithComputedStateHash(curBlock.block, curBlock.signer, bcu).resultE
        diffResult        <- differ(state, prevBlock, preconditionBlock)
      } yield {
        state.append(
          diffResult.snapshot,
          diffResult.carry,
          diffResult.totalFee,
          reward = None,
          preconditionBlock.header.generationSignature,
          diffResult.computedStateHash,
          preconditionBlock,
          newFinalizedHeight = GenesisBlockHeight,
          generatorSet = Seq.empty
        )
        Some(preconditionBlock)
      }).explicitGet()
    }

    (for {
      checkedBlock <- blockWithComputedStateHash(block.block, block.signer, bcu).resultE
      diffResult   <- differ(state, state.lastBlock, checkedBlock)
    } yield {
      val ngState = NgState(
        checkedBlock,
        diffResult.snapshot,
        diffResult.carry,
        diffResult.totalFee,
        diffResult.computedStateHash,
        fs.preActivatedFeatures.keySet,
        reward = None,
        checkedBlock.header.generationSignature,
        leasesToCancel = Map(),
        finalizationState = FinalizationState.notActivated(checkedBlock)
      )
      assertion(diffResult.snapshot, SnapshotBlockchain(state, ngState))
      state.append(
        diffResult.snapshot,
        diffResult.carry,
        diffResult.totalFee,
        reward = None,
        checkedBlock.header.generationSignature,
        diffResult.computedStateHash,
        checkedBlock,
        newFinalizedHeight = GenesisBlockHeight,
        generatorSet = Seq.empty
      )
      assertion(diffResult.snapshot, state)
    }).explicitGet()
  }

  def assertNgDiffState(preconditions: Seq[BlockWithSigner], block: BlockWithSigner, fs: FunctionalitySettings = TFS.Enabled)(
      assertion: (StateSnapshot, Blockchain) => Unit
  ): Unit =
    assertDiffAndState(preconditions, block, fs, withNg = true)(assertion)

  def assertDiffAndState(preconditions: Seq[BlockWithSigner], block: BlockWithSigner, fs: FunctionalitySettings = TFS.Enabled)(
      assertion: (StateSnapshot, Blockchain) => Unit
  ): Unit =
    assertDiffAndState(preconditions, block, fs, withNg = false)(assertion)

  def assertDiffAndState(fs: FunctionalitySettings)(test: (Seq[Transaction] => Either[ValidationError, Unit]) => Unit): Unit =
    withTestState(fs) { (bcu, state) =>
      def getCompBlockchain(blockchain: Blockchain) = {
        val reward = if (blockchain.height > 0) bcu.computeNextReward else None
        SnapshotBlockchain(blockchain, reward)
      }

      def differ(blockchain: Blockchain, b: Block) =
        BlockDiffer.fromBlock(
          blockchain,
          state.lastBlock,
          b,
          None,
          MiningConstraint.Unlimited,
          b.header.generationSignature
        )

      test { txs =>
        val nextHeight   = state.height + 1
        val isProto      = state.activatedFeatures.get(BlockchainFeatures.BlockV5.id).exists(nextHeight > 1 && Height(nextHeight) >= _)
        val block        = TestBlock.create(txs, if (isProto) Block.ProtoBlockVersion else Block.PlainBlockVersion)
        val checkedBlock = blockWithComputedStateHash(block.block, block.signer, bcu).resultE.explicitGet()

        val blockchain = getCompBlockchain(state)
        for {
          result <- differ(blockchain, checkedBlock)
        } yield state.append(
          result.snapshot,
          result.carry,
          result.totalFee,
          reward = None,
          checkedBlock.header.generationSignature.take(Block.HitSourceLength),
          result.computedStateHash,
          checkedBlock,
          newFinalizedHeight = GenesisBlockHeight,
          generatorSet = Seq.empty
        )
      }
    }

  def assertBalanceInvariant(snapshot: StateSnapshot, db: RocksDBWriter, rewardAndFee: Long = 0): Unit = {
    snapshot.balances.toSeq
      .map {
        case ((`defaultAddress`, Waves), balance) => Waves -> (balance - db.balance(defaultAddress, Waves) - rewardAndFee)
        case ((address, asset), balance)          => asset -> (balance - db.balance(address, asset))
      }
      .groupMap(_._1)(_._2)
      .foreach { case (_, balances) => balances.sum shouldBe 0 }
    snapshot.leaseBalances.foreach { case (address, balance) => balance shouldBe db.leaseBalance(address) }
  }

  def assertLeft(preconditions: Seq[BlockWithSigner], block: BlockWithSigner, fs: FunctionalitySettings = TFS.Enabled)(errorMessage: String): Unit =
    assertDiffEi(preconditions, block, fs)(_ should produce(errorMessage))

  def blockWithComputedStateHash(
      blockWithoutStateHash: Block,
      signer: KeyPair,
      blockchain: BlockchainUpdater & Blockchain
  ): TracedResult[ValidationError, Block] = {
    (if (blockchain.supportsLightNodeBlockFields(blockchain.height + 1)) {
       val compBlockchain =
         SnapshotBlockchain(blockchain, StateSnapshot.empty, blockWithoutStateHash, ByteStr.empty, 0, blockchain.computeNextReward, None)
       val prevStateHash = blockchain.lastStateHash(Some(blockWithoutStateHash.header.reference))
       TracedResult(
         BlockDiffer
           .createInitialBlockSnapshot(
             blockchain,
             blockWithoutStateHash.header.reference,
             blockWithoutStateHash.header.generator.toAddress
           )
       )
         .flatMap { initSnapshot =>
           val initStateHash = BlockDiffer.computeInitialStateHash(compBlockchain, initSnapshot, prevStateHash)

           TxStateSnapshotHashBuilder
             .computeStateHash(
               blockWithoutStateHash.transactionData,
               initStateHash,
               initSnapshot,
               signer,
               blockchain.lastBlockTimestamp,
               blockWithoutStateHash.header.timestamp,
               blockWithoutStateHash.header.challengedHeader.isDefined,
               compBlockchain
             )
             .map(Some(_))
         }
     } else TracedResult(Right(None)))
    .flatMap { stateHash =>
      TracedResult(
        Block.buildAndSign(
          version = blockWithoutStateHash.header.version,
          timestamp = blockWithoutStateHash.header.timestamp,
          reference = blockWithoutStateHash.header.reference,
          baseTarget = blockWithoutStateHash.header.baseTarget,
          generationSignature = blockWithoutStateHash.header.generationSignature,
          txs = blockWithoutStateHash.transactionData,
          featureVotes = blockWithoutStateHash.header.featureVotes,
          rewardVote = blockWithoutStateHash.header.rewardVote,
          signer = signer,
          stateHash = stateHash,
          challengedHeader = None,
          finalizationVoting = None
        )
      )
    }
  }
}

trait WithDomain extends WithState { suite: Suite =>
  val DomainPresets = com.wavesplatform.test.DomainPresets
  import DomainPresets.*

  def domainSettingsWithFS(fs: FunctionalitySettings): WavesSettings =
    DomainPresets.domainSettingsWithFS(fs)

  def withDomain[A](
      settings: WavesSettings =
        DomainPresets.SettingsFromDefaultConfig.addFeatures(BlockchainFeatures.SmartAccounts), // SmartAccounts to allow V2 transfers by default
      balances: Seq[AddrWithBalance] = Seq.empty,
      wrapDB: RocksDB => RocksDB = identity,
      wrapBU: CompleteBlockchainUpdater => CompleteBlockchainUpdater = identity,
      miner: Miner = Miner.StrictDisabledMiner,
      time: TestTime = TestTime()
  )(test: Domain => A): A =
    withRocksDBWriter(settings) { blockchain =>
      var domain: Domain = null
      val bcu = wrapBU(
        new BlockchainUpdaterImpl(
          blockchain,
          settings,
          time,
          BlockchainUpdateTriggers.combined(domain.triggers),
          loadActiveLeases(rdb, _, _),
          miner
        )
      )

      try {
        val wrappedDb = wrapDB(rdb.db)
        assert(wrappedDb.getNativeHandle == rdb.db.getNativeHandle, "wrap function should not create new database instance")
        val wrappedRdb = new RDB(
          wrappedDb,
          rdb.txMetaHandle,
          rdb.txHandle,
          rdb.txSnapshotHandle,
          rdb.apiHandle,
          rdb.dataHistoryHandle,
          rdb.invokeResultsHandle,
          rdb.byHeightHandle,
          rdb.dataCurrentHandle,
          rdb.assetHistoryHandle,
          rdb.orderHistoryHandle,
          Seq.empty
        )
        domain = Domain(wrappedRdb, bcu, blockchain, settings, time)
        val genesis = balances.map { case AddrWithBalance(address, amount) =>
          TxHelpers.genesis(address, amount)
        }
        if (genesis.nonEmpty) {
          domain.appendBlock(
            createGenesisWithStateHash(
              genesis,
              fillStateHash = blockchain.supportsLightNodeBlockFields(),
              Some(settings.blockchainSettings.genesisSettings.initialBaseTarget)
            )
          )
        }
        test(domain)
      } finally {
        domain.utxPool.close()
        bcu.shutdown()
      }
    }

  private val allVersions = DirectiveDictionary[StdLibVersion].all
  private val lastVersion = allVersions.last

  def testDomain(
      balances: Seq[AddrWithBalance] = Nil,
      from: StdLibVersion = V3,
      to: StdLibVersion = lastVersion
  )(assertion: (StdLibVersion, Domain) => Unit): Unit =
    allVersions
      .filter(v => v >= from && v <= to)
      .foreach(v => withDomain(DomainPresets.settingsForRide(v), balances)(assertion(v, _)))

  def createGenesisWithStateHash(txs: Seq[GenesisTransaction], fillStateHash: Boolean, baseTarget: Option[Long] = None): Block = {
    val timestamp = txs.map(_.timestamp).max
    val genesisSettings = GenesisSettings(
      timestamp,
      timestamp,
      txs.map(_.amount.value).sum,
      None,
      txs.map { tx =>
        GenesisTransactionSettings(tx.recipient.toString, tx.amount.value)
      },
      baseTarget.getOrElse(2L),
      60.seconds
    )

    (for {
      txs <- genesisSettings.transactions.toList.map { gts =>
        for {
          address <- Address.fromString(gts.recipient)
          tx      <- GenesisTransaction.create(address, gts.amount, genesisSettings.timestamp)
        } yield tx
      }.sequence
      baseTarget = genesisSettings.initialBaseTarget
      timestamp  = genesisSettings.blockTimestamp
      block <- Block.buildAndSign(
        GenesisBlockVersion,
        timestamp,
        GenesisReference,
        baseTarget,
        GenesisGenerationSignature,
        txs,
        GenesisGenerator,
        Seq.empty,
        rewardVote = -1,
        Option.when(fillStateHash)(TxStateSnapshotHashBuilder.createGenesisStateHash(txs)),
        challengedHeader = None,
        finalizationVoting = None
      )
    } yield block).explicitGet()
  }
}

object WithState {
  case class AddrWithBalance(address: Address, balance: Long = ENOUGH_AMT)

  object AddrWithBalance {
    def enoughBalances(accs: KeyPair*): Seq[AddrWithBalance] =
      accs.map(acc => AddrWithBalance(acc.toAddress))

    implicit def toAddrWithBalance(v: (KeyPair, Long)): AddrWithBalance = AddrWithBalance(v._1.toAddress, v._2)
  }
}
