package com.wavesplatform.database

import com.google.common.primitives.{Ints, Longs, Shorts}
import com.wavesplatform.{Explorer, TestValues}
import com.wavesplatform.account.{Address, KeyPair}
import com.wavesplatform.common.state.ByteStr
import com.wavesplatform.common.utils.EitherExt2.*
import com.wavesplatform.database.RocksDBWriter.{merge3, slice}
import com.wavesplatform.db.WithDomain
import com.wavesplatform.db.WithState.AddrWithBalance
import com.wavesplatform.features.BlockchainFeatures
import com.wavesplatform.history.Domain
import com.wavesplatform.lang.directives.values.{V2, V5}
import com.wavesplatform.lang.v1.compiler.Terms.CONST_BOOLEAN
import com.wavesplatform.lang.v1.compiler.TestCompiler
import com.wavesplatform.settings.{GenesisTransactionSettings, WavesSettings}
import com.wavesplatform.state.TxMeta.Status
import com.wavesplatform.state.Height as H
import com.wavesplatform.test.*
import com.wavesplatform.test.DomainPresets.*
import com.wavesplatform.transaction.TxValidationError.AliasDoesNotExist
import com.wavesplatform.transaction.smart.SetScriptTransaction
import com.wavesplatform.transaction.{Proofs, TxHelpers, TxPositiveAmount}
import org.rocksdb.{ReadOptions, RocksIterator}

import scala.util.{Random, Using}

class RocksDBWriterSpec extends FreeSpec with WithDomain {
  "empty block indexes are absent and can be rolled back" in
    withDomain(RideV6, AddrWithBalance.enoughBalances(TxHelpers.defaultSigner)) { d =>
      d.appendBlock()
      d.appendBlock()
      val height = H(d.solidStateHeight)
      d.rdb.has(Keys.issuedAssets(height)) shouldBe false
      d.rdb.has(Keys.updatedAssets(height)) shouldBe false
      d.rdb.has(Keys.sponsorshipAssets(height)) shouldBe false
      d.rdb.has(Keys.generatorBalances(height)) shouldBe false
      d.rdb.get(Keys.issuedAssets(height)) shouldBe empty
      d.rollbackTo(height.toInt - 1)
      d.solidStateHeight shouldBe height.toInt - 1
    }

  "batch transaction lookup preserves missing positions and duplicate IDs" in
    withDomain(RideV6, AddrWithBalance.enoughBalances(TxHelpers.defaultSigner)) { d =>
      val tx = TxHelpers.transfer(to = TxHelpers.secondAddress, amount = 100)
      d.appendBlock(tx)
      d.appendBlock()
      val missing = ByteStr(Array.fill(32)(1.toByte))
      val ids     = Seq(missing, tx.id(), missing, tx.id(), missing)
      d.rocksDBWriter.transactionInfos(ids) shouldBe ids.map(d.rocksDBWriter.transactionInfo)
      d.rocksDBWriter.transactionInfos(Seq(missing)) shouldBe Seq(None)
      d.rocksDBWriter.transactionInfos(Nil) shouldBe empty
    }

  "order fills archive the previous version only when replaced and survive rollback" in
    withDomain(RideV6, AddrWithBalance.enoughBalances(TxHelpers.defaultSigner)) { d =>
      import com.wavesplatform.transaction.Asset.Waves
      import com.wavesplatform.transaction.assets.exchange.OrderType

      val issue = TxHelpers.issue(amount = 100, decimals = 8)
      d.appendBlock(issue)
      def order(side: OrderType) = TxHelpers.order(side, issue.asset, Waves, amount = 5, price = 1.waves, fee = 5)
      val buy                    = order(OrderType.BUY)
      val sell                   = order(OrderType.SELL)
      def fill                   = TxHelpers.exchange(buy, sell, price = 1.waves)
      val current                = Keys.filledVolumeAndFee(buy.id())
      def archive(h: Int)        = Keys.previousOrderFill(buy.id(), H(h))

      d.appendBlock(fill, fill)
      d.appendBlock(fill)
      d.rdb.get(current) shouldBe CurrentVolumeAndFee(2, 2, H(3), H(0))
      d.rdb.get(archive(3)) shouldBe None
      d.appendBlock(fill)
      d.appendBlock()
      d.rdb.get(archive(4)) shouldBe Some(VolumeAndFeeNode(2, 2, H(0)))
      d.rdb.get(archive(5)) shouldBe Some(VolumeAndFeeNode(3, 3, H(3)))
      d.rollbackTo(3)
      d.rdb.get(current) shouldBe CurrentVolumeAndFee(2, 2, H(3), H(0))
      d.rdb.get(archive(4)) shouldBe None
      d.rdb.get(archive(5)) shouldBe None
      d.rollbackTo(2)
      d.rdb.has(current) shouldBe false
    }

  "historical distribution includes former holders and rollback removes new holders" in
    withDomain(RideV6, AddrWithBalance.enoughBalances(TxHelpers.defaultSigner)) { d =>
      import monix.execution.Scheduler.Implicits.global
      val issuer    = TxHelpers.defaultSigner.toAddress
      val recipient = TxHelpers.secondAddress
      val issue     = TxHelpers.issue(amount = 100)
      d.appendBlock(issue)
      d.appendBlock(TxHelpers.transfer(amount = 40, asset = issue.asset))
      d.appendBlock(TxHelpers.transfer(amount = 60, asset = issue.asset))
      d.appendBlock()
      def distribution(h: Int, after: Option[Address] = None) =
        d.assetsApi.assetDistribution(issue.asset, h, after).toListL.runSyncUnsafe().toMap

      distribution(2) shouldBe Map(issuer -> 100L)
      distribution(3) shouldBe Map(issuer -> 60L, recipient -> 40L)
      distribution(3, Some(issuer)) shouldBe Map(recipient -> 40L)
      distribution(4) shouldBe Map(recipient -> 100L)
      val aid = getAddressId(d, recipient)
      d.rdb.has(Keys.assetHolder(issue.asset, aid)) shouldBe true
      d.rdb.readOnly { resource =>
        val beforeRollback = BalanceDistribution.iterator(resource, issue.asset, 3, None)
        d.rollbackTo(2)
        beforeRollback.toMap shouldBe Map(issuer -> 60L, recipient -> 40L)
      }
      d.rdb.has(Keys.assetHolder(issue.asset, aid)) shouldBe false
      d.rdb.has(Keys.assetBalanceAt(aid, issue.asset, H(3))) shouldBe false
      distribution(2) shouldBe Map(issuer -> 100L)
    }

  "account data streams and point reads use data-current after rollback" in
    withDomain(RideV6, AddrWithBalance.enoughBalances(TxHelpers.defaultSigner)) { d =>
      import com.wavesplatform.state.IntegerDataEntry
      import monix.execution.Scheduler.Implicits.global
      val signer         = TxHelpers.defaultSigner
      val address        = signer.toAddress
      def write(n: Long) = TxHelpers.data(signer, Seq(IntegerDataEntry("counter", n)))
      d.appendBlock(write(1))
      d.appendBlock(write(2))
      d.appendBlock()
      val key = Keys.data(getAddressId(d, address), "counter")
      d.rdb.db.get(key.keyBytes) shouldBe null
      d.rdb.get(key).entry shouldBe IntegerDataEntry("counter", 2)
      d.rollbackTo(2)
      d.rocksDBWriter.hasData(address) shouldBe true
      d.rdb.get(key).entry shouldBe IntegerDataEntry("counter", 1)
      d.accountsApi.dataStream(address, None).toListL.runSyncUnsafe() shouldBe List(IntegerDataEntry("counter", 1))
    }

  "balanceSnapshots" - {
    "follow appends and rollbacks" in withDomain(RideV6, AddrWithBalance.enoughBalances(TxHelpers.defaultSigner)) { d =>
      val recipient = TxHelpers.secondAddress
      // Only persisted blocks are visible to the writer, so every block is followed by a key block.
      def append(amount: Long): Unit = {
        d.appendBlock(TxHelpers.transfer(to = recipient, amount = amount))
        d.appendKeyBlock()
      }
      def latest(to: Option[ByteStr] = None) = d.rocksDBWriter.balanceSnapshots(recipient, 1, to).maxBy(_.height).regularBalance

      append(1.waves)
      val firstId = d.rocksDBWriter.lastBlockId.get
      latest() shouldBe 1.waves

      append(2.waves)
      val secondHeight = d.rocksDBWriter.height
      latest() shouldBe 3.waves
      latest(Some(firstId)) shouldBe 1.waves

      d.rollbackTo(firstId)
      latest() shouldBe 1.waves

      // Back to the same height with other blocks: what was cached for the discarded ones must not be returned.
      append(5.waves)
      d.appendKeyBlock()
      d.rocksDBWriter.height shouldBe secondHeight
      latest() shouldBe 6.waves
    }
  }

  "Slice" - {
    "drops tail" in {
      slice(H.seq(10, 7, 4), H(7), H(10)) shouldEqual H.seq(10, 7)
    }
    "drops head" in {
      slice(H.seq(10, 7, 4), H(4), H(8)) shouldEqual H.seq(7, 4)
    }
    "includes Genesis" in {
      slice(H.seq(10, 7), H(5), H(11)) shouldEqual H.seq(10, 7, 1)
    }
    "with zero" in {
      slice(H.seq(10, 7, 0), H(5), H(11)) shouldEqual H.seq(10, 7, 0)
    }
  }
  "Merge" - {
    "correctly joins height ranges" in {
      merge3(H.seq(15, 12, 3), H.seq(12, 5), H.seq(3, 1)) shouldEqual Seq(H.tuple(15, 12, 3), H.tuple(12, 12, 3), H.tuple(3, 5, 3), H.tuple(3, 5, 1))
      merge3(H.seq(12, 5), H.seq(15, 12, 3), H.seq(9, 6)) shouldEqual Seq(H.tuple(12, 15, 9), H.tuple(12, 12, 9), H.tuple(5, 3, 9), H.tuple(5, 3, 6))
      merge3(H.seq(8, 4), H.seq(8, 4), H.seq(1)) shouldEqual Seq(H.tuple(8, 8, 1), H.tuple(4, 4, 1))
    }

    "zeroes" in {
      merge3(H.seq(1), H.seq(0), H.seq(0)) shouldEqual Seq(H.tuple(1, 0, 0))
      merge3(H.seq(0), H.seq(0), H.seq(0)) shouldEqual Seq(H.tuple(0, 0, 0))
      merge3(H.seq(0), H.seq(2), H.seq(0)) shouldEqual Seq(H.tuple(0, 2, 0))
      merge3(H.seq(4, 2, 1), H.seq(0), H.seq(0)) shouldEqual Seq(H.tuple(4, 0, 0), H.tuple(2, 0, 0), H.tuple(1, 0, 0))
      merge3(H.seq(4, 2, 1), H.seq(0), H.seq(6, 4, 2)) shouldEqual Seq(H.tuple(4, 0, 6), H.tuple(4, 0, 4), H.tuple(2, 0, 2), H.tuple(1, 0, 2))
    }

    "one sequence longer than others, exhausted sequences keep head steady" in {
      merge3(H.seq(9, 8), H.seq(3), H.seq(2)) shouldBe Seq(H.tuple(9, 3, 2), H.tuple(8, 3, 2))
    }

    "all heads equal but only some have tails" in {
      merge3(H.seq(5, 4), H.seq(5), H.seq(5, 1)) shouldBe Seq(H.tuple(5, 5, 5), H.tuple(4, 5, 1))
    }

    "strictly descending and all tails exhausted at different times" in {
      merge3(H.seq(4, 2, 1), H.seq(6, 3), H.seq(5)) shouldBe Seq(H.tuple(4, 6, 5), H.tuple(4, 3, 5), H.tuple(2, 3, 5), H.tuple(1, 3, 5))
    }
  }

  val scriptOwner: KeyPair = TxHelpers.signer(1010)

  "caches are properly updated so that hasScript works as expected" in withDomain(
    DomainPresets.ScriptsAndSponsorship,
    Seq(AddrWithBalance(scriptOwner.toAddress, 100.waves))
  ) { d =>
    d.blockchain.hasAccountScript(scriptOwner.toAddress) shouldBe false

    val setScript = TxHelpers.setScript(
      scriptOwner,
      TestCompiler(V2).compileExpression("""{-# STDLIB_VERSION 2 #-}
                                           |{-# CONTENT_TYPE EXPRESSION #-}
                                           |{-# SCRIPT_TYPE ACCOUNT #-}
                                           |true""".stripMargin),
      0.01.waves
    )
    d.appendBlock(setScript)
    // check liquid block
    d.blockchain.hasAccountScript(scriptOwner.toAddress) shouldBe true
    d.appendBlock()
    // check if caches are updated when storing a block
    d.blockchain.hasAccountScript(scriptOwner.toAddress) shouldBe true

    // removing account script
    d.appendBlock(
      SetScriptTransaction
        .create(1.toByte, scriptOwner.publicKey, None, 0.014.waves, ntpNow, Proofs.empty)
        .map(_.signWith(scriptOwner.privateKey))
        .explicitGet()
    )
    d.blockchain.hasAccountScript(scriptOwner.toAddress) shouldBe false

    d.appendBlock()
    // check if caches are updated when storing a block
    d.blockchain.hasAccountScript(scriptOwner.toAddress) shouldBe false

    d.rollbackTo(3)
    // check if caches are updated during rollback
    d.blockchain.hasAccountScript(scriptOwner.toAddress) shouldBe true

    d.rollbackTo(1)
    // check if caches are updated during rollback
    d.blockchain.hasAccountScript(scriptOwner.toAddress) shouldBe false
  }

  private val settingsWithGenesis: WavesSettings = DomainPresets.NG.setFeaturesHeight(BlockchainFeatures.BlockReward -> 2)
  private val genesisBalance: Long               = 10 * 100.waves

  "wavesAmount includes genesis transactions" in withDomain(
    settingsWithGenesis.copy(blockchainSettings =
      settingsWithGenesis.blockchainSettings.copy(
        genesisSettings = settingsWithGenesis.blockchainSettings.genesisSettings.copy(
          initialBalance = genesisBalance,
          signature = None,
          transactions = (1 to 10).map(_ => GenesisTransactionSettings(TxHelpers.address(1000 + 1).toString, 100.waves))
        )
      )
    )
  ) { d =>
    d.blockchain.wavesAmount(1) shouldBe genesisBalance
  }

  "readTransaction" - {
    val invoker = TxHelpers.signer(1002)
    val dapp    = TxHelpers.signer(1003)
    "reads correct failed transactions" in withDomain(
      DomainPresets.RideV5,
      Seq(AddrWithBalance(invoker.toAddress, 100.waves), AddrWithBalance(dapp.toAddress, 100.waves))
    ) { d =>
      val successfulInvoke = TxHelpers.invoke(dapp.toAddress, Some("foo"), Seq(CONST_BOOLEAN(true)), invoker = invoker)
      val failedInvoke     = TxHelpers.invoke(dapp.toAddress, Some("foo"), Seq(CONST_BOOLEAN(false)), invoker = invoker)
      d.appendBlock(
        TxHelpers.setScript(
          dapp,
          TestCompiler(V5).compileContract("""{-# STDLIB_VERSION 5 #-}
                                             |{-# CONTENT_TYPE DAPP #-}
                                             |{-# SCRIPT_TYPE ACCOUNT #-}
                                             |@Callable(i)
                                             |func foo(override: Boolean) = {
                                             |  if (sigVerify(base58'', base58'', base58'') ||
                                             |    sigVerify(base58'', base58'', base58'') ||
                                             |    sigVerify(base58'', base58'', base58'') ||
                                             |    sigVerify(base58'', base58'', base58'') ||
                                             |    sigVerify(base58'', base58'', base58'') ||
                                             |    override) then [] else throw("error")
                                             |}
                                             |""".stripMargin),
          fee = 0.01.waves
        ),
        successfulInvoke,
        failedInvoke
      )

      d.blockchain.transactionMeta(successfulInvoke.id()).map(_.status == Status.Succeeded) shouldBe Some(true)
      d.blockchain.transactionMeta(failedInvoke.id()).map(_.status == Status.Succeeded) shouldBe Some(false)

      d.appendBlock()

      d.blockchain.transactionMeta(successfulInvoke.id()).map(_.status == Status.Succeeded) shouldBe Some(true)
      d.blockchain.transactionMeta(failedInvoke.id()).map(_.status == Status.Succeeded) shouldBe Some(false)
    }
  }

  val aliasOwner: KeyPair = TxHelpers.signer(1001)
  "alias cache" in withDomain(DomainPresets.ScriptsAndSponsorship, Seq(AddrWithBalance(aliasOwner.toAddress, 200.waves))) { d =>
    val createAlias = TxHelpers.createAlias("foobar", aliasOwner, 0.001.waves)

    d.blockchain.resolveAlias(createAlias.alias) shouldEqual Left(AliasDoesNotExist(createAlias.alias))

    d.appendBlock(createAlias)
    // check liquid block
    d.blockchain.resolveAlias(createAlias.alias) shouldEqual Right(aliasOwner.toAddress)

    d.appendBlock()
    // check if caches are updated when storing a block
    d.blockchain.resolveAlias(createAlias.alias) shouldEqual Right(aliasOwner.toAddress)

    d.rollbackTo(1)
    // check if caches are updated after rollback
    d.blockchain.resolveAlias(createAlias.alias) shouldEqual Left(AliasDoesNotExist(createAlias.alias))
  }

  "cleanup" - {
    val settings = {
      val s = DomainPresets.RideV6
      s.copy(dbSettings = s.dbSettings.copy(maxRollbackDepth = 4, cleanupInterval = Some(4)))
    }

    val alice        = TxHelpers.signer(1)
    val aliceAddress = alice.toAddress

    val bob        = TxHelpers.signer(2)
    val bobAddress = bob.toAddress

    val carl        = TxHelpers.signer(3)
    val carlAddress = carl.toAddress

    val userAddresses  = Seq(aliceAddress, bobAddress, carlAddress)
    val minerAddresses = Seq(TxHelpers.defaultAddress)
    val allAddresses   = userAddresses ++ minerAddresses

    def transferWavesTx = TxHelpers.massTransfer(
      to = Seq(
        aliceAddress -> 100.waves,
        bobAddress   -> 100.waves
      ),
      fee = 1.waves
    )

    val issueTx         = TxHelpers.issue(issuer = alice, amount = 100)
    def transferAssetTx = TxHelpers.transfer(from = alice, to = carlAddress, asset = issueTx.asset, amount = 1)

    val dataKey   = "test"
    val dataTxFee = TxPositiveAmount.unsafeFrom(TestValues.fee)
    def dataTx    = TxHelpers.dataSingle(account = bob, key = dataKey, value = Random.nextInt().toString, fee = dataTxFee.value)

    "doesn't delete if disabled" in withDomain(
      settings.copy(dbSettings = settings.dbSettings.copy(cleanupInterval = None)),
      Seq(AddrWithBalance(TxHelpers.defaultSigner.toAddress))
    ) { d =>
      d.appendBlock(transferWavesTx, issueTx, transferAssetTx, dataTx)
      (3 to 10).foreach(_ => d.appendBlock())
      d.blockchain.height shouldBe 10

      d.rdb.get(Keys.lastCleanupHeight) shouldBe H(0)
      withClue("All data exists: ") {
        checkHistoricalDataOnlySinceHeight(d, allAddresses, 1)
      }
    }

    "doesn't delete sole data" in withDomain(settings, Seq(AddrWithBalance(TxHelpers.defaultSigner.toAddress))) { d =>
      d.appendBlock(transferWavesTx, issueTx, transferAssetTx, dataTx) // Last user data
      d.blockchain.height shouldBe 2

      (3 to 11).foreach(_ => d.appendBlock())
      d.blockchain.height shouldBe 11

      d.rdb.get(Keys.lastCleanupHeight) shouldBe H(4)
      withClue("No data before: ") {
        checkHistoricalDataOnlySinceHeight(d, userAddresses, 2)
        checkHistoricalDataOnlySinceHeight(d, minerAddresses, 4) // Updated on each height
      }
    }

    "deletes old data and doesn't delete recent data" in withDomain(settings, Seq(AddrWithBalance(TxHelpers.defaultSigner.toAddress))) { d =>
      d.appendBlock(transferWavesTx, issueTx, transferAssetTx, dataTx)

      d.appendBlock()

      d.appendBlock(
        transferWavesTx,
        transferAssetTx,
        dataTx
      ) // Last user data
      d.blockchain.height shouldBe 4

      (5 to 11).foreach(_ => d.appendBlock())
      d.blockchain.height shouldBe 11

      d.rdb.get(Keys.lastCleanupHeight) shouldBe H(4)
      withClue("No data before: ") {
        checkHistoricalDataOnlySinceHeight(d, allAddresses, 4)
      }
    }

    "history diagnostics tolerate pruned predecessors but detect missing retained nodes" in
      withDomain(settings, Seq(AddrWithBalance(TxHelpers.defaultAddress))) { d =>
        d.appendBlock(transferWavesTx, issueTx, transferAssetTx, dataTx)
        d.appendBlock()
        d.appendBlock(transferAssetTx, dataTx)
        d.appendBlock(transferAssetTx, dataTx)
        (6 to 11).foreach(_ => d.appendBlock())
        d.rdb.get(Keys.lastCleanupHeight) shouldBe H(4)
        Explorer.checkDataHistory(d.rdb)(message => fail(message))
        Explorer.checkAssetBalanceHistory(d.rdb)(message => fail(message))

        d.rdb.readWrite { rw =>
          rw.delete(Keys.dataAt(getAddressId(d, bobAddress), dataKey)(H(4)))
          rw.delete(Keys.assetBalanceAt(getAddressId(d, aliceAddress), issueTx.asset, H(4)))
        }
        val dataWarnings  = Seq.newBuilder[String]
        val assetWarnings = Seq.newBuilder[String]
        Explorer.checkDataHistory(d.rdb)(dataWarnings += _)
        Explorer.checkAssetBalanceHistory(d.rdb)(assetWarnings += _)
        dataWarnings.result() should have size 1
        assetWarnings.result() should have size 1
      }

    "deletes old data from previous intervals" in withDomain(settings, Seq(AddrWithBalance(TxHelpers.defaultSigner.toAddress))) { d =>
      (2 to 3).foreach(_ => d.appendBlock())

      d.appendBlock(
        transferWavesTx,
        issueTx,
        transferAssetTx,
        dataTx
      )
      d.blockchain.height shouldBe 4

      d.appendBlock()

      d.appendBlock(
        transferWavesTx,
        transferAssetTx,
        dataTx
      ) // Last user data
      d.blockchain.height shouldBe 6

      (7 to 15).foreach(_ => d.appendBlock())
      d.blockchain.height shouldBe 15

      d.rdb.get(Keys.lastCleanupHeight) shouldBe H(8)
      withClue("No data before: ") {
        checkHistoricalDataOnlySinceHeight(d, userAddresses, 6)
        checkHistoricalDataOnlySinceHeight(d, minerAddresses, 8) // Updated on each height
      }
    }

    "doesn't affect other sequences" in {
      def appendBlocks(d: Domain): Unit = {
        (2 to 3).foreach(_ => d.appendBlock())
        d.appendBlock(transferWavesTx, issueTx, transferAssetTx, dataTx)

        d.appendBlock()
        d.appendBlock(transferWavesTx, transferAssetTx, dataTx)

        (7 to 14).foreach(_ => d.appendBlock())
      }

      var nonHistoricalKeysWithoutCleanup: CollectedKeys = Vector.empty
      withDomain(
        settings.copy(dbSettings = settings.dbSettings.copy(cleanupInterval = None)),
        Seq(AddrWithBalance(TxHelpers.defaultSigner.toAddress))
      ) { d =>
        appendBlocks(d)
        nonHistoricalKeysWithoutCleanup = collectNonHistoricalKeys(d)
      }

      withDomain(settings, Seq(AddrWithBalance(TxHelpers.defaultSigner.toAddress))) { d =>
        appendBlocks(d)
        val nonHistoricalKeys = collectNonHistoricalKeys(d)
        nonHistoricalKeys should contain theSameElementsInOrderAs nonHistoricalKeysWithoutCleanup
      }
    }

    "balanceAtHeight returns correct values" in {
      val richAccount = TxHelpers.signer(1001)
      val account1    = TxHelpers.signer(1002)
      val account2    = TxHelpers.signer(1003)
      withDomain(DomainPresets.TransactionStateSnapshot, Seq(AddrWithBalance(richAccount.toAddress, 10_000.waves))) { d =>
        val issueTx = TxHelpers.issue(richAccount, amount = 10000, decimals = 2.toByte, name = "IA01")
        d.appendBlock(issueTx)
        (1 to 3).foreach(_ => d.appendBlock())
        d.blockchain.height shouldBe 5

        d.appendBlock(TxHelpers.transfer(richAccount, account1.toAddress, 10.waves))
        d.appendBlock(TxHelpers.transfer(richAccount, account1.toAddress, 100, asset = issueTx.asset))
        d.appendBlock()
        d.appendBlock(TxHelpers.transfer(richAccount, account1.toAddress, 1.waves))
        d.appendBlock(TxHelpers.transfer(richAccount, account1.toAddress, 500, asset = issueTx.asset))
        d.blockchain.height shouldBe 10

        d.blockchain.balanceAtHeight(account1.toAddress, 10) shouldBe Some(9 -> 11.waves)
        d.blockchain.balanceAtHeight(account1.toAddress, 9) shouldBe Some(9 -> 11.waves)
        d.blockchain.balanceAtHeight(account1.toAddress, 8) shouldBe Some(6 -> 10.waves)
        d.blockchain.balanceAtHeight(account1.toAddress, 6) shouldBe Some(6 -> 10.waves)
        d.blockchain.balanceAtHeight(account1.toAddress, 5) shouldBe None

        d.blockchain.balanceAtHeight(account1.toAddress, 10, issueTx.asset) shouldBe Some(10 -> 600)
        d.blockchain.balanceAtHeight(account1.toAddress, 9, issueTx.asset) shouldBe Some(7 -> 100)
        d.blockchain.balanceAtHeight(account1.toAddress, 8, issueTx.asset) shouldBe Some(7 -> 100)
        d.blockchain.balanceAtHeight(account1.toAddress, 6, issueTx.asset) shouldBe None

        d.appendBlock(TxHelpers.transfer(richAccount, account2.toAddress, 20.waves))
        d.appendBlock(TxHelpers.transfer(richAccount, account2.toAddress, 700, issueTx.asset))

        d.blockchain.balanceAtHeight(account2.toAddress, 12) shouldBe Some(11 -> 20.waves)
        d.blockchain.balanceAtHeight(account2.toAddress, 11) shouldBe Some(11 -> 20.waves)
        d.blockchain.balanceAtHeight(account2.toAddress, 10) shouldBe None

        d.blockchain.balanceAtHeight(account2.toAddress, 12, issueTx.asset) shouldBe Some(12 -> 700)
        d.blockchain.balanceAtHeight(account2.toAddress, 11, issueTx.asset) shouldBe None
      }
    }
  }

  private val HistoricalKeyTags = Seq(
    KeyTag.ChangedWavesBalances,
    KeyTag.WavesBalanceHistory,
    KeyTag.AssetBalanceHistory,
    KeyTag.DataHistory,
    KeyTag.ChangedAddresses
  )

  private type CollectedKeys = Vector[(ByteStr, String)]
  private def collectNonHistoricalKeys(d: Domain): CollectedKeys = {
    var xs: CollectedKeys = Vector.empty
    withGlobalIterator(d.rdb) { iter =>
      iter.seekToFirst()
      while (iter.isValid) {
        val k = iter.key()
        if (
          !(HistoricalKeyTags.exists(kt => k.startsWith(kt.prefixBytes)) || k
            .startsWith(KeyTag.HeightOf.prefixBytes) || k.startsWith(KeyTag.LastCleanupHeight.prefixBytes))
        ) {
          val description = KeyTag.fromOrdinal(Shorts.fromByteArray(k)).toString
          xs = xs.appended(ByteStr(k) -> description)
        }
        iter.next()
      }
    }
    xs
  }

  private def checkHistoricalDataOnlySinceHeight(d: Domain, addresses: Seq[Address], sinceHeight: Int): Unit = {
    val addressIds = addresses.map(getAddressId(d, _))
    HistoricalKeyTags.foreach { keyTag =>
      withClue(s"$keyTag:") {
        d.rdb.iterateOver(keyTag) { e =>
          val (affectedHeight, affectedAddressIds) = getHeightAndAddressIds(keyTag, e)
          if (affectedAddressIds.exists(addressIds.contains)) {
            withClue(s"$addresses: ") {
              affectedHeight should be >= sinceHeight
            }
          }
        }
      }
    }
  }

  private def getHeightAndAddressIds(tag: KeyTag, bytes: DBEntry): (Int, Seq[AddressId]) = {
    val (heightBytes, addresses) = tag match {
      case KeyTag.ChangedAddresses | KeyTag.ChangedWavesBalances =>
        (
          bytes.getKey.drop(Shorts.BYTES),
          readAddressIds(bytes.getValue)
        )

      case KeyTag.AssetBalanceHistory =>
        (bytes.getKey.drop(Shorts.BYTES), Seq(AddressId.fromByteArray(bytes.getKey.takeRight(Longs.BYTES))))

      case KeyTag.WavesBalanceHistory =>
        (
          bytes.getKey.takeRight(Ints.BYTES),
          Seq(AddressId.fromByteArray(bytes.getKey.dropRight(Ints.BYTES).takeRight(Longs.BYTES)))
        )

      case KeyTag.DataHistory =>
        (
          bytes.getKey.slice(Shorts.BYTES, Shorts.BYTES + Ints.BYTES),
          Seq(AddressId.fromByteArray(bytes.getKey.slice(Shorts.BYTES + Ints.BYTES, Shorts.BYTES + Ints.BYTES + Longs.BYTES)))
        )

      case _ => throw new IllegalArgumentException(s"$tag")
    }

    (Ints.fromByteArray(heightBytes), addresses)
  }

  private def getAddressId(d: Domain, address: Address): AddressId =
    d.rdb.get(Keys.addressId(address)).getOrElse(throw new RuntimeException(s"Can't find address id for $address"))

  private def withGlobalIterator(rdb: RDB)(f: RocksIterator => Unit): Unit = {
    Using(new ReadOptions().setTotalOrderSeek(true)) { ro =>
      Using(rdb.db.newIterator(ro))(f).get
    }.get
  }
}
