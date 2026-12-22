package com.wavesplatform.state.diffs.ci

import com.wavesplatform.account.{Address, KeyPair}
import com.wavesplatform.common.state.ByteStr
import com.wavesplatform.common.utils.EitherExt2.*
import com.wavesplatform.crypto.{DcapCollateralMetadata, P256Curve, Sha256}
import com.wavesplatform.crypto.dcap.{DcapIssuer, DcapQuote, DstackMrConfig, TdxQuoteVerifier}
import com.wavesplatform.features.BlockchainFeatures
import com.wavesplatform.db.WithDomain
import com.wavesplatform.history.Domain
import com.wavesplatform.settings.WavesSettings
import com.wavesplatform.lang.directives.values.{V9, V10}
import com.wavesplatform.lang.v1.ContractLimits
import com.wavesplatform.lang.v1.compiler.Terms.{ARR, CONST_BYTESTR, CONST_LONG, CONST_STRING, EXPR}
import com.wavesplatform.lang.script.Script
import com.wavesplatform.lang.v1.compiler.TestCompiler
import com.wavesplatform.state.{BinaryDataEntry, BooleanDataEntry, DataEntry, EmptyDataEntry}
import com.wavesplatform.test.*
import com.wavesplatform.test.DomainPresets.WavesSettingsOps
import com.wavesplatform.transaction.Asset
import com.wavesplatform.transaction.Asset.{IssuedAsset, Waves}
import com.wavesplatform.transaction.TxHelpers.*
import com.wavesplatform.transaction.smart.InvokeScriptTransaction.Payment
import com.wavesplatform.transaction.validation.impl.DataTxValidator

import java.io.ByteArrayInputStream
import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets.UTF_8
import java.security.{KeyFactory, KeyPairGenerator, PrivateKey, Signature}
import java.security.cert.{CertificateFactory, X509CRL}
import java.security.spec.PKCS8EncodedKeySpec
import java.time.Instant
import java.util.HexFormat
import scala.util.Using

class CollateralRegistrationTest extends FreeSpec with WithDomain {
  private def fixture(name: String): Array[Byte] =
    Using.resource(getClass.getResourceAsStream(s"/com/wavesplatform/lang/$name"))(_.readAllBytes())

  private val crl    = ByteStr(fixture("IntelSGXRootCA.der"))
  private val on     = Instant.parse("2026-01-27T00:00:00Z").toEpochMilli
  private val expiry = Instant.parse("2026-04-03T11:21:57Z").toEpochMilli

  private def hearthFixture(name: String): ByteStr =
    ByteStr(Using.resource(getClass.getResourceAsStream(s"/hearth/$name"))(_.readAllBytes()))

  // These captured v4 quotes have a 32-byte auth field, one PEM terminator and 70 spare buffer bytes.
  private def canonicalV4(raw: ByteStr): ByteStr = {
    val quote = raw.arr.dropRight(71)
    val buf   = ByteBuffer.wrap(quote).order(java.nio.ByteOrder.LITTLE_ENDIAN)
    raw.arr.takeRight(71) shouldBe new Array[Byte](71)
    for (offset <- Seq(632, 766, 1254)) {
      buf.getInt(offset) shouldBe quote.length - offset - 4 + 1
      buf.putInt(offset, buf.getInt(offset) - 1)
    }
    ByteStr(quote)
  }

  private val registrySource =
    Using.resource(getClass.getResourceAsStream("/hearth/collateral.ride"))(stream => new String(stream.readAllBytes(), UTF_8))
  private val registry = TestCompiler(V10).compileContract(registrySource)

  private def text(value: String)              = CONST_STRING(value).explicitGet()
  private def bytes(value: ByteStr)            = CONST_BYTESTR(value).explicitGet()
  private def signerId(cert: ByteStr): ByteStr = ByteStr(Sha256.hash(cert.arr))
  private def hex(value: ByteStr): String      = HexFormat.of().formatHex(value.arr)
  private def fromHex(value: String): ByteStr  = ByteStr(HexFormat.of().parseHex(value))

  private def pckIssuerId(cert: ByteStr, root: ByteStr, rootCrl: ByteStr, timestamp: Long): ByteStr =
    ByteStr(Sha256.hash(P256Curve.validateCertChainOffline(Seq(cert.arr, root.arr), Seq(rootCrl.arr), timestamp).explicitGet()))

  private def rootUpdate(crl: ByteStr, timestamp: Long) =
    crlUpdate("registerRootCrl", Seq.empty, crl, timestamp)

  private def issuerUpdate(role: String, cert: ByteStr, timestamp: Long) =
    invoke(secondAddress, Some("registerIssuer"), Seq(text(role), bytes(cert)), timestamp = timestamp)

  private def pckCrlUpdate(role: String, id: ByteStr, crl: ByteStr, timestamp: Long) =
    crlUpdate("registerPckCrl", Seq(text(role), bytes(id)), crl, timestamp)

  private def crlUpload(crl: ByteStr, timestamp: Long) =
    data(defaultSigner, Seq(BinaryDataEntry("crl", crl)), fee = 0.04.waves, version = 2, timestamp = timestamp)

  private def crlInvoke(name: String, args: Seq[EXPR], part: Int, timestamp: Long) =
    invoke(secondAddress, Some(name), args ++ Seq(text(defaultAddress.toString), text("crl"), CONST_LONG(part.toLong)), timestamp = timestamp)

  private def crlUpdate(name: String, args: Seq[EXPR], crl: ByteStr, timestamp: Long) =
    Seq(crlUpload(crl, timestamp), crlInvoke(name, args, -1, timestamp))

  private def signedUpdate(kind: Long, dataKey: String, cert: ByteStr, signature: ByteStr, timestamp: Long) =
    invoke(
      secondAddress,
      Some("registerSignedCollateral"),
      Seq(CONST_LONG(kind), text(defaultAddress.toString), text(dataKey), bytes(signerId(cert)), bytes(signature)),
      timestamp = timestamp
    )

  // The copy the private node image ships; the real Intel chains below only validate against the real root.
  private val intelRoot       = hearthFixture("intel-root.der")
  private val devnetDoc        = hearthFixture("devnet/mr-config.json")

  private def policyList(values: Seq[ByteStr]) = ARR(values.map(bytes).toVector, limited = true).explicitGet()

  private def osMeasurement(report: DcapQuote.Td10ReportBody): ByteStr =
    ByteStr(Sha256.hash(report.mrTd.arr ++ report.rtmr0.arr ++ report.rtmr1.arr ++ report.rtmr2.arr))

  private def configId(doc: ByteStr): Array[Byte] =
    Array(3.toByte) ++ Sha256.hash("dstack-mr-config-v3:".getBytes(UTF_8) ++ Array(0.toByte) ++ doc.arr) ++ new Array[Byte](15)

  private def updatePolicy(os: Seq[ByteStr], compose: Seq[ByteStr], kms: Seq[ByteStr], timestamp: Long, sender: KeyPair = secondSigner) =
    invoke(secondAddress, Some("updateBoostPolicy"), Seq(policyList(os), policyList(compose), policyList(kms)),
      invoker = sender, timestamp = timestamp)

  private def setup(
      root: ByteStr,
      timestamp: Long,
      os: Seq[ByteStr] = Nil,
      supply: Long = 1000L,
      recipient: Address = defaultAddress,
      sender: KeyPair = secondSigner
  ) =
    invoke(
      secondAddress,
      Some("setup"),
      Seq(bytes(root), policyList(os), policyList(Nil), policyList(Nil), CONST_LONG(supply), text(recipient.toString)),
      invoker = sender,
      fee = 1.01.waves,
      timestamp = timestamp
    )

  // Installs the registry and sets it up with the given trust anchor in one block.
  private def deploy(d: Domain, timestamp: Long, root: ByteStr = intelRoot, os: Seq[ByteStr] = Nil, script: Script = registry): Unit =
    d.appendAndAssertSucceed(setScript(secondSigner, script, fee = 0.05.waves, timestamp = timestamp), setup(root, timestamp, os))

  private val periodLength  = 32
  private val boostSettings = DomainPresets.settingsForRide(V10).configure(_.copy(generationPeriodLength = periodLength))

  private class Ledger(d: Domain, val clients: Seq[KeyPair], supply: Long, preSignedKey: Option[ByteStr], registerFirstPeriod: Boolean) {
    val operator        = defaultSigner
    val beneficiary     = signer(3)
    private val enclave = KeyPairGenerator.getInstance("Ed25519").generateKeyPair()
    val enclaveKey      = preSignedKey.getOrElse(ByteStr(enclave.getPublic.getEncoded.takeRight(32)))
    d.commitForNextPeriod(defaultSigner, beneficiary)
    val firstPeriod      = d.nextBlockPeriod.next.start.toInt.toLong
    val nextPeriod       = firstPeriod + periodLength
    val withdrawalPeriod = nextPeriod + periodLength
    val operatorText     = text(operator.toAddress.toString)

    def timestamp: Long = d.lastBlock.header.timestamp

    def call(name: String, args: Seq[EXPR], sender: KeyPair, payments: Seq[Payment] = Nil, fee: Long = 0.01.waves) =
      invoke(secondAddress, Some(name), args, invoker = sender, payments = payments, fee = fee, timestamp = timestamp)

    // Seed the attestation output before installing the real script so these tests can isolate ledger behavior.
    private val registrations = (Seq(firstPeriod).filter(_ => registerFirstPeriod) ++ Seq(nextPeriod, withdrawalPeriod)).flatMap { period =>
      val entry = s"boost:enclave:$period:${hex(enclaveKey)}"
      Seq(
        BinaryDataEntry(s"$entry:operator", ByteStr(operator.toAddress.bytes)),
        BinaryDataEntry(s"$entry:validator", ByteStr(beneficiary.toAddress.bytes)),
        BooleanDataEntry(s"boost:operator:$period:${operator.toAddress}", true)
      )
    }
    d.appendAndAssertSucceed(data(secondSigner, registrations, version = 2, timestamp = timestamp))
    d.appendAndAssertSucceed(setScript(secondSigner, registry, fee = 0.05.waves, timestamp = timestamp))
    d.appendAndAssertSucceed(setup(intelRoot, timestamp, supply = supply, recipient = clients.head.toAddress))

    val cred: IssuedAsset = IssuedAsset(d.blockchain.accountData(secondAddress, "reserve:asset").value.value.asInstanceOf[ByteStr])

    def reserve(client: KeyPair, amount: Long, asset: Asset = cred) =
      call("reserve", Seq(operatorText), client, Seq(Payment(amount, asset)))

    def request(client: KeyPair, amount: Long) = call("requestWithdrawal", Seq(operatorText, CONST_LONG(amount)), client)

    def withdrawal(client: KeyPair) = call("claimWithdrawal", Seq(text(client.toAddress.toString), operatorText), beneficiary)

    def settle(
        period: Long,
        entries: Seq[(Address, Long)],
        sender: KeyPair = operator,
        key: ByteStr = enclaveKey,
        signedAsset: IssuedAsset = cred,
        signedBy: PrivateKey = enclave.getPrivate
    ) = {
      val records = entries.map { case (client, amount) =>
        ByteBuffer.allocate(34).put(client.bytes).putLong(amount).array()
      }
      val signer = Signature.getInstance("Ed25519")
      signer.initSign(signedBy)
      signer.update("waves-hearth-settle-v1".getBytes(UTF_8))
      signer.update(secondAddress.bytes)
      signer.update(operator.toAddress.bytes)
      signer.update(key.arr)
      signer.update(signedAsset.id.arr)
      signer.update(ByteBuffer.allocate(16).putLong(period).putLong(records.size.toLong).array())
      records.foreach(record => signer.update(record))
      call(
        "settle",
        Seq(bytes(key), ARR(records.map(record => bytes(ByteStr(record))).toVector, limited = true).explicitGet(), bytes(ByteStr(signer.sign()))),
        sender
      )
    }

    def reservationAmount(client: KeyPair, field: String): Option[Long] = {
      val key = hex(ByteStr(Sha256.hash(client.toAddress.bytes ++ operator.toAddress.bytes)))
      amount(s"reserve:$key:$field")
    }

    def amount(key: String): Option[Long] = d.blockchain.accountData(secondAddress, key).map(_.value.asInstanceOf[Long])

    def advanceTo(height: Long): Unit = d.advanceCommitted(height.toInt, beneficiary)

    advanceTo(firstPeriod)
  }

  private def withLedger(
      clientCount: Int = 1,
      supply: Long = 1000L,
      preSignedKey: Option[ByteStr] = None,
      settings: WavesSettings = boostSettings,
      registerFirstPeriod: Boolean = true
  )(
      f: (Domain, Ledger) => Unit
  ): Unit =
    withDomain(settings, time = TestTime().setTime(on)) { d =>
      val clients  = (10 until 10 + clientCount).map(signer(_))
      val accounts = Seq(secondSigner, defaultSigner, signer(3)) ++ clients
      d.appendBlock(createGenesisWithStateHash(accounts.map(account => genesis(account.toAddress, timestamp = on)), fillStateHash = true))
      f(d, new Ledger(d, clients, supply, preSignedKey, registerFirstPeriod))
    }

  "Hearth ledger" - {
    "accepts an independently signed settlement vector" in {
      val Seq(key, preimage, signature) = new String(hearthFixture("settlement-vector.hex").arr, UTF_8).linesIterator.map(fromHex).toSeq: @unchecked
      withLedger(clientCount = 2, supply = 2000000L, preSignedKey = Some(key)) { (d, ledger) =>
        import ledger.*
        val first  = clients.head
        val second = clients(1)
        d.appendAndAssertSucceed(transfer(first, second.toAddress, 800000L, cred, timestamp = timestamp))
        d.appendAndAssertSucceed(reserve(first, 600000L), reserve(second, 800000L))

        val records = preimage.arr.takeRight(68).grouped(34).map(record => bytes(ByteStr(record))).toVector
        val batch   = call("settle", Seq(bytes(key), ARR(records, limited = true).explicitGet(), bytes(signature)), operator)
        d.appendAndAssertSucceed(batch)
        reservationAmount(first, "settled").value shouldBe 600000L
        reservationAmount(second, "settled").value shouldBe 800000L
        d.balance(operator.toAddress, cred) shouldBe 420000L
      }
    }

    "rejects the wrong reserve asset, operator, enclave key and signature domain" in withLedger() { (d, ledger) =>
      import ledger.*
      val client     = clients.head
      val records    = Seq(client.toAddress -> 60L)
      val otherIssue = issue(client, amount = 100L, timestamp = timestamp)
      d.appendAndAssertSucceed(otherIssue)
      val otherAsset = IssuedAsset(otherIssue.id())

      d.appendBlockE(reserve(client, 100L, Waves)) should produce("Invalid reserve payment")
      d.appendBlockE(reserve(client, 100L, otherAsset)) should produce("Invalid reserve payment")
      d.appendAndAssertSucceed(reserve(client, 100L))
      d.appendBlockE(settle(firstPeriod, records, sender = client)) should produce("Caller is not the enclave operator")
      d.appendBlockE(settle(firstPeriod, records, key = ByteStr.fill(32)(1))) should produce("Enclave is not registered")
      val wrongKey = KeyPairGenerator.getInstance("Ed25519").generateKeyPair().getPrivate
      d.appendBlockE(settle(firstPeriod, records, signedBy = wrongKey)) should produce("Invalid enclave settlement signature")
      d.appendBlockE(settle(firstPeriod, records, signedAsset = otherAsset)) should produce("Invalid enclave settlement signature")
      d.appendBlockE(settle(nextPeriod, records)) should produce("Invalid enclave settlement signature")
      reservationAmount(client, "settled") shouldBe None
      d.balance(operator.toAddress, cred) shouldBe 0L
      d.appendAndAssertSucceed(settle(firstPeriod, records))
    }

    "rejects duplicate clients, unreserved clients, and counters outside the available reservation" in withLedger(clientCount = 2) { (d, ledger) =>
      import ledger.*
      val Seq(client, unreserved)  = clients: @unchecked
      def record(cumulative: Long) = client.toAddress -> cumulative
      d.appendAndAssertSucceed(reserve(client, 100L))

      d.appendBlockE(settle(firstPeriod, Seq(record(40L), record(60L)))) should produce("Duplicate settlement client")
      d.appendBlockE(settle(firstPeriod, Seq(record(40L), unreserved.toAddress -> 1L))) should produce("Invalid cumulative settlement")
      d.appendBlockE(settle(firstPeriod, Seq(record(101L)))) should produce("Invalid cumulative settlement")
      d.appendBlockE(settle(firstPeriod, Seq(record(-1L)))) should produce("Invalid cumulative settlement")
      reservationAmount(client, "settled") shouldBe None
      d.balance(operator.toAddress, cred) shouldBe 0L

      d.appendAndAssertSucceed(settle(firstPeriod, Seq(record(70L))))
      d.appendBlockE(settle(firstPeriod, Seq(record(69L)))) should produce("Invalid cumulative settlement")
      d.appendBlockE(request(client, 31L)) should produce("Invalid withdrawal amount")
      d.appendAndAssertSucceed(request(client, 30L))
      d.appendBlockE(request(client, 20L)) should produce("A withdrawal is already pending")
      reservationAmount(client, "settled").value shouldBe 70L
    }

    "rejects settlement while the beneficiary is not committed for the current period" in withLedger() { (d, ledger) =>
      import ledger.*
      val client = clients.head
      d.appendAndAssertSucceed(reserve(client, 100L))
      // The enclave stays registered for the next period, but only the miner commits to it.
      d.advanceCommitted(nextPeriod.toInt)
      d.appendBlockE(settle(nextPeriod, Seq(client.toAddress -> 10L))) should produce("Validator has not committed for the settlement period")
      reservationAmount(client, "settled") shouldBe None
    }

    "settles 16 distinct clients and writes all 19 settlement entries atomically" in withLedger(clientCount = 17, supply = 17 * 100L) { (d, ledger) =>
      import ledger.*
      val fundingClient = clients.head
      d.appendAndAssertSucceed(clients.tail.map { client =>
        transfer(fundingClient, client.toAddress, 100L, cred, timestamp = timestamp)
      }*)
      d.appendAndAssertSucceed(clients.map(client => reserve(client, 100L))*)

      d.appendBlockE(settle(firstPeriod, Seq.empty)) should produce("Expected 1 to 16 settlement records")
      d.appendBlockE(settle(firstPeriod, clients.map(_.toAddress -> 61L))) should produce("Expected 1 to 16 settlement records")
      val batch = settle(firstPeriod, clients.take(16).map(_.toAddress -> 61L))
      d.appendAndAssertSucceed(batch)
      val result = d.commonApi.invokeScriptResult(batch.id())
      result.data.size shouldBe 19
      DataTxValidator.invokeWriteSetSize(d.blockchain, result.data) should be <= ContractLimits.MaxWriteSetSizeInBytes
      result.transfers.map(t => (t.address, t.asset, t.amount)) shouldBe Seq((operator.toAddress, cred, 288L))
      clients.take(16).foreach(client => reservationAmount(client, "settled").value shouldBe 61L)
      reservationAmount(clients.last, "settled") shouldBe None
      amount(s"work:$firstPeriod:${beneficiary.toAddress}").value shouldBe 576L
      amount(s"work:total:$firstPeriod").value shouldBe 576L
      amount("reserve:retired").value shouldBe 688L
    }

    "applies competing settlements in block order and floors the cumulative shares" in withLedger() { (d, ledger) =>
      import ledger.*
      val client = clients.head
      d.appendAndAssertSucceed(reserve(client, 500L))

      // The Hearth JVM regression uses these counters to distinguish flooring cumulative totals from flooring each delta.
      val earlier = settle(firstPeriod, Seq(client.toAddress -> 222L))
      val later   = settle(firstPeriod, Seq(client.toAddress -> 225L))
      d.appendBlockE(later, earlier) should produce("Invalid cumulative settlement")
      reservationAmount(client, "settled") shouldBe None
      d.appendAndAssertSucceed(earlier, later)

      val beneficiaryWork = s"work:$firstPeriod:${beneficiary.toAddress}"
      reservationAmount(client, "settled").value shouldBe 225L
      d.balance(operator.toAddress, cred) shouldBe 67L
      amount(beneficiaryWork).value shouldBe 135L
      amount(s"work:$firstPeriod:${operator.toAddress}") shouldBe None
      amount("reserve:retired").value shouldBe 158L
    }

    "settles a maximum amount exactly and rejects overflow in cumulative reserves" in withLedger(supply = Long.MaxValue) { (d, ledger) =>
      import ledger.*
      val client = clients.head
      d.appendAndAssertSucceed(reserve(client, Long.MaxValue))
      d.appendAndAssertSucceed(settle(firstPeriod, Seq(client.toAddress -> Long.MaxValue)))

      val credit = 2767011611056432742L
      d.balance(operator.toAddress, cred) shouldBe credit
      amount(s"work:total:$firstPeriod").value shouldBe 5534023222112865484L
      amount("reserve:retired").value shouldBe Long.MaxValue - credit
      d.appendAndAssertSucceed(transfer(operator, client.toAddress, 1L, cred, timestamp = timestamp))
      d.appendBlockE(reserve(client, 1L)) should produce("long overflow")
      d.balance(client.toAddress, cred) shouldBe 1L
      reservationAmount(client, "reserved").value shouldBe Long.MaxValue
    }

    "restores the settlement and withdrawal ledgers when rolling back across maturity" in withLedger() { (d, ledger) =>
      import ledger.*
      val client                   = clients.head
      def record(cumulative: Long) = Seq(client.toAddress -> cumulative)
      d.appendAndAssertSucceed(reserve(client, 100L))
      d.appendAndAssertSucceed(request(client, 60L))
      reservationAmount(client, "withdrawAt").value shouldBe withdrawalPeriod

      advanceTo(withdrawalPeriod - 2)
      d.appendBlockE(withdrawal(client)) should produce("Withdrawal has not matured")
      val lastBeforeMaturity = d.appendAndAssertSucceed(settle(nextPeriod, record(30L)))
      d.blockchain.height.toLong shouldBe withdrawalPeriod - 1
      reservationAmount(client, "settled").value shouldBe 30L
      val claim = withdrawal(client)
      // The still-unclaimed 60 is excluded at the very first block of the new period.
      d.appendBlockE(settle(withdrawalPeriod, record(41L))) should produce("Invalid cumulative settlement")
      d.appendAndAssertSucceed(claim, settle(withdrawalPeriod, record(40L)))
      d.blockchain.height.toLong shouldBe withdrawalPeriod
      d.balance(client.toAddress, cred) shouldBe 960L
      reservationAmount(client, "withdrawn").value shouldBe 60L
      reservationAmount(client, "withdrawAt") shouldBe None

      d.appendBlock()
      d.rollbackTo(lastBeforeMaturity.id())
      reservationAmount(client, "withdrawAt").value shouldBe withdrawalPeriod
      reservationAmount(client, "withdrawn") shouldBe None
      reservationAmount(client, "settled").value shouldBe 30L
      amount(s"work:total:$withdrawalPeriod") shouldBe None
      d.balance(client.toAddress, cred) shouldBe 900L

      // The operator has no registration for this period or the next. A third party can still retry the payout.
      advanceTo(withdrawalPeriod + periodLength)
      d.appendBlockE(reserve(client, 1L)) should produce("Operator has no active enclave registration")
      d.appendAndAssertSucceed(claim)
      d.balance(client.toAddress, cred) shouldBe 960L
    }

    "mints only the floored Cred shares for the period covered by the stake checkpoints" in withLedger(clientCount = 4) { (d, ledger) =>
      import ledger.*
      val client                 = clients.head
      val stakers                = clients.tail
      def stake(staker: KeyPair) = call("stake", Nil, staker, Seq(Payment(1L, Waves)))
      d.appendAndAssertSucceed(stakers.map(stake)*)
      d.appendAndAssertSucceed(reserve(client, 100L))
      advanceTo(nextPeriod)
      d.appendAndAssertSucceed(settle(nextPeriod, Seq(client.toAddress -> 17L)))
      amount(s"work:total:$nextPeriod").value shouldBe 10L
      d.appendAndAssertSucceed(stake(client))
      def claim(staker: KeyPair, stakerFrom: Long = nextPeriod, totalFrom: Long = nextPeriod) =
        call("claimCred", Seq(CONST_LONG(nextPeriod), CONST_LONG(stakerFrom), CONST_LONG(totalFrom)), staker, fee = 1.01.waves)

      d.appendBlockE(claim(stakers.head)) should produce("Expected a closed generation period")
      advanceTo(withdrawalPeriod - 1)
      d.appendBlockE(claim(client, stakerFrom = withdrawalPeriod)) should produce("Stake checkpoint does not cover the period")
      d.appendBlockE(claim(stakers.head, totalFrom = withdrawalPeriod)) should produce("Stake checkpoint does not cover the period")
      d.appendAndAssertSucceed(stakers.map(staker => claim(staker))*)
      stakers.foreach(staker => d.balance(staker.toAddress, cred) shouldBe 3L)
      d.blockchain.assetDescription(cred).value.totalVolume shouldBe BigInt(1009L)
    }
  }

  "Hearth ledger authority, payments and staking" - {
    "sets the registry up once, only from the dApp account" in withDomain(boostSettings, time = TestTime().setTime(on)) { d =>
      d.appendBlock(createGenesisWithStateHash(Seq(secondSigner, defaultSigner).map(a => genesis(a.toAddress, timestamp = on)), fillStateHash = true))
      // An operator registered before Cred exists cannot take reserves yet.
      val period = d.nextBlockPeriod.start.toInt
      d.appendAndAssertSucceed(
        data(secondSigner, Seq(BooleanDataEntry(s"boost:operator:$period:$defaultAddress", true)), version = 2, timestamp = on)
      )
      d.appendAndAssertSucceed(setScript(secondSigner, registry, fee = 0.05.waves, timestamp = on))
      def timestamp = d.lastBlock.header.timestamp

      d.appendBlockE(
        invoke(secondAddress, Some("reserve"), Seq(text(defaultAddress.toString)), payments = Seq(Payment(1L, Waves)), timestamp = timestamp)
      ) should produce(
        "Reserve asset is not configured"
      )
      d.appendBlockE(rootUpdate(crl, timestamp)*) should produce("Registry is not set up")

      d.appendBlockE(setup(intelRoot, timestamp, sender = defaultSigner)) should produce("Registry policy requires the dApp account")
      d.appendBlockE(setup(intelRoot, timestamp, os = Seq(ByteStr.fill(31)(1)))) should produce("StartBoost policy entries must be 32 bytes")
      d.appendBlockE(setup(intelRoot, timestamp, supply = 0L)) should produce("Cred initial supply must be positive")
      d.appendBlockE(setup(crl, timestamp)) should produce("Offline certificate chain validation failed")
      d.appendAndAssertSucceed(setup(intelRoot, timestamp, os = Seq(ByteStr.fill(32)(1))))
      d.appendBlockE(setup(intelRoot, timestamp)) should produce("Registry is already set up")
      d.appendBlockE(updatePolicy(Nil, Nil, Nil, timestamp, defaultSigner)) should produce("Registry policy requires the dApp account")

      def stored(key: String) = d.blockchain.accountData(secondAddress, key).value.value
      stored("pki:root") shouldBe intelRoot
      stored("boost:os") shouldBe ByteStr.fill(32)(1)
      d.blockchain.balance(defaultAddress, IssuedAsset(stored("reserve:asset").asInstanceOf[ByteStr])) shouldBe 1000L
      d.appendAndAssertSucceed(rootUpdate(crl, timestamp)*)
    }

    "rejects payments a callable does not take and the registry's own reserves and stakes" in withLedger() { (d, ledger) =>
      import ledger.*
      val client = clients.head
      d.appendBlockE(call("reserve", Seq(operatorText), client)) should produce("Reserve requires one attached payment")
      d.appendBlockE(call("reserve", Seq(operatorText), client, Seq(Payment(1L, cred), Payment(1L, cred)))) should produce(
        "Reserve requires one attached payment"
      )
      d.appendBlockE(call("stake", Nil, client)) should produce("Stake requires one attached WAVES payment")
      d.appendBlockE(call("stake", Nil, client, Seq(Payment(1L, cred)))) should produce("Stake requires native WAVES")
      // The verifier lets the registry invoke itself only without payments.
      d.appendBlockE(call("reserve", Seq(operatorText), secondSigner)) should produce("The registry cannot reserve its own funds")
      d.appendBlockE(call("stake", Nil, secondSigner)) should produce("The registry cannot stake its own funds")
    }

    "keeps only the last stake of a period and rejects unstaking beyond it" in withLedger() { (d, ledger) =>
      import ledger.*
      val staker                = clients.head
      def stake(amount: Long)   = call("stake", Nil, staker, Seq(Payment(amount, Waves)))
      def unstake(amount: Long) = call("requestUnstake", Seq(CONST_LONG(amount)), staker)
      val key                   = s"stake:${staker.toAddress}"

      d.appendAndAssertSucceed(stake(5L), stake(7L))
      d.appendAndAssertSucceed(unstake(3L))
      d.appendBlockE(unstake(0L)) should produce("Invalid unstake amount")
      d.appendBlockE(unstake(10L)) should produce("Unstake exceeds scheduled stake")
      amount(s"$key:next").value shouldBe 9L
      amount(s"$key:from:$nextPeriod").value shouldBe 9L
      amount(s"$key:held").value shouldBe 12L
      amount(s"$key:until:$nextPeriod") shouldBe None
      // Nothing is active yet, so the 3 already unstaked can be claimed back now.
      d.appendAndAssertSucceed(call("claimUnstaked", Seq(text(staker.toAddress.toString)), operator))
      amount(s"$key:held").value shouldBe 9L

      advanceTo(withdrawalPeriod - 1)
      def claim(stakeFrom: Long) =
        call("claimCred", Seq(CONST_LONG(nextPeriod), CONST_LONG(stakeFrom), CONST_LONG(nextPeriod)), staker, fee = 1.01.waves)
      d.appendBlockE(claim(firstPeriod)) should produce("Stake checkpoint is missing")
      d.appendBlockE(claim(nextPeriod)) should produce("No Cred reward")
    }

    "settles through the next period's enclave registration while the beneficiary is committed for this one" in withLedger(registerFirstPeriod =
      false
    ) { (d, ledger) =>
      import ledger.*
      val client = clients.head
      d.appendAndAssertSucceed(reserve(client, 100L))
      d.appendAndAssertSucceed(settle(firstPeriod, Seq(client.toAddress -> 50L)))
      amount(s"work:$firstPeriod:${beneficiary.toAddress}").value shouldBe 30L
    }

    "lets the registry key only invoke the registry without payments and upgrade its script" in withLedger() { (d, ledger) =>
      import ledger.*
      def ts = timestamp
      d.appendBlockE(data(secondSigner, Seq(BooleanDataEntry("boost:operator:0:x", true)), version = 2, timestamp = ts)) should produce(
        "TransactionNotAllowedByScript"
      )
      d.appendBlockE(lease(secondSigner, defaultAddress, 1.waves, fee = 0.01.waves, timestamp = ts)) should produce("TransactionNotAllowedByScript")
      d.appendBlockE(burn(cred, 1L, secondSigner, fee = 0.01.waves, timestamp = ts)) should produce("TransactionNotAllowedByScript")
      d.appendBlockE(
        invoke(
          secondAddress,
          Some("reserve"),
          Seq(operatorText),
          payments = Seq(Payment(1L, Waves)),
          invoker = secondSigner,
          fee = 0.01.waves,
          timestamp = ts
        )
      ) should produce("TransactionNotAllowedByScript")
      d.appendBlockE(invoke(defaultAddress, Some("any"), Nil, invoker = secondSigner, fee = 0.01.waves, timestamp = ts)) should produce(
        "TransactionNotAllowedByScript"
      )
      d.appendAndAssertSucceed(setScript(secondSigner, registry, fee = 0.05.waves, timestamp = ts))
    }
  }

  "Hearth work boost" - {
    def workBoostSettings(registry: Option[Address]) =
      boostSettings.addFeatures(BlockchainFeatures.WorkBoost).configure(_.copy(hearthRegistryAddress = registry.map(_.toString)))

    def unboosted(d: Domain, address: Address) = d.blockchain.effectiveBalance(address, 1000)

    def settleWork(d: Domain, ledger: Ledger): Unit = {
      import ledger.*
      d.appendAndAssertSucceed(reserve(clients.head, 100L))
      d.appendAndAssertSucceed(settle(firstPeriod, Seq(clients.head.toAddress -> 100L)))
      amount(s"work:$firstPeriod:${beneficiary.toAddress}").value shouldBe 60L
    }

    "boosts the beneficiary by its share of the previous period's work, from the next period only" in
      withLedger(settings = workBoostSettings(Some(secondAddress))) { (d, ledger) =>
        import ledger.*
        settleWork(d, ledger)
        d.blockchain.generatingBalance(beneficiary.toAddress) shouldBe unboosted(d, beneficiary.toAddress)

        // The tip generates the first block of the next period, which draws on the work settled in this one.
        advanceTo(nextPeriod - 1)
        d.blockchain.generatingBalance(beneficiary.toAddress) shouldBe 3 * unboosted(d, beneficiary.toAddress)
        d.blockchain.generatingBalance(operator.toAddress) shouldBe unboosted(d, operator.toAddress)

        // Nothing was settled in the next period, so the period after it is unboosted again.
        advanceTo(withdrawalPeriod - 1)
        d.blockchain.generatingBalance(beneficiary.toAddress) shouldBe unboosted(d, beneficiary.toAddress)
      }

    "ignores the registry work without the feature or the registry address" in {
      for (settings <- Seq(boostSettings.configure(_.copy(hearthRegistryAddress = Some(secondAddress.toString))), workBoostSettings(None)))
        withLedger(settings = settings) { (d, ledger) =>
          import ledger.*
          settleWork(d, ledger)
          advanceTo(nextPeriod - 1)
          d.blockchain.generatingBalance(beneficiary.toAddress) shouldBe unboosted(d, beneficiary.toAddress)
        }
    }

  }

  "Ride V10 collateral registration" - {
    "rejects an expired CRL and trailing DER data" in {
      val root = fixture("root-cert.bin")
      P256Curve.validateCrl(crl.arr, root, expiry + 1) should produce("CRL is outside its validity window")
      P256Curve.validateCrl(crl.arr ++ Array(0.toByte), root, on) should produce("Expected one DER CRL")
      val chain = Seq(fixture("platform-cert.bin"), root)
      P256Curve.validateCertChainOffline(chain, Seq(crl.arr), expiry) shouldBe Symbol("right")
      P256Curve.validateCertChainOffline(chain, Seq(crl.arr), expiry + 1) should produce("CRL is outside its validity window")
    }

    "rejects a signed root CRL without a CRL Number" in {
      val at         = Instant.parse("2026-11-25T00:00:00Z").toEpochMilli
      val root       = hearthFixture("crl-without-number-issuer.der")
      val unnumbered = hearthFixture("crl-without-number.der")
      val factory    = CertificateFactory.getInstance("X.509")
      val issuer     = factory.generateCertificate(new ByteArrayInputStream(root.arr))
      factory.generateCRL(new ByteArrayInputStream(unnumbered.arr)).asInstanceOf[X509CRL].verify(issuer.getPublicKey)

      withDomain(DomainPresets.settingsForRide(V10), time = TestTime().setTime(at)) { d =>
        d.appendBlock(
          createGenesisWithStateHash(Seq(genesis(secondAddress, timestamp = at), genesis(defaultAddress, timestamp = at)), fillStateHash = true)
        )
        deploy(d, at, root)
        d.appendBlockE(rootUpdate(unnumbered, d.lastBlock.header.timestamp)*) should produce("CRL has no CRL Number")
        d.blockchain.accountData(secondAddress, "rootCrlNumber") shouldBe None
      }
    }

    "rejects deployment before feature activation" in {
      withDomain(DomainPresets.settingsForRide(V9), time = TestTime().setTime(on)) { d =>
        d.appendBlock(createGenesisWithStateHash(Seq(genesis(secondAddress, timestamp = on)), fillStateHash = true))
        d.appendBlockE(setScript(secondSigner, registry, fee = 0.05.waves, timestamp = on)) should produce(
          "Ride V10 feature has not been activated yet"
        )
      }
    }

    "registers an Intel root CRL, accepts a retry and rejects a modified signature" in {
      withDomain(DomainPresets.settingsForRide(V10), time = TestTime().setTime(on)) { d =>
        d.appendBlock(
          createGenesisWithStateHash(Seq(genesis(secondAddress, timestamp = on), genesis(defaultAddress, timestamp = on)), fillStateHash = true)
        )
        deploy(d, on)

        def register(bytes: ByteStr) = rootUpdate(bytes, d.lastBlock.header.timestamp)

        d.appendAndAssertSucceed(register(crl)*)
        d.blockchain.accountData(secondAddress, "rootCrl").value.value shouldBe crl
        d.blockchain.accountData(secondAddress, "rootCrlExpiry").value.value shouldBe expiry
        d.appendAndAssertSucceed(register(crl)*)

        val timestamp       = d.lastBlock.header.timestamp
        val registryBalance = d.blockchain.balance(secondAddress, Waves)
        val paidRetry = invoke(
          secondAddress,
          Some("registerRootCrl"),
          Seq(text(defaultAddress.toString), text("crl"), CONST_LONG(-1)),
          payments = Seq(Payment(1.waves, Waves)),
          timestamp = timestamp
        )
        d.appendBlockE(paidRetry) should produce("This callable does not accept payments")
        d.blockchain.balance(secondAddress, Waves) shouldBe registryBalance

        val corrupt = crl.arr.clone()
        corrupt(corrupt.length - 1) = (corrupt.last ^ 1).toByte
        val invalid = register(ByteStr(corrupt))
        d.appendBlockE(invalid*) should produce("CRL validation failed")
        d.blockchain.accountData(secondAddress, "rootCrl").value.value shouldBe crl
      }
    }

    "registers a real Intel PCK CA and rejects a role mismatch" in {
      withDomain(DomainPresets.settingsForRide(V10), time = TestTime().setTime(on)) { d =>
        d.appendBlock(
          createGenesisWithStateHash(Seq(genesis(secondAddress, timestamp = on), genesis(defaultAddress, timestamp = on)), fillStateHash = true)
        )
        deploy(d, on)
        val issuer                 = ByteStr(fixture("platform-cert.bin"))
        def register(role: String) = issuerUpdate(role, issuer, d.lastBlock.header.timestamp)

        d.appendBlockE(register("pckPlatform")) should produce("Root CRL is required")
        d.appendAndAssertSucceed(rootUpdate(crl, d.lastBlock.header.timestamp)*)
        d.appendBlockE(register("tcbSigning")) should produce("DCAP issuer role mismatch")
        d.appendAndAssertSucceed(register("pckPlatform"))
        val id = pckIssuerId(issuer, ByteStr(fixture("root-cert.bin")), crl, on)
        d.blockchain.accountData(secondAddress, s"issuer:pckPlatform:${hex(id)}").value.value shouldBe issuer
        d.blockchain.accountData(secondAddress, "issuer:tcbSigning") shouldBe None
      }
    }

    "registers a real Intel PCK CRL and rejects it in StartBoost after nextUpdate" in {
      val time = TestTime().setTime(on)
      withDomain(DomainPresets.settingsForRide(V10), time = time) { d =>
        d.appendBlock(
          createGenesisWithStateHash(Seq(genesis(secondAddress, timestamp = on), genesis(defaultAddress, timestamp = on)), fillStateHash = true)
        )
        deploy(d, on)
        val issuer                                 = ByteStr(fixture("platform-cert.bin"))
        val pckCrl                                 = ByteStr(fixture("pckcrl"))
        val id                                     = pckIssuerId(issuer, ByteStr(fixture("root-cert.bin")), crl, on)
        def register(role: String, bytes: ByteStr) = pckCrlUpdate(role, id, bytes, d.lastBlock.header.timestamp)

        d.appendBlockE(register("tcbSigning", pckCrl)*) should produce("Expected a PCK CA role")
        d.appendBlockE(register("pckPlatform", pckCrl)*) should produce("PCK issuer is required")
        d.appendAndAssertSucceed(rootUpdate(crl, d.lastBlock.header.timestamp)*)
        d.appendAndAssertSucceed(issuerUpdate("pckPlatform", issuer, d.lastBlock.header.timestamp))
        d.appendBlockE(register("pckPlatform", crl)*) should produce("CRL issuer does not match the certificate")
        d.appendAndAssertSucceed(register("pckPlatform", pckCrl)*)
        d.appendAndAssertSucceed(register("pckPlatform", pckCrl)*)

        val prefix    = s"pckCrl:pckPlatform:${hex(id)}"
        val pckExpiry = Instant.parse("2026-02-22T09:32:17Z").toEpochMilli
        d.blockchain.accountData(secondAddress, prefix).value.value shouldBe pckCrl
        d.blockchain.accountData(secondAddress, s"${prefix}Expiry").value.value shouldBe pckExpiry

        def timestamp = d.lastBlock.header.timestamp
        val period    = d.nextBlockPeriod.next.start.toInt.toLong
        d.commitForNextPeriod(defaultSigner)
        val quote = canonicalV4(hearthFixture("startboost/hearth-testnet.quote"))
        d.appendAndAssertSucceed(data(defaultSigner, Seq(BinaryDataEntry("quote", quote)), fee = 0.01.waves, version = 2, timestamp = timestamp))
        val challengeHeight = d.blockchain.height.toLong
        time.setTime(pckExpiry + 1L)
        d.appendBlock()
        val boost = invoke(
          secondAddress,
          Some("startBoost"),
          Seq(
            text(defaultAddress.toString),
            text("quote"),
            text(defaultAddress.toString),
            CONST_LONG(period),
            CONST_LONG(challengeHeight),
            bytes(id),
            bytes(id),
            bytes(devnetDoc)
          ),
          timestamp = timestamp
        )
        d.appendAndAssertFailed(boost, "PCK CRL is outside its validity window")
      }
    }

    "registers a real Intel TCB signing certificate" in {
      val at = Instant.parse("2025-01-27T00:00:00Z").toEpochMilli
      withDomain(DomainPresets.settingsForRide(V10), time = TestTime().setTime(at)) { d =>
        d.appendBlock(
          createGenesisWithStateHash(Seq(genesis(secondAddress, timestamp = at), genesis(defaultAddress, timestamp = at)), fillStateHash = true)
        )
        deploy(d, at)
        d.appendAndAssertSucceed(rootUpdate(hearthFixture("root_crl.der"), d.lastBlock.header.timestamp)*)
        val issuer = hearthFixture("signing.der")
        d.appendAndAssertSucceed(issuerUpdate("tcbSigning", issuer, d.lastBlock.header.timestamp))
        d.blockchain.accountData(secondAddress, s"issuer:tcbSigning:${hex(signerId(issuer))}").value.value shouldBe issuer
      }
    }

    "renews an Intel root CRL with the same number and rejects the older issue" in {
      val at = Instant.parse("2025-03-25T00:00:00Z").toEpochMilli
      withDomain(DomainPresets.settingsForRide(V10), time = TestTime().setTime(at)) { d =>
        d.appendBlock(
          createGenesisWithStateHash(Seq(genesis(secondAddress, timestamp = at), genesis(defaultAddress, timestamp = at)), fillStateHash = true)
        )
        deploy(d, at)
        val older                    = hearthFixture("root_crl.der")
        def register(bytes: ByteStr) = rootUpdate(bytes, d.lastBlock.header.timestamp)

        d.appendAndAssertSucceed(register(older)*)
        d.appendAndAssertSucceed(register(crl)*)
        d.appendBlockE(register(older)*) should produce("stale CRL")
        d.blockchain.accountData(secondAddress, "rootCrl").value.value shouldBe crl
      }
    }

    "activates a large renewal only after every CRL chunk has been copied" in {
      val at      = Instant.parse("2026-11-24T00:00:00Z").toEpochMilli
      val initial = hearthFixture("crl-renewal/initial.der")
      val renewed = hearthFixture("crl-renewal/renewed.der")
      val root    = hearthFixture("crl-renewal/root.der")
      withDomain(DomainPresets.settingsForRide(V10), time = TestTime().setTime(at)) { d =>
        d.appendBlock(
          createGenesisWithStateHash(Seq(genesis(secondAddress, timestamp = at), genesis(defaultAddress, timestamp = at)), fillStateHash = true)
        )
        deploy(d, at, root)
        def timestamp           = d.lastBlock.header.timestamp
        def register(part: Int) = crlInvoke("registerRootCrl", Seq.empty, part, timestamp)

        d.appendAndAssertSucceed(rootUpdate(initial, timestamp)*)
        d.appendAndAssertSucceed(crlUpload(renewed, timestamp))
        d.appendBlockE(register(-1)) should produce("CRL chunk is missing")
        d.blockchain.accountData(secondAddress, "rootCrl").value.value shouldBe initial
        for (part <- 0 until 8) d.appendAndAssertSucceed(register(part))
        d.appendAndAssertSucceed(register(-1))
        d.appendAndAssertSucceed(register(-1))
        d.blockchain.accountData(secondAddress, "rootCrlChunkedSize").value.value shouldBe renewed.size.toLong
        d.appendAndAssertSucceed(data(defaultSigner, Seq(EmptyDataEntry("crl")), version = 2, timestamp = timestamp))
        d.appendAndAssertSucceed(issuerUpdate("tcbSigning", hearthFixture("crl-renewal/signer2.der"), timestamp))
      }
    }

    "stores a maximum-size CRL and signed PCS body within the invoke write limits" in {
      val at        = Instant.parse("2026-11-25T00:00:00Z").toEpochMilli
      val root      = hearthFixture("max-collateral/root.der")
      val signer    = hearthFixture("max-collateral/signer.der")
      val maxCrl    = hearthFixture("max-collateral/root-crl.der")
      val body      = hearthFixture("max-collateral/tcb.body.json")
      val signature = hearthFixture("max-collateral/tcb.sig")
      maxCrl.size shouldBe 32767
      body.size shouldBe 8192

      withDomain(DomainPresets.settingsForRide(V10), time = TestTime().setTime(at)) { d =>
        d.appendBlock(
          createGenesisWithStateHash(Seq(genesis(secondAddress, timestamp = at), genesis(defaultAddress, timestamp = at)), fillStateHash = true)
        )
        deploy(d, at, root)
        def timestamp                             = d.lastBlock.header.timestamp
        def writeSize(entries: Seq[DataEntry[?]]) = DataTxValidator.invokeWriteSetSize(d.blockchain, entries)
        d.appendAndAssertSucceed(crlUpload(maxCrl, timestamp))
        for (part <- 0 until 8) {
          val chunk = crlInvoke("registerRootCrl", Seq.empty, part, timestamp)
          d.appendAndAssertSucceed(chunk)
          val entries = d.commonApi.invokeScriptResult(chunk.id()).data
          writeSize(entries) should be <= ContractLimits.MaxWriteSetSizeInBytes
        }
        d.appendAndAssertSucceed(crlInvoke("registerRootCrl", Seq.empty, -1, timestamp))
        d.blockchain.accountData(secondAddress, "rootCrlChunkedSize").value.value shouldBe 32767L
        d.appendAndAssertSucceed(issuerUpdate("tcbSigning", signer, timestamp))

        val bodyKey = "max-tcb"
        def upload(value: ByteStr) =
          data(defaultSigner, Seq(BinaryDataEntry(bodyKey, value)), fee = 0.02.waves, version = 2, timestamp = timestamp)
        d.appendAndAssertSucceed(upload(ByteStr(body.arr :+ ' '.toByte)))
        d.appendBlockE(signedUpdate(0L, bodyKey, signer, signature, timestamp)) should produce("Invalid collateral body, signer ID or signature size")
        d.appendAndAssertSucceed(upload(body))
        val register = signedUpdate(0L, bodyKey, signer, signature, timestamp)
        d.appendAndAssertSucceed(register)
        val result = d.commonApi.invokeScriptResult(register.id())
        result.invokes.size shouldBe 1
        val inner = result.invokes.head.stateChanges.data
        writeSize(inner) should be <= ContractLimits.MaxWriteSetSizeInBytes
        writeSize(result.data) should be <= ContractLimits.MaxWriteSetSizeInBytes
        (writeSize(inner) + writeSize(result.data)) should be <= ContractLimits.MaxTotalWriteSetSizeInBytes

        val prefix = "tcbInfo:b0c06f000000"
        val head   = d.blockchain.accountData(secondAddress, s"$prefix:head").value.value
        val tail   = d.blockchain.accountData(secondAddress, s"$prefix:tail").value.value
        (head, tail) shouldBe (body.take(4096), body.drop(4096))
      }
    }

    "keeps an unchanged PCS body usable after its original signing certificate is revoked" in {
      val at   = Instant.parse("2026-11-24T00:00:00Z").toEpochMilli
      val root = hearthFixture("crl-renewal/root.der")
      val probe = """
                    |@Callable(i)
                    |func checkTcb(signerId: ByteVector, expected: ByteVector) = {
                    |  let at = lastBlock.timestamp
                    |  let body = registeredPcsBody("tcbInfo:b0c06f000000", signerId, activeCrl("rootCrl", "Root CRL", at), at)
                    |  if (sha256(body) != expected) then throw("Unexpected TCB Info body") else []
                    |}
                    |""".stripMargin
      val testRegistry = TestCompiler(V10).compileContract(registrySource.replace("@Verifier(tx)", probe + "@Verifier(tx)"))
      val body         = hearthFixture("pcs-test-tcb-info.body.json")
      val digest       = ByteStr(Sha256.hash(body.arr))
      val first        = hearthFixture("crl-renewal/signer1.der")
      val second       = hearthFixture("crl-renewal/signer2.der")
      withDomain(DomainPresets.settingsForRide(V10), time = TestTime().setTime(at)) { d =>
        d.appendBlock(
          createGenesisWithStateHash(Seq(genesis(secondAddress, timestamp = at), genesis(defaultAddress, timestamp = at)), fillStateHash = true)
        )
        deploy(d, at, root, script = testRegistry)
        def timestamp            = d.lastBlock.header.timestamp
        def checkId(id: ByteStr) = invoke(secondAddress, Some("checkTcb"), Seq(bytes(id), bytes(digest)), timestamp = timestamp)
        def check(cert: ByteStr) = checkId(signerId(cert))
        d.appendAndAssertSucceed(rootUpdate(hearthFixture("crl-renewal/initial.der"), timestamp)*)
        d.appendAndAssertSucceed(issuerUpdate("tcbSigning", first, timestamp))
        d.appendBlockE(check(first)) should produce("Required PCS collateral is missing")
        d.appendAndAssertSucceed(data(defaultSigner, Seq(BinaryDataEntry("tcb", body)), fee = 0.01.waves, version = 2, timestamp = timestamp))
        d.appendAndAssertSucceed(signedUpdate(0L, "tcb", first, hearthFixture("crl-renewal/signer1.sig"), timestamp))
        d.appendAndAssertSucceed(issuerUpdate("tcbSigning", second, timestamp))
        d.appendAndAssertSucceed(check(first))
        // StartBoost names its signer: a registered signer that never signed the body, or an unknown one, cannot vouch for it.
        // The stored signature is looked up first, so both fail there.
        d.appendBlockE(check(second)) should produce("PCS signature is required for this signer")
        d.appendBlockE(checkId(ByteStr.fill(32)(7))) should produce("PCS signature is required for this signer")

        d.appendAndAssertSucceed(rootUpdate(hearthFixture("crl-renewal/signer-revoked.der"), timestamp)*)
        d.appendBlockE(check(first)) should produce("Certificate is revoked")
        d.appendAndAssertSucceed(signedUpdate(0L, "tcb", second, hearthFixture("crl-renewal/signer2.sig"), timestamp))
        d.appendAndAssertSucceed(check(second))
      }
    }

    "rejects conflicting CRLs and stale, conflicting or expired PCS collateral" in {
      // The pcs-replay certificates start on 2026-11-27, inside every CRL and TCB Info window but the expired one.
      val at                   = Instant.parse("2026-11-28T00:00:00Z").toEpochMilli
      def replay(name: String) = hearthFixture(s"pcs-replay/$name")
      val signer               = replay("signer.der")
      val rootCrl              = replay("root-crl.der")
      withDomain(DomainPresets.settingsForRide(V10), time = TestTime().setTime(at)) { d =>
        d.appendBlock(
          createGenesisWithStateHash(Seq(genesis(secondAddress, timestamp = at), genesis(defaultAddress, timestamp = at)), fillStateHash = true)
        )
        deploy(d, at, replay("root.der"))
        def timestamp = d.lastBlock.header.timestamp
        def register(name: String) = Seq(
          data(defaultSigner, Seq(BinaryDataEntry("tcb", replay(s"$name.body.json"))), fee = 0.01.waves, version = 2, timestamp = timestamp),
          signedUpdate(0L, "tcb", signer, replay(s"$name.sig"), timestamp)
        )

        d.appendBlockE(crlInvoke("registerRootCrl", Seq.empty, -1, timestamp)) should produce("CRL data is required")
        d.appendAndAssertSucceed(rootUpdate(rootCrl, timestamp)*)
        // A CRL of one chunk activates directly, and indexes outside [-1, 7] never name a chunk.
        for (part <- Seq(0, -2, 8)) d.appendBlockE(crlInvoke("registerRootCrl", Seq.empty, part, timestamp)) should produce("Invalid CRL chunk index")
        // Same CRL Number and thisUpdate, different revocations
        d.appendBlockE(rootUpdate(replay("root-crl-conflict.der"), timestamp)*) should produce("conflicting CRL")
        d.appendAndAssertSucceed(rootUpdate(rootCrl, timestamp)*)
        d.appendBlockE(pckCrlUpdate("pckPlatform", ByteStr.fill(31)(1), rootCrl, timestamp)*) should produce("Invalid PCK issuer ID")

        d.appendBlockE(register("current")*) should produce("TCB signer is required")
        d.appendAndAssertSucceed(issuerUpdate("tcbSigning", signer, timestamp))
        d.appendAndAssertSucceed(register("current")*)
        d.appendBlockE(register("stale-number")*) should produce("Stale PCS collateral")
        d.appendBlockE(register("stale-issue")*) should produce("Stale PCS collateral")
        d.appendBlockE(register("conflict")*) should produce("Conflicting PCS collateral")
        d.appendBlockE(register("expired")*) should produce("PCS collateral is outside its validity window")
        d.appendAndAssertSucceed(register("current")*)
        val stored = d.blockchain.accountData(secondAddress, "tcbInfo:b0c06f000000:head").value.value.asInstanceOf[ByteStr] ++
          d.blockchain.accountData(secondAddress, "tcbInfo:b0c06f000000:tail").value.value.asInstanceOf[ByteStr]
        stored shouldBe replay("current.body.json")
      }
    }

    "registers CRLs under both overlapping PCK issuer keys" in {
      val at      = Instant.parse("2026-11-24T00:00:00Z").toEpochMilli
      val root    = hearthFixture("crl-renewal/root.der")
      val initial = hearthFixture("crl-renewal/initial.der")
      val role    = "pckPlatform"
      val issuers = (1 to 2).map { n =>
        val cert = hearthFixture(s"crl-renewal/pck$n.der")
        (cert, pckIssuerId(cert, root, initial, at), hearthFixture(s"crl-renewal/pck$n-crl.der"))
      }
      withDomain(DomainPresets.settingsForRide(V10), time = TestTime().setTime(at)) { d =>
        d.appendBlock(
          createGenesisWithStateHash(Seq(genesis(secondAddress, timestamp = at), genesis(defaultAddress, timestamp = at)), fillStateHash = true)
        )
        deploy(d, at, root)
        def timestamp = d.lastBlock.header.timestamp
        d.appendAndAssertSucceed(rootUpdate(initial, timestamp)*)
        for ((cert, _, _) <- issuers) d.appendAndAssertSucceed(issuerUpdate(role, cert, timestamp))
        for ((_, id, pckCrl) <- issuers) {
          d.appendAndAssertSucceed(pckCrlUpdate(role, id, pckCrl, timestamp)*)
          d.blockchain.accountData(secondAddress, s"pckCrl:$role:${hex(id)}").value.value shouldBe pckCrl
        }
      }
    }

    "rejects an issuer revoked by a newer root CRL" in {
      val at       = Instant.parse("2026-11-24T00:00:00Z").toEpochMilli
      val testRoot = hearthFixture("test-root.der")
      withDomain(DomainPresets.settingsForRide(V10), time = TestTime().setTime(at)) { d =>
        d.appendBlock(
          createGenesisWithStateHash(Seq(genesis(secondAddress, timestamp = at), genesis(defaultAddress, timestamp = at)), fillStateHash = true)
        )
        deploy(d, at, testRoot)
        val issuer     = hearthFixture("test-pck-ca.der")
        def register() = issuerUpdate("pckPlatform", issuer, d.lastBlock.header.timestamp)

        val initial = hearthFixture("test-root-crl.der")
        val id      = pckIssuerId(issuer, testRoot, initial, at)
        d.appendAndAssertSucceed(rootUpdate(initial, d.lastBlock.header.timestamp)*)
        d.appendAndAssertSucceed(register())
        d.appendAndAssertSucceed(rootUpdate(hearthFixture("test-root-crl-revoked.der"), d.lastBlock.header.timestamp)*)
        d.appendBlockE(register()) should produce("revoked")
        d.appendBlockE(pckCrlUpdate("pckPlatform", id, ByteStr(fixture("pckcrl")), d.lastBlock.header.timestamp)*) should produce("revoked")
      }
    }

    "registers real Intel QE Identity and rejects a modification to the signed bytes" in {
      val at        = Instant.parse("2024-09-15T00:00:00Z").toEpochMilli
      val body      = hearthFixture("intel-qe-identity.body.json")
      val signature = hearthFixture("intel-qe-identity.sig")
      withDomain(DomainPresets.settingsForRide(V10), time = TestTime().setTime(at)) { d =>
        d.appendBlock(
          createGenesisWithStateHash(Seq(genesis(secondAddress, timestamp = at), genesis(defaultAddress, timestamp = at)), fillStateHash = true)
        )
        deploy(d, at)
        d.appendAndAssertSucceed(rootUpdate(hearthFixture("root_crl.der"), d.lastBlock.header.timestamp)*)
        val cert = hearthFixture("signing.der")
        d.appendAndAssertSucceed(issuerUpdate("tcbSigning", cert, d.lastBlock.header.timestamp))

        val dataKey    = "qeIdentity"
        def register() = signedUpdate(1L, dataKey, cert, signature, d.lastBlock.header.timestamp)
        d.appendAndAssertSucceed(data(defaultSigner, Seq(BinaryDataEntry(dataKey, body)), version = 2, timestamp = d.lastBlock.header.timestamp))
        d.appendAndAssertSucceed(register())
        d.appendAndAssertSucceed(register())
        val modified = ByteStr(body.arr ++ Array(' '.toByte))
        d.appendAndAssertSucceed(data(defaultSigner, Seq(BinaryDataEntry(dataKey, modified)), version = 2, timestamp = d.lastBlock.header.timestamp))
        d.appendBlockE(register()) should produce("Invalid PCS collateral signature")
        d.blockchain.accountData(secondAddress, "qeIdentity:tail").value.value shouldBe body
        d.blockchain.accountData(secondAddress, "qeIdentity:number").value.value shouldBe 16L
      }
    }

    "rejects duplicate JSON fields and trailing tokens" in {
      val body      = new String(hearthFixture("intel-qe-identity.body.json").arr, UTF_8)
      val duplicate = "{\"id\":\"TD_QE\"," + body.drop(1)
      DcapCollateralMetadata.parse(1L, duplicate.getBytes(UTF_8)) should produce("Invalid DCAP collateral JSON")
      DcapCollateralMetadata.parse(1L, (body + "{}").getBytes(UTF_8)) should produce("Invalid DCAP collateral JSON")
      DcapCollateralMetadata.parse(0L, body.getBytes(UTF_8)) should produce("Unsupported DCAP collateral profile")
    }

    "copies long TCB Info in one invoke and keeps it after the source entry is deleted" in {
      val at        = Instant.parse("2026-11-24T00:00:00Z").toEpochMilli
      val testRoot  = hearthFixture("pcs-test-root.der")
      val body      = hearthFixture("pcs-test-tcb-info.body.json")
      val signature = hearthFixture("pcs-test-tcb-info.sig")
      val head      = body.take(4096)
      val tail      = body.drop(4096)
      withDomain(DomainPresets.settingsForRide(V10), time = TestTime().setTime(at)) { d =>
        d.appendBlock(
          createGenesisWithStateHash(Seq(genesis(secondAddress, timestamp = at), genesis(defaultAddress, timestamp = at)), fillStateHash = true)
        )
        deploy(d, at, testRoot)
        d.appendAndAssertSucceed(rootUpdate(hearthFixture("pcs-test-root-crl.der"), d.lastBlock.header.timestamp)*)
        val cert = hearthFixture("pcs-test-signer.der")
        d.appendAndAssertSucceed(issuerUpdate("tcbSigning", cert, d.lastBlock.header.timestamp))

        val dataKey    = "tcbInfo"
        def register() = signedUpdate(0L, dataKey, cert, signature, d.lastBlock.header.timestamp)
        val prefix     = "tcbInfo:b0c06f000000"

        d.appendBlockE(register()) should produce("Collateral data is required")
        val unauthorisedCopy = invoke(
          secondAddress,
          Some("copyCollateralHead"),
          Seq(CONST_STRING(prefix).explicitGet(), CONST_BYTESTR(head).explicitGet()),
          timestamp = d.lastBlock.header.timestamp
        )
        d.appendBlockE(unauthorisedCopy) should produce("Collateral copy is internal")

        val modified = ByteStr(body.arr ++ Array(' '.toByte))
        def upload(bytes: ByteStr) =
          data(defaultSigner, Seq(BinaryDataEntry(dataKey, bytes)), fee = 0.01.waves, version = 2, timestamp = d.lastBlock.header.timestamp)
        d.appendAndAssertSucceed(upload(modified))
        d.appendBlockE(register()) should produce("Invalid PCS collateral signature")
        d.blockchain.accountData(secondAddress, s"$prefix:head") shouldBe None
        d.blockchain.accountData(secondAddress, s"$prefix:tail") shouldBe None

        d.appendAndAssertSucceed(upload(body))
        d.appendAndAssertSucceed(register())
        d.appendAndAssertSucceed(data(defaultSigner, Seq(EmptyDataEntry(dataKey)), version = 2, timestamp = d.lastBlock.header.timestamp))
        d.blockchain.accountData(defaultAddress, dataKey) shouldBe None
        d.blockchain.accountData(secondAddress, s"$prefix:head").value.value shouldBe head
        d.blockchain.accountData(secondAddress, s"$prefix:tail").value.value shouldBe tail

        val other    = hearthFixture("pcs-test-other-fmspc.body.json")
        val otherSig = hearthFixture("pcs-test-other-fmspc.sig")
        d.appendAndAssertSucceed(upload(other))
        d.appendAndAssertSucceed(signedUpdate(0L, dataKey, cert, otherSig, d.lastBlock.header.timestamp))
        d.blockchain.accountData(secondAddress, "tcbInfo:001122334455:tail").value.value shouldBe other
        d.blockchain.accountData(secondAddress, s"$prefix:tail").value.value shouldBe tail
      }
    }

    "requires exact quote and PEM lengths before resolving collateral" in {
      val raw                             = hearthFixture("startboost/hearth-testnet.quote")
      val quote                           = canonicalV4(raw).arr
      val root                            = fixture("root-cert.bin")
      val DcapQuote.Td10QuoteBody(report) = DcapQuote.parse(quote).explicitGet().body: @unchecked
      hex(report.userReportData) shouldBe
        "2472feb8664d04b2e7ca1cd761aed93596e57ccb7b78cbaeded1c05ba38486b8ffa060e129c804d7adc5e2533bcfe2fd25102cf253b3ddba30995b1939ae3998"
      val keys = TdxQuoteVerifier.collateralKeys(quote, root, crl.arr, on).explicitGet()
      java.util.HexFormat.of().formatHex(keys._1) shouldBe "b0c06f000000"
      keys._2 shouldBe "pckPlatform"
      TdxQuoteVerifier.collateralKeys(raw.arr, root, crl.arr, on) should produce("Trailing quote bytes")
      TdxQuoteVerifier.collateralKeys(raw.arr.dropRight(70), root, crl.arr, on) should produce("Invalid PCK certificate chain")
      TdxQuoteVerifier.collateralKeys(quote, root.dropRight(1), crl.arr, on) should produce("Unexpected PCK root certificate")
    }

    "verifies maximum-size collateral and enforces the quote size limit" in {
      def artifact(name: String) = hearthFixture(s"max-collateral/$name").arr
      val at                     = Instant.parse("2026-11-25T00:00:00Z").toEpochMilli
      val quote                  = artifact("synthetic.quote")
      val root                   = artifact("root.der")
      val rootCrl                = artifact("root-crl.der")
      val pckCrl                 = artifact("pck-crl.der")
      val tcb                    = artifact("tcb.body.json")
      val qe                     = artifact("qe.body.json")
      rootCrl.length shouldBe 32767
      pckCrl.length shouldBe 32767
      tcb.length shouldBe 8192
      qe.length shouldBe 8192

      def verify(quoteSize: Int) =
        TdxQuoteVerifier.verify(java.util.Arrays.copyOf(quote, quoteSize), root, rootCrl, pckCrl, tcb, qe, at)

      verify(16384) should produce("Trailing quote bytes")
      val report = verify(quote.length).explicitGet()
      report.mrTd shouldBe ByteStr(quote.slice(184, 232))
      report.rtmr0 shouldBe ByteStr(quote.slice(376, 424))
      report.rtmr1 shouldBe ByteStr(quote.slice(424, 472))
      report.rtmr2 shouldBe ByteStr(quote.slice(472, 520))
      report.mrConfigId shouldBe ByteStr(quote.slice(232, 280))
      verify(16385) should produce("Invalid TDX quote size")
    }

    "authenticates two dstack VMs with the same OS measurements and different MR configs" in {
      def sample(name: String) = hearthFixture(s"dstack-v3/$name")
      val at = Instant.parse("2026-12-11T00:00:00Z").toEpochMilli
      val root = sample("root.der")
      root shouldBe intelRoot
      val rootCrl = sample("root-crl.der")
      val signerKey = P256Curve.validateCertChainOffline(Seq(sample("tcb-signer.der").arr, root.arr), Seq(rootCrl.arr), at).explicitGet()
      for (name <- Seq("tcb", "qe")) {
        P256Curve.verify(sample(s"$name.json").arr, sample(s"$name.sig").arr, signerKey) shouldBe Right(true)
      }
      val reports = Seq("a", "b").map { vm =>
        val raw = sample(s"$vm.quote.bin")
        def verify(input: Array[Byte]) =
          TdxQuoteVerifier.verify(input, root.arr, rootCrl.arr, sample("pck-crl.der").arr, sample("tcb.json").arr, sample("qe.json").arr, at)
        verify(raw.arr) should produce("Trailing quote bytes")
        verify(raw.arr.dropRight(70)) should produce("Invalid PCK certificate chain")
        val report = verify(canonicalV4(raw).arr).explicitGet()
        val doc = sample(s"$vm.mr-config.json")
        report.mrConfigId shouldBe ByteStr(configId(doc))
        (osMeasurement(report), report.rtmr3, report.mrConfigId, DstackMrConfig.parse(doc.arr).explicitGet())
      }
      val Seq(a, b) = reports: @unchecked
      a._1 shouldBe b._1
      a._2 should not be b._2
      a._3 should not be b._3
      a._4 shouldBe b._4
    }

    "keeps the private node's devnet kit verifiable from 2026-12-01 to 2036-11-30" in {
      def kit(name: String)                             = hearthFixture(s"devnet/$name").arr
      val Seq(root, rootCrl, pckIssuer, pckCrl, signer) = Seq("root.der", "root-crl.der", "pck-issuer.der", "pck-crl.der", "tcb-signer.der").map(kit)
      DcapIssuer.role(pckIssuer) shouldBe Right("pckPlatform")
      DcapIssuer.role(signer) shouldBe Right("tcbSigning")
      for (at <- Seq("2026-12-01T00:00:00Z", "2036-11-30T00:00:00Z").map(Instant.parse(_).toEpochMilli)) {
        P256Curve.validateCertChainOffline(Seq(pckIssuer, root), Seq(rootCrl), at) shouldBe Symbol("right")
        P256Curve.validateCrl(pckCrl, pckIssuer, at) shouldBe Symbol("right")
        val signerKey = P256Curve.validateCertChainOffline(Seq(signer, root), Seq(rootCrl), at).explicitGet()
        for ((kind, name) <- Seq(0L -> "tcb", 1L -> "qe")) {
          val body = kit(s"$name.json")
          P256Curve.verify(body, kit(s"$name.sig"), signerKey) shouldBe Right(true)
          val (_, _, issuedAt, expiry) = DcapCollateralMetadata.parse(kind, body).explicitGet()
          at should (be >= issuedAt and be <= expiry)
        }
        val report = TdxQuoteVerifier.verify(kit("quote.bin"), root, rootCrl, pckCrl, kit("tcb.json"), kit("qe.json"), at).explicitGet()
        new String(kit("policy.json"), UTF_8) should include(hex(osMeasurement(report)))
      }
    }

    "runs StartBoost, reserve, settlement, withdrawal, and WAVES staking with Cred rewards" in {
      val otherStaker            = signer(2)
      def artifact(name: String) = hearthFixture(s"startboost/$name")
      val at                     = Instant.parse("2026-11-24T00:00:00Z").toEpochMilli
      val testRoot               = artifact("root.der")
      val rootCrl                = artifact("root-crl.der")
      val pckCrl                 = artifact("pck-crl.der")
      val quote                  = artifact("synthetic.quote").arr.clone()
      val verifiedReport =
        TdxQuoteVerifier.verify(quote, testRoot.arr, rootCrl.arr, pckCrl.arr, artifact("tcb.json").arr, artifact("qe.json").arr, at).explicitGet()
      val invalidSignatureQuote = quote.clone()
      invalidSignatureQuote(636) = (invalidSignatureQuote(636) ^ 1).toByte
      TdxQuoteVerifier.verify(
        invalidSignatureQuote,
        testRoot.arr,
        rootCrl.arr,
        pckCrl.arr,
        artifact("tcb.json").arr,
        artifact("qe.json").arr,
        at
      ) should produce(
        "Invalid TDX report signature"
      )
      val generationPeriodLength = 64
      val settings = boostSettings.configure(_.copy(generationPeriodLength = generationPeriodLength))
      withDomain(settings, time = TestTime().setTime(at)) { d =>
        d.appendBlock(
          createGenesisWithStateHash(
            Seq(
              genesis(secondAddress, timestamp = at),
              genesis(defaultAddress, timestamp = at),
              genesis(otherStaker.toAddress, timestamp = at)
            ),
            fillStateHash = true
          )
        )
        val (compose, kms) = DstackMrConfig.parse(devnetDoc.arr).explicitGet()
        val os = Seq(ByteStr.fill(32)(1), osMeasurement(verifiedReport))
        val kmsDigests = Seq(signerId(kms))
        deploy(d, at, testRoot)
        d.appendAndAssertSucceed(updatePolicy(os, Seq(compose), kmsDigests, d.lastBlock.header.timestamp))
        d.appendAndAssertSucceed(rootUpdate(rootCrl, d.lastBlock.header.timestamp)*)
        val pckIssuer = artifact("issuer.der")
        val pckId     = pckIssuerId(pckIssuer, testRoot, rootCrl, at)
        d.appendAndAssertSucceed(issuerUpdate("pckPlatform", pckIssuer, d.lastBlock.header.timestamp))
        d.appendAndAssertSucceed(pckCrlUpdate("pckPlatform", pckId, pckCrl, d.lastBlock.header.timestamp)*)
        val cert = artifact("signer.der")
        d.appendAndAssertSucceed(issuerUpdate("tcbSigning", cert, d.lastBlock.header.timestamp))
        def upload(key: String, value: ByteStr) =
          d.appendAndAssertSucceed(
            data(defaultSigner, Seq(BinaryDataEntry(key, value)), fee = 0.01.waves, version = 2, timestamp = d.lastBlock.header.timestamp)
          )

        for ((kind, name) <- Seq(0L -> "tcb", 1L -> "qe")) {
          upload(name, artifact(s"$name.json"))
          d.appendAndAssertSucceed(signedUpdate(kind, name, cert, artifact(s"$name.sig"), d.lastBlock.header.timestamp))
        }
        val enclave    = KeyPairGenerator.getInstance("Ed25519").generateKeyPair()
        val enclaveKey = enclave.getPublic.getEncoded.takeRight(32)
        val privateKey = KeyFactory
          .getInstance("EC")
          .generatePrivate(new PKCS8EncodedKeySpec(artifact("test-attestation-key.pkcs8").arr))
        // Re-signs the TD report with the test attestation key, so `mutate` can change any report field.
        def prepareBoost(period: Long, key: Array[Byte] = enclaveKey, doc: ByteStr = devnetDoc, mutate: Array[Byte] => Unit = _ => ()) = {
          d.commitForNextPeriod(defaultSigner, otherStaker)
          val challengeHeight = d.blockchain.height
          val vrf             = d.blockchain.vrf(challengeHeight).value
          val challenge = Sha256.hash(
            "waves-hearth-startboost-v1".getBytes(UTF_8) ++ secondAddress.bytes ++ defaultAddress.bytes ++ otherStaker.toAddress.bytes ++
              ByteBuffer.allocate(16).putLong(period).putLong(challengeHeight.toLong).array() ++ vrf.arr
          )
          val report = quote.clone()
          System.arraycopy(configId(doc), 0, report, 232, 48)
          mutate(report)
          System.arraycopy(challenge, 0, report, 568, 32)
          System.arraycopy(key, 0, report, 600, 32)
          val signer = Signature.getInstance("SHA256withECDSAinP1363Format")
          signer.initSign(privateKey)
          signer.update(report, 0, 632)
          System.arraycopy(signer.sign(), 0, report, 636, 64)
          upload("quote", ByteStr(report))
          challengeHeight
        }

        def boost(period: Long, challengeHeight: Int, beneficiary: Address = otherStaker.toAddress, dataKey: String = "quote", doc: ByteStr = devnetDoc) = invoke(
          secondAddress,
          Some("startBoost"),
          Seq(
            text(defaultAddress.toString),
            text(dataKey),
            text(beneficiary.toString),
            CONST_LONG(period),
            CONST_LONG(challengeHeight),
            bytes(signerId(cert)),
            bytes(signerId(cert)),
            bytes(doc)
          ),
          timestamp = d.lastBlock.header.timestamp
        )

        val period         = d.nextBlockPeriod.next.start.toInt.toLong
        val firstChallenge = prepareBoost(period)
        d.appendBlockE(boost(period + generationPeriodLength, firstChallenge)) should produce("Expected next generation period")
        d.appendBlockE(boost(period, firstChallenge, signer(4).toAddress)) should produce("Validator has not committed for the next period")
        d.appendBlockE(boost(period, 0)) should produce("Stale StartBoost challenge")
        d.appendBlockE(boost(period, firstChallenge, dataKey = "missing")) should produce("TDX quote data is required")
        d.appendAndAssertFailed(boost(period, firstChallenge - 1), "Invalid StartBoost report challenge")

        // TD report offsets: TEE_TCB_SVN at 48, TD attributes at 168, RTMR2 at 472, RTMR3 at 520.
        d.appendAndAssertFailed(boost(period, prepareBoost(period, key = new Array[Byte](32))), "Invalid enclave key")
        d.appendAndAssertFailed(boost(period, prepareBoost(period, mutate = _(48) = 0x06)), "TDX TCB status is OutOfDate")
        d.appendAndAssertFailed(boost(period, prepareBoost(period, mutate = r => r(168) = (r(168) | 0x01).toByte)), "TD attributes are not allowed")
        d.appendAndAssertFailed(boost(period, prepareBoost(period, mutate = r => r(472) = (r(472) ^ 0x01).toByte)), "TDX OS measurements are not approved")
        def replaceConfig(from: String, to: String): ByteStr = ByteStr(new String(devnetDoc.arr, UTF_8).replace(from, to).getBytes(UTF_8))
        val otherInstance = replaceConfig("\"instance_id\":\"devnet\"", "\"instance_id\":\"another\"")
        d.appendAndAssertFailed(boost(period, prepareBoost(period), doc = otherInstance), "Dstack MR config does not match the quote")
        val scripts = replaceConfig("\"init_script_hashes\":[]", "\"init_script_hashes\":[\"01\"]")
        d.appendAndAssertFailed(boost(period, prepareBoost(period, doc = scripts), doc = scripts), "Expected empty dstack init_script_hashes")

        d.appendAndAssertSucceed(updatePolicy(os, Nil, kmsDigests, d.lastBlock.header.timestamp))
        d.appendAndAssertFailed(boost(period, prepareBoost(period)), "Dstack compose hash is not approved")
        d.appendAndAssertSucceed(updatePolicy(os, Seq(compose), Nil, d.lastBlock.header.timestamp))
        d.appendAndAssertFailed(boost(period, prepareBoost(period)), "Dstack key provider ID is not approved")
        d.appendAndAssertSucceed(updatePolicy(os, Seq(compose), kmsDigests, d.lastBlock.header.timestamp))

        val challengeHeight = prepareBoost(period, doc = otherInstance, mutate = r => r(520) = (r(520) ^ 0x02).toByte)
        d.appendAndAssertSucceed(boost(period, challengeHeight, doc = otherInstance))
        val enclaveHex = java.util.HexFormat.of().formatHex(enclaveKey)
        d.blockchain.accountData(secondAddress, s"boost:enclave:$period:$enclaveHex:operator").value.value shouldBe ByteStr(defaultAddress.bytes)
        d.blockchain.accountData(secondAddress, s"boost:enclave:$period:$enclaveHex:validator").value.value shouldBe ByteStr(
          otherStaker.toAddress.bytes
        )
        d.appendAndAssertFailed(boost(period, challengeHeight, doc = otherInstance), "Enclave is already registered")

        val credit = IssuedAsset(d.blockchain.accountData(secondAddress, "reserve:asset").value.value.asInstanceOf[ByteStr])
        d.appendAndAssertSucceed(
          invoke(
            secondAddress,
            Some("stake"),
            payments = Seq(Payment(10.waves, Waves)),
            timestamp = d.lastBlock.header.timestamp
          )
        )
        d.appendAndAssertSucceed(
          invoke(
            secondAddress,
            Some("stake"),
            payments = Seq(Payment(5.waves, Waves)),
            invoker = otherStaker,
            timestamp = d.lastBlock.header.timestamp
          )
        )
        val stake = s"stake:$defaultAddress"
        d.blockchain.accountData(secondAddress, s"$stake:active").value.value shouldBe 0L
        d.blockchain.accountData(secondAddress, s"$stake:from:$period").value.value shouldBe 10.waves
        def reserve(operator: String, amount: Long = 1000L) = invoke(
          secondAddress,
          Some("reserve"),
          Seq(text(operator)),
          payments = Seq(Payment(amount, credit)),
          timestamp = d.lastBlock.header.timestamp
        )
        d.appendBlockE(reserve(secondAddress.toString)) should produce("Operator has no active enclave registration")
        d.appendAndAssertSucceed(reserve(defaultAddress.toString))
        d.blockchain.balance(secondAddress, credit) shouldBe 1000L
        while (d.blockchain.height < period) d.appendBlock()

        def call(name: String, args: Seq[com.wavesplatform.lang.v1.compiler.Terms.EXPR]) =
          invoke(secondAddress, Some(name), args, timestamp = d.lastBlock.header.timestamp)
        d.appendAndAssertSucceed(call("requestWithdrawal", Seq(text(defaultAddress.toString), CONST_LONG(1000L))))
        def claim() = call("claimWithdrawal", Seq(text(defaultAddress.toString), text(defaultAddress.toString)))
        d.appendBlockE(claim()) should produce("Withdrawal has not matured")

        val record = defaultAddress.bytes ++ ByteBuffer.allocate(8).putLong(601L).array()
        val message = "waves-hearth-settle-v1".getBytes(UTF_8) ++ secondAddress.bytes ++ defaultAddress.bytes ++ enclaveKey ++
          credit.id.arr ++ ByteBuffer.allocate(16).putLong(period).putLong(1).array() ++ record
        val edSigner = Signature.getInstance("Ed25519")
        edSigner.initSign(enclave.getPrivate)
        edSigner.update(message)
        val settlementSignature = edSigner.sign()
        def settle() = call(
          "settle",
          Seq(
            bytes(ByteStr(enclaveKey)),
            ARR(Vector(bytes(ByteStr(record))), limited = true).explicitGet(),
            bytes(ByteStr(settlementSignature))
          )
        )
        val badSignature = ByteStr(settlementSignature.updated(0, (settlementSignature.head ^ 1).toByte))
        d.appendBlockE(
          call("settle", Seq(bytes(ByteStr(enclaveKey)), ARR(Vector(bytes(ByteStr(record))), limited = true).explicitGet(), bytes(badSignature)))
        ) should produce(
          "Invalid enclave settlement signature"
        )
        d.appendAndAssertSucceed(settle())
        d.appendAndAssertSucceed(settle())
        d.blockchain.balance(defaultAddress, credit) shouldBe 180L
        d.blockchain.accountData(secondAddress, s"work:$period:${otherStaker.toAddress}").value.value shouldBe 360L
        d.blockchain.accountData(secondAddress, "reserve:retired").value.value shouldBe 421L

        val withdrawalPeriod = period + 2L * generationPeriodLength
        while (d.blockchain.height < withdrawalPeriod - generationPeriodLength) d.appendBlock()
        val renewalChallenge = prepareBoost(withdrawalPeriod)
        d.appendAndAssertSucceed(boost(withdrawalPeriod, renewalChallenge))
        while (d.blockchain.height < withdrawalPeriod) d.appendBlock()
        d.appendAndAssertSucceed(reserve(defaultAddress.toString, 100L))
        d.appendAndAssertSucceed(claim())
        d.appendBlockE(claim()) should produce("No withdrawal is pending")
        d.blockchain.balance(defaultAddress, credit) shouldBe 479L
        d.blockchain.balance(secondAddress, credit) shouldBe 521L
        d.appendBlockE(
          transfer(secondSigner, otherStaker.toAddress, 1L, credit, fee = 0.01.waves, timestamp = d.lastBlock.header.timestamp)
        ) should produce(
          "TransactionNotAllowedByScript"
        )

        val claimReward = () => call("claimCred", Seq(CONST_LONG(period), CONST_LONG(period), CONST_LONG(period)))
        d.appendAndAssertSucceed(claimReward())
        d.blockchain.balance(defaultAddress, credit) shouldBe 719L
        d.appendAndAssertSucceed(
          invoke(
            secondAddress,
            Some("claimCred"),
            Seq(CONST_LONG(period), CONST_LONG(period), CONST_LONG(period)),
            invoker = otherStaker,
            timestamp = d.lastBlock.header.timestamp
          )
        )
        d.blockchain.balance(otherStaker.toAddress, credit) shouldBe 120L
        d.appendBlockE(claimReward()) should produce("Cred reward already claimed")

        d.appendAndAssertSucceed(call("requestUnstake", Seq(CONST_LONG(10.waves))))
        def claimPrincipal() = call("claimUnstaked", Seq(text(defaultAddress.toString)))
        d.appendBlockE(claimPrincipal()) should produce("No WAVES stake is available to claim")
        d.blockchain.accountData(secondAddress, s"$stake:until:$period").value.value shouldBe withdrawalPeriod + generationPeriodLength
        while (d.blockchain.height < withdrawalPeriod + generationPeriodLength) d.appendBlock()
        d.appendAndAssertSucceed(claimPrincipal())
        d.blockchain.accountData(secondAddress, s"$stake:held").value.value shouldBe 0L
        d.appendBlockE(claimPrincipal()) should produce("No WAVES stake is available to claim")
      }
    }
  }
}
