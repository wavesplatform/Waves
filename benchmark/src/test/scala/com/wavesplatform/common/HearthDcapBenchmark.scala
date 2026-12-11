package com.wavesplatform.common

import com.wavesplatform.common.utils.EitherExt2.*
import com.wavesplatform.crypto.{DcapCollateralMetadata, P256Curve}
import com.wavesplatform.crypto.dcap.{DcapIssuer, DcapQuote, TdxQuoteVerifier}
import org.openjdk.jmh.annotations.*

import java.nio.file.{Files, Path}
import java.time.Instant
import java.util.concurrent.TimeUnit

@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MICROSECONDS)
@Threads(1)
@Fork(1)
@Warmup(iterations = 5, time = 1)
@Measurement(iterations = 5, time = 1)
class HearthDcapBenchmark {
  @Param(Array("node/tests/src/test/resources/hearth"))
  var fixtures: String = ""

  private def fixture(name: String): Array[Byte] = Files.readAllBytes(Path.of(fixtures, name))

  private val collateralTime = Instant.parse("2026-11-25T00:00:00Z").toEpochMilli
  private lazy val largeRoot = fixture("max-collateral/root.der")
  private lazy val largeCrl = fixture("max-collateral/root-crl.der")
  private lazy val pcsSigner = fixture("max-collateral/signer.der")
  private lazy val pcsBody = fixture("max-collateral/tcb.body.json")
  private lazy val pcsSignature = fixture("max-collateral/tcb.sig")
  private lazy val largeChain = Seq(pcsSigner, largeRoot)
  private lazy val largeCrls = Seq(largeCrl)
  private lazy val pcsKey = P256Curve.validateCertChainOffline(largeChain, largeCrls, collateralTime).explicitGet()

  private lazy val quote = java.util.Arrays.copyOf(fixture("max-collateral/synthetic.quote"), 16384)
  private lazy val pckCrl = fixture("max-collateral/pck-crl.der")
  private lazy val qeBody = fixture("max-collateral/qe.body.json")

  @Setup
  def checkFixtures(): Unit = {
    require(largeCrl.length == 32767 && pckCrl.length == 32767 && pcsBody.length == 8192 && qeBody.length == 8192)
    require(verifyP256())
    validateX509Crl()
    validateCertificateChain()
    parseDcapCollateralMetadata()
    dcapIssuerRole()
    tdxQuoteCollateralKeys()
    verifyTdxQuote()
    ()
  }

  @Benchmark
  def verifyP256(): Boolean = P256Curve.verify(pcsBody, pcsSignature, pcsKey).explicitGet()

  @Benchmark
  def validateX509Crl(): (BigInt, Long, Long) = P256Curve.validateCrl(largeCrl, largeRoot, collateralTime).explicitGet()

  @Benchmark
  def validateCertificateChain(): Array[Byte] = P256Curve.validateCertChainOffline(largeChain, largeCrls, collateralTime).explicitGet()

  @Benchmark
  def parseDcapCollateralMetadata(): (Array[Byte], Long, Long, Long) = DcapCollateralMetadata.parse(0L, pcsBody).explicitGet()

  @Benchmark
  def dcapIssuerRole(): String = DcapIssuer.role(pcsSigner).explicitGet()

  @Benchmark
  def tdxQuoteCollateralKeys(): (Array[Byte], String, Array[Byte]) =
    TdxQuoteVerifier.collateralKeys(quote, largeRoot, largeCrl, collateralTime).explicitGet()

  @Benchmark
  def verifyTdxQuote(): DcapQuote.Td10ReportBody =
    TdxQuoteVerifier.verify(quote, largeRoot, largeCrl, pckCrl, pcsBody, qeBody, collateralTime).explicitGet()
}
