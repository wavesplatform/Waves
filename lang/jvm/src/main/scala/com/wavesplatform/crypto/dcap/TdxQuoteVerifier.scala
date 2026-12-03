package com.wavesplatform.crypto.dcap

import cats.syntax.either.*
import com.wavesplatform.common.state.ByteStr
import com.wavesplatform.crypto.{DcapCollateralMetadata, P256Curve, Sha256}
import com.wavesplatform.crypto.dcap.DcapQuote.*

import java.io.ByteArrayInputStream
import java.nio.{ByteBuffer, ByteOrder}
import java.security.cert.{CertificateFactory, X509Certificate}
import scala.jdk.CollectionConverters.*
import scala.util.Try

private[dcap] case class PckTcb(fmspc: ByteStr, pceId: ByteStr, cpuSvn: Seq[Int], pceSvn: Int)

private[wavesplatform] object TdxQuoteVerifier {
  private case class Evidence(quote: Quote, report: Td10ReportBody, certificates: Seq[Array[Byte]], pck: PckTcb)

  private val AllowedAttributes = (1L << 28) | (1L << 30) | (1L << 31) | (1L << 63)

  private def parse(bytes: Array[Byte]): Either[String, Evidence] =
    for {
      _     <- Either.raiseUnless(bytes.nonEmpty && bytes.length <= 16384)("Invalid TDX quote size")
      quote <- DcapQuote.parse(bytes)
      report <- quote.body match {
        case Td10QuoteBody(body) => Right(body)
        case Td15QuoteBody(body) => Right(body.td10)
        case _                   => Left("Expected a TDX quote")
      }
      _ <- Either.raiseUnless(quote.signature.certData.isPckCertChain)("TDX quote requires a PCK certificate chain")
      chain <- Try {
        CertificateFactory
          .getInstance("X.509")
          .generateCertificates(new ByteArrayInputStream(quote.signature.certData.certData.arr))
          .asScala
          .toVector
          .map(_.asInstanceOf[X509Certificate])
      }.toEither.leftMap(_ => "Invalid PCK certificate chain")
      _   <- Either.raiseUnless(chain.size == 3)("Expected leaf, PCK CA, and root certificates")
      pck <- PckCertificate.tcb(chain.head)
    } yield Evidence(quote, report, chain.map(_.getEncoded), pck)

  def collateralKeys(quote: Array[Byte], root: Array[Byte], rootCrl: Array[Byte], at: Long): Either[String, (Array[Byte], String, Array[Byte])] =
    for {
      evidence <- parse(quote)
      issuer = evidence.certificates(1)
      role <- DcapIssuer.role(issuer)
      _    <- Either.raiseUnless(role == "pckPlatform" || role == "pckProcessor")("Expected a PCK CA role")
      key  <- P256Curve.validateCertChainOffline(Seq(issuer, root), Seq(rootCrl), at)
    } yield (evidence.pck.fmspc.arr, role, key)

  def verify(
      quote: Array[Byte],
      root: Array[Byte],
      rootCrl: Array[Byte],
      pckCrl: Array[Byte],
      tcbBody: Array[Byte],
      qeBody: Array[Byte],
      at: Long
  ): Either[String, (Array[Byte], Array[Byte])] =
    for {
      _        <- Either.raiseUnless(tcbBody.length <= 8192 && qeBody.length <= 8192)("Invalid PCS collateral size")
      evidence <- parse(quote)
      sig = evidence.quote.signature
      leafKey <- P256Curve
        .validateCertChainOffline(evidence.certificates.take(2) :+ root, Seq(pckCrl, rootCrl), at)
        .leftMap(error => s"Invalid PCK certificate chain: $error")
      qePass <- P256Curve.verify(sig.qeReportBodyMessage.arr, sig.qeReportSignature.arr, leafKey)
      _      <- Either.raiseUnless(qePass)("Invalid QE report signature")
      binding = Sha256.hash(sig.attestationPubKey.arr ++ sig.authData.arr) ++ new Array[Byte](32)
      _           <- Either.raiseUnless(java.util.Arrays.equals(binding, sig.qeReportBody.userReportData.arr))("Invalid attestation key binding")
      quotePass   <- P256Curve.verify(evidence.quote.isvSignedMessage.arr, sig.isvSignature.arr, sig.attestationPubKey.arr)
      _           <- Either.raiseUnless(quotePass)("Invalid TDX report signature")
      tcbJson     <- DcapJson.parse(tcbBody)
      qeJson      <- DcapJson.parse(qeBody)
      tcbMetadata <- DcapCollateralMetadata.parse(0, tcbJson)
      qeMetadata  <- DcapCollateralMetadata.parse(1, qeJson)
      _           <- Either.raiseUnless(ByteStr(tcbMetadata._1) == evidence.pck.fmspc)("TCB Info FMSPC does not match PCK certificate")
      _ <- Either.raiseUnless(tcbMetadata._3 <= at && at <= tcbMetadata._4 && qeMetadata._3 <= at && at <= qeMetadata._4)(
        "PCS collateral is outside its validity window"
      )
      tcb     <- TdxTcbInfo.parse(tcbJson)
      qe      <- QeIdentity.parse(qeJson)
      qeLevel <- qe.evaluate(sig.qeReportBody)
      level   <- tcb.evaluate(evidence.pck, evidence.quote, qeLevel)
      _       <- Either.raiseUnless(level.status == TdxTcbInfo.TcbStatus.UpToDate)(s"TDX TCB status is ${level.status}")
      report     = evidence.report
      attributes = ByteBuffer.wrap(report.tdAttributes.arr).order(ByteOrder.LITTLE_ENDIAN).getLong
      _ <- Either.raiseUnless((attributes & ~AllowedAttributes) == 0)("TD attributes are not allowed")
      measurement = Sha256.hash(report.mrTd.arr ++ report.rtmr0.arr ++ report.rtmr1.arr ++ report.rtmr2.arr ++ report.rtmr3.arr)
    } yield (report.userReportData.arr, measurement)
}
