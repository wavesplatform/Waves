package com.wavesplatform.crypto.dcap

import cats.syntax.either.*
import com.wavesplatform.crypto.P256Curve

import java.nio.charset.StandardCharsets.US_ASCII
import java.security.cert.X509Certificate
import java.util.Base64
import scala.util.control.NonFatal

private[dcap] object PckCertificateChain {
  private val Begin   = "-----BEGIN CERTIFICATE-----\n"
  private val End     = "\n-----END CERTIFICATE-----\n"
  private val Encoder = Base64.getMimeEncoder(64, Array(10.toByte))
  private val Invalid = "Invalid PCK certificate chain"

  def parse(bytes: Array[Byte]): Either[String, Vector[X509Certificate]] = {
    val pem = new String(bytes, US_ASCII)

    def read(offset: Int): Either[String, (X509Certificate, Int)] =
      for {
        _ <- Either.raiseUnless(pem.startsWith(Begin, offset))(Invalid)
        start = offset + Begin.length
        end   = pem.indexOf(End, start)
        _ <- Either.raiseUnless(end > start)(Invalid)
        body = pem.substring(start, end)
        der  = Base64.getDecoder.decode(body.replace("\n", ""))
        // Round-trip to enforce line breaks, required padding and zero unused bits.
        _    <- Either.raiseUnless(der.length <= 4096 && Encoder.encodeToString(der) == body)(Invalid)
        cert <- P256Curve.derCertificate(der).leftMap(_ => Invalid)
      } yield (cert, end + End.length)

    try {
      for {
        (leaf, issuerOffset) <- read(0)
        (issuer, rootOffset) <- read(issuerOffset)
        (root, endOffset)    <- read(rootOffset)
        _                    <- Either.raiseUnless(endOffset == pem.length)(Invalid)
        _ <- Either.raiseUnless(
          leaf.getBasicConstraints == -1 && issuer.getBasicConstraints >= 0 && root.getBasicConstraints >= 0 &&
            leaf.getIssuerX500Principal == issuer.getSubjectX500Principal && issuer.getIssuerX500Principal == root.getSubjectX500Principal &&
            root.getIssuerX500Principal == root.getSubjectX500Principal && issuer != root
        )(Invalid)
      } yield Vector(leaf, issuer, root)
    } catch {
      case NonFatal(_) => Left(Invalid)
    }
  }
}
