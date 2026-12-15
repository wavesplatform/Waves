package com.wavesplatform.crypto.dcap

import com.wavesplatform.crypto.P256Curve

import java.security.cert.X509Certificate
import javax.security.auth.x500.X500Principal
import scala.util.control.NonFatal

private[wavesplatform] object DcapIssuer {
  private val IntelSubject = "C=US,ST=CA,L=Santa Clara,O=Intel Corporation"
  private val PckRoles     = Seq("Intel SGX PCK Platform CA" -> "pckPlatform", "Intel SGX PCK Processor CA" -> "pckProcessor")

  def role(certDer: Array[Byte]): Either[String, String] =
    try P256Curve.derCertificate(certDer).flatMap(classify)
    catch {
      case NonFatal(e) => Left(s"DCAP certificate profile validation failed: ${e.getMessage}")
    }

  private def classify(cert: X509Certificate): Either[String, String] = {
    val usage                             = Option(cert.getKeyUsage).getOrElse(Array.empty[Boolean])
    def permits(index: Int): Boolean      = index < usage.length && usage(index)
    def hasSubject(name: String): Boolean = cert.getSubjectX500Principal == new X500Principal(s"$IntelSubject,CN=$name")

    if (!P256Curve.isP256Key(cert.getPublicKey)) Left("Expected a P-256 issuer key")
    else if (hasSubject("Intel SGX TCB Signing") && cert.getBasicConstraints == -1 && permits(0) && !permits(5) && !permits(6))
      Right("tcbSigning")
    else if (cert.getBasicConstraints == 0 && permits(5) && permits(6))
      PckRoles.collectFirst { case (name, role) if hasSubject(name) => role }.toRight("Unsupported DCAP issuer certificate profile")
    else Left("Unsupported DCAP issuer certificate profile")
  }
}
