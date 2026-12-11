package com.wavesplatform.crypto

import cats.syntax.foldable.*
import cats.syntax.traverse.*
import com.typesafe.scalalogging.StrictLogging
import org.bouncycastle.asn1.{ASN1EncodableVector, ASN1Integer, ASN1OctetString, DERSequence}
import org.web3j.utils.Numeric.toBytesPadded

import java.io.ByteArrayInputStream
import java.math.BigInteger
import java.security.cert.*
import java.security.interfaces.ECPublicKey
import java.security.spec.{ECGenParameterSpec, ECParameterSpec, ECPoint, ECPublicKeySpec}
import java.security.{AlgorithmParameters, KeyFactory, PublicKey, Signature}
import java.time.Instant
import java.util.{Arrays, Collections, Date, HexFormat}
import scala.annotation.tailrec
import scala.jdk.CollectionConverters.SeqHasAsJava
import scala.util.control.NonFatal

object P256Curve extends StrictLogging {
  // Production provisioning root published by Intel PCS for SGX and TDX.
  private val intelSgxRootHash   = HexFormat.of().parseHex("44a0196b2b99f889b8e149e95b807a350e7424964399e885a7cbb8ccfab674d3")
  private val ecdsaWithSha256Oid = "1.2.840.10045.4.3.2"

  private val signaturePool         = ThreadLocal.withInitial(() => Signature.getInstance("SHA256withECDSA", Provider.name))
  private val certPathValidatorPool = ThreadLocal.withInitial(() => CertPathValidator.getInstance("PKIX"))
  private val certificateFactory    = CertificateFactory.getInstance("X.509")
  private val keyFactory            = KeyFactory.getInstance("EC")
  private val ecSpec = {
    val params = AlgorithmParameters.getInstance("EC")
    params.init(new ECGenParameterSpec("secp256r1"))
    params.getParameterSpec(classOf[ECParameterSpec])
  }

  private def validateCertChain(root: X509Certificate, certPath: CertPath, crls: Seq[X509CRL], verificationDate: Date): Unit = {
    val params = new PKIXParameters(Collections.singleton(new TrustAnchor(root, null)))
    params.setDate(verificationDate)
    params.addCertStore(CertStore.getInstance("Collection", new CollectionCertStoreParameters(crls.asJava)))
    params.setRevocationEnabled(true)
    params.setSigProvider(Provider.name)
    certPathValidatorPool.get().validate(certPath, params)
  }

  def validateCertChain(certificateChain: Seq[Array[Byte]], crls: Seq[Array[Byte]], timestamp: Long): Either[String, Array[Byte]] = try {
    val certs      = certificateChain.map(bs => certificateFactory.generateCertificate(new ByteArrayInputStream(bs)).asInstanceOf[X509Certificate])
    val parsedCrls = crls.map(bs => certificateFactory.generateCRL(new ByteArrayInputStream(bs)).asInstanceOf[X509CRL])

    if (certs.size < 2) Left("Certificate chain must contain at least two certificates")
    else if (!Arrays.equals(Sha256.hash(certs.last.getEncoded), intelSgxRootHash))
      Left("Certificate chain must end at the Intel SGX Root CA")
    else if (!certs.forall(_.getSigAlgOID == ecdsaWithSha256Oid))
      Left("Certificate signatures must use ECDSA with SHA-256")
    else if (!parsedCrls.forall(_.getSigAlgOID == ecdsaWithSha256Oid))
      Left("CRL signatures must use ECDSA with SHA-256")
    else {
      validateCertChain(
        certs.last,
        certificateFactory.generateCertPath(certs.init.asJava),
        parsedCrls,
        Date.from(Instant.ofEpochMilli(timestamp))
      )
      Right(publicKeyToBytes(certs.head.getPublicKey))
    }
  } catch {
    case NonFatal(e) =>
      logger.trace("Error validating certificate chain", e)
      Left(collectMessages("", e))
  }

  private[crypto] def isP256Key(key: PublicKey): Boolean = key match {
    case ec: ECPublicKey =>
      val parameters = ec.getParams
      parameters != null && parameters.getCurve == ecSpec.getCurve && parameters.getGenerator == ecSpec.getGenerator &&
      parameters.getOrder == ecSpec.getOrder && parameters.getCofactor == ecSpec.getCofactor
    case _ => false
  }

  private[crypto] def derCertificate(bytes: Array[Byte]): Either[String, X509Certificate] = {
    val input = new ByteArrayInputStream(bytes)
    val cert  = certificateFactory.generateCertificate(input).asInstanceOf[X509Certificate]
    Either.cond(input.available() == 0 && java.util.Arrays.equals(cert.getEncoded, bytes), cert, "Expected one DER certificate")
  }

  def validateCertChainOffline(certificateChain: Seq[Array[Byte]], crls: Seq[Array[Byte]], timestamp: Long): Either[String, Array[Byte]] = try {
    for {
      _ <- Either.cond(
        certificateChain.nonEmpty && certificateChain.size <= 5 && certificateChain.size == crls.size + 1 &&
          certificateChain.forall(_.length <= 4096) && crls.forall(_.length <= 32768),
        (),
        "Invalid certificate chain or CRL input sizes"
      )
      certs <- certificateChain.toList.traverse(derCertificate)
      _     <- Either.cond(certs.forall(cert => isP256Key(cert.getPublicKey)), (), "Expected P-256 certificate keys")
      _ <- certs.zip(certs.tail).zip(crls).traverse_ { case ((cert, issuer), crlBytes) =>
        checkedCrl(crlBytes, issuer, timestamp).flatMap { case (crl, _, _, _) =>
          Either.cond(
            Option(crl.getRevokedCertificate(cert)).forall(_.getRevocationDate.getTime > timestamp),
            (),
            "Certificate is revoked"
          )
        }
      }
    } yield {
      val params = new PKIXParameters(Collections.singleton(new TrustAnchor(certs.last, null)))
      params.setDate(Date.from(Instant.ofEpochMilli(timestamp)))
      // Consensus uses the supplied CRLs exclusively, independent of host revocation settings.
      params.setRevocationEnabled(false)
      params.setSigProvider(Provider.name)
      certPathValidatorPool.get().validate(certificateFactory.generateCertPath(certs.init.asJava), params)
      publicKeyToBytes(certs.head.getPublicKey)
    }
  } catch {
    case NonFatal(e) => Left(collectMessages("Offline certificate chain validation failed", e))
  }

  def validateCrl(crlDer: Array[Byte], issuerCertDer: Array[Byte], timestamp: Long): Either[String, (BigInt, Long, Long)] = try {
    derCertificate(issuerCertDer)
      .flatMap(checkedCrl(crlDer, _, timestamp))
      .map { case (_, number, nextUpdate, issuedAt) => (number, nextUpdate, issuedAt) }
  } catch {
    case NonFatal(e) => Left(collectMessages("CRL validation failed", e))
  }

  private def checkedCrl(crlDer: Array[Byte], issuer: X509Certificate, timestamp: Long): Either[String, (X509CRL, BigInt, Long, Long)] = {
    val crlInput = new ByteArrayInputStream(crlDer)
    val crl      = certificateFactory.generateCRL(crlInput).asInstanceOf[X509CRL]

    for {
      _ <- Either.cond(crlInput.available() == 0 && java.util.Arrays.equals(crl.getEncoded, crlDer), (), "Expected one DER CRL")
      _ <- Either.cond(crl.getIssuerX500Principal == issuer.getSubjectX500Principal, (), "CRL issuer does not match the certificate")
      _ <- Either.cond(Option(issuer.getKeyUsage).forall(usage => usage.length > 6 && usage(6)), (), "Certificate does not allow CRL signing")
      _ <- Either.cond(
        crl.getExtensionValue("2.5.29.27") == null && crl.getExtensionValue("2.5.29.28") == null && !crl.hasUnsupportedCriticalExtension,
        (),
        "Expected a full, unscoped CRL"
      )
      _ <- Either.cond(crl.getSigAlgOID == "1.2.840.10045.4.3.2", (), "Expected an ECDSA-SHA256 CRL signature")
      _ <- Either.cond(
        isP256Key(issuer.getPublicKey),
        (),
        "Expected a P-256 issuer key"
      )
      nextUpdate <- Option(crl.getNextUpdate).map(_.getTime).toRight("CRL has no nextUpdate")
      _          <- Either.cond(crl.getThisUpdate.getTime <= timestamp && timestamp <= nextUpdate, (), "CRL is outside its validity window")
      number     <- Option(crl.getExtensionValue("2.5.29.20")).toRight("CRL has no CRL Number")
      value = BigInt(ASN1Integer.getInstance(ASN1OctetString.getInstance(number).getOctets).getValue)
      _ <- Either.cond(value.signum >= 0 && value.bitLength <= 160, (), "Invalid CRL Number")
    } yield {
      crl.verify(issuer.getPublicKey, Provider.name)
      (crl, value, nextUpdate, crl.getThisUpdate.getTime)
    }
  }

  private def publicKeyFromBytes(bs: Array[Byte]): PublicKey =
    keyFactory.generatePublic(
      new ECPublicKeySpec(
        new ECPoint(
          new BigInteger(1, bs, 0, 32),
          new BigInteger(1, bs, 32, 32)
        ),
        ecSpec
      )
    )

  private def rawToDer(raw64: Array[Byte]): Array[Byte] = {
    require(raw64.length == 64, "Signature must be exactly 64 bytes")

    val v = new ASN1EncodableVector()
    v.add(new ASN1Integer(new BigInteger(1, raw64, 0, 32)))
    v.add(new ASN1Integer(new BigInteger(1, raw64, 32, 32)))

    new DERSequence(v).getEncoded
  }

  private def publicKeyToBytes(key: PublicKey): Array[Byte] = {
    val point = key.asInstanceOf[ECPublicKey].getW
    toBytesPadded(point.getAffineX, 32) ++ toBytesPadded(point.getAffineY, 32)
  }

  def verify(message: Array[Byte], signature: Array[Byte], publicKey: Array[Byte]): Either[String, Boolean] = try {
    val ecdsa = signaturePool.get()
    ecdsa.initVerify(publicKeyFromBytes(publicKey))
    ecdsa.update(message)
    Right(ecdsa.verify(rawToDer(signature)))
  } catch {
    case NonFatal(e) =>
      logger.trace("Error verifying P-256 signature", e)
      Left(collectMessages("", e))
  }

  @tailrec
  private final def collectMessages(prev: String, t: Throwable): String =
    if (t.getCause == null) (if (prev.isEmpty) "" else prev + ": ") + t.getMessage
    else collectMessages((if (prev.isBlank) "" else prev + ": ") + t.getMessage, t.getCause)

}
