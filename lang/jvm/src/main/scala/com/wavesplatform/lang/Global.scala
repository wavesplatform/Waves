package com.wavesplatform.lang

import cats.syntax.either.*
import com.wavesplatform.common.state.ByteStr
import ch.obermuhlner.math.big.BigDecimalMath
import com.google.common.io.BaseEncoding
import com.wavesplatform.common.merkle.Merkle
import com.wavesplatform.common.utils.{Base58, Base64}
import com.wavesplatform.crypto.{Blake2b256, Curve25519, Keccak256, P256Curve, Sha256}
import com.wavesplatform.lang.v1.BaseGlobal
import com.wavesplatform.lang.v1.BaseGlobal.TdxQuoteFields
import com.wavesplatform.lang.v1.evaluator.ctx.impl.Rounding
import com.wavesplatform.lang.v1.evaluator.ctx.impl.crypto.RSA
import com.wavesplatform.lang.v1.evaluator.ctx.impl.crypto.MlDsa
import com.wavesplatform.lang.v1.evaluator.ctx.impl.crypto.RSA.DigestAlgorithm
import com.wavesplatform.zwaves.bls12.Groth16 as Bls12Groth16
import com.wavesplatform.zwaves.bn256.Groth16 as Bn256Groth16
import org.bouncycastle.crypto.params.{MLDSAParameters, MLDSAPublicKeyParameters}
import org.bouncycastle.crypto.signers.MLDSASigner
import org.web3j.crypto.Sign
import org.web3j.crypto.Sign.SignatureData

import java.math.{BigInteger, MathContext, BigDecimal as BD}
import java.security.spec.InvalidKeySpecException
import scala.annotation.tailrec
import scala.util.Try

object Global extends BaseGlobal {
  def base58Encode(input: Array[Byte]): Either[String, String] =
    if (input.length > MaxBase58Bytes) Left(s"base58Encode input exceeds $MaxBase58Bytes")
    else Right(Base58.encode(input))

  def base58Decode(input: String, limit: Int): Either[String, Array[Byte]] =
    if (input.length > limit) Left(s"base58Decode input exceeds $limit")
    else Base58.tryDecodeWithLimit(input, limit).toEither.left.map(_ => "can't parse Base58 string")

  def base64Encode(input: Array[Byte], limit: Int): Either[String, String] =
    Either.cond(input.length <= limit, Base64.encode(input), s"base64Encode input exceeds $limit")

  def base64Decode(input: String, limit: Int): Either[String, Array[Byte]] =
    for {
      _      <- Either.cond(input.length <= limit, (), s"base64Decode input exceeds $limit")
      result <- Base64.tryDecode(input).toEither.left.map(_ => "can't parse Base64 string")
    } yield result

  private val base16Codec: BaseEncoding = BaseEncoding.base16().lowerCase().ignoreCase()

  override def base16EncodeImpl(input: Array[Byte]): Either[String, String] =
    tryEither(base16Codec.encode(input))

  override def base16DecodeImpl(input: String): Either[String, Array[Byte]] =
    tryEither(base16Codec.decode(input))

  private def tryEither[A](f: => A): Either[String, A] =
    Try(f).toEither
      .leftMap { exception =>
        val cause = findThrowableCause(exception)
        if (cause.getMessage != null) cause.getMessage
        else cause.toString
      }

  @tailrec
  private def findThrowableCause(th: Throwable): Throwable =
    if (th.getCause == null) th
    else findThrowableCause(th.getCause)

  override def mlDsaVerify(algorithm: MlDsa, message: Array[Byte], signature: Array[Byte], publicKey: Array[Byte]): Boolean = {
    val parameters = algorithm match {
      case MlDsa.MlDsa44 => MLDSAParameters.ml_dsa_44
      case MlDsa.MlDsa65 => MLDSAParameters.ml_dsa_65
      case MlDsa.MlDsa87 => MLDSAParameters.ml_dsa_87
    }
    val verifier = new MLDSASigner
    verifier.init(false, new MLDSAPublicKeyParameters(parameters, publicKey))
    verifier.update(message, 0, message.length)
    verifier.verifySignature(signature)
  }

  def curve25519verify(message: Array[Byte], sig: Array[Byte], pub: Array[Byte]): Boolean =
    Curve25519.verify(sig, message, pub)

  override def rsaVerify(alg: DigestAlgorithm, message: Array[Byte], sig: Array[Byte], pub: Array[Byte]): Either[String, Boolean] =
    Try(RSA.verify(alg, message, sig, pub)).toEither
      .leftMap {
        case err: InvalidKeySpecException => s"Invalid key base58'${Base58.encode(pub)}': ${findThrowableCause(err).getMessage}"
        case err                          => findThrowableCause(err).getMessage
      }

  def keccak256(message: Array[Byte]): Array[Byte]  = Keccak256.hash(message)
  def blake2b256(message: Array[Byte]): Array[Byte] = Blake2b256.hash(message)
  def sha256(message: Array[Byte]): Array[Byte]     = Sha256.hash(message)

  override def merkleVerify(rootBytes: Array[Byte], proofBytes: Array[Byte], valueBytes: Array[Byte]): Boolean =
    Merkle.verify(rootBytes, proofBytes, valueBytes)

  private val longDigits     = 19
  private val longContext    = new MathContext(longDigits)
  private val oldLongContext = MathContext.DECIMAL128

  private val bigIntDigits      = 154
  private val bigMathContext    = new MathContext(bigIntDigits)
  private val oldBigMathContext = new MathContext(156 + 40)

  // Math functions
  def pow(
      base: Long,
      basePrecision: Int,
      exponent: Long,
      exponentPrecision: Int,
      resultPrecision: Int,
      round: Rounding,
      useNewPrecision: Boolean
  ): Either[String, Long] =
    tryEither {
      val baseBD  = BD.valueOf(base, basePrecision)
      val expBD   = BD.valueOf(exponent, exponentPrecision)
      val context = if (useNewPrecision) longContext else oldLongContext
      val result = if (expBD == BigDecimal(0.5).bigDecimal) {
        BigDecimalMath.sqrt(baseBD, context)
      } else {
        BigDecimalMath.pow(baseBD, expBD, context)
      }
      if (useNewPrecision)
        setScale(resultPrecision, round, context.getPrecision, result)
      else {
        val value = result.setScale(resultPrecision.toInt, round.mode).unscaledValue
        Right(BigInt(value))
      }
    }.flatten.map(_.bigInteger.longValueExact())

  def log(b: Long, bp: Long, e: Long, ep: Long, rp: Long, round: Rounding): Either[String, Long] =
    tryEither {
      val base = BD.valueOf(b, bp.toInt)
      val exp  = BD.valueOf(e, ep.toInt)
      val res  = BigDecimalMath.log(base, MathContext.DECIMAL128).divide(BigDecimalMath.log(exp, MathContext.DECIMAL128), MathContext.DECIMAL128)
      res.setScale(rp.toInt, round.mode).unscaledValue.longValueExact
    }

  def toJBig(v: BigInt, p: Long) = BigDecimal(v).bigDecimal.multiply(BD.valueOf(1L, p.toInt))

  def powBigInt(b: BigInt, bp: Long, e: BigInt, ep: Long, rp: Long, round: Rounding, useNewPrecision: Boolean): Either[String, BigInt] =
    tryEither {
      val base = toJBig(b, bp)
      val exp  = toJBig(e, ep)

      val context = if (useNewPrecision) bigMathContext else oldBigMathContext
      val res = if (exp == BigDecimal(0.5).bigDecimal) {
        BigDecimalMath.sqrt(base, context)
      } else {
        BigDecimalMath.pow(base, exp, context)
      }
      if (useNewPrecision)
        setScale(rp.toInt, round, context.getPrecision, res)
      else
        Right(BigInt(res.setScale(rp.toInt, round.mode).unscaledValue))
    }.flatten

  def logBigInt(b: BigInt, bp: Long, e: BigInt, ep: Long, rp: Long, round: Rounding): Either[String, BigInt] =
    tryEither {
      val base = toJBig(b, bp)
      val exp  = toJBig(e, ep)
      val res  = BigDecimalMath.log(base, bigMathContext).divide(BigDecimalMath.log(exp, bigMathContext), bigMathContext)
      BigInt(res.setScale(rp.toInt, round.mode).unscaledValue)
    }

  private def setScale(
      resultPrecision: Int,
      round: Rounding,
      precision: Int,
      result: java.math.BigDecimal
  ): Either[String, BigInt] = {
    val value = result.unscaledValue()
    val scale = result.scale()
    if (scale > resultPrecision)
      if (scale - resultPrecision > precision - 1)
        Right(BigInt(0))
      else
        divide(value, BigInteger.TEN.pow(scale - resultPrecision), round)
    else if (resultPrecision - scale > precision - 1)
      Left("Pow overflow")
    else
      Right(BigInt(value) * BigInteger.TEN.pow(resultPrecision - scale))
  }

  override def groth16Verify(verifyingKey: Array[Byte], proof: Array[Byte], inputs: Array[Byte]): Boolean =
    Bls12Groth16.verify(verifyingKey, proof, inputs)

  override def bn256Groth16Verify(verifyingKey: Array[Byte], proof: Array[Byte], inputs: Array[Byte]): Boolean =
    Bn256Groth16.verify(verifyingKey, proof, inputs)

  override def ecrecover(messageHash: Array[Byte], signature: Array[Byte], handleLeadingZerosInPublicKey: Boolean): Array[Byte] = {
    // https://github.com/web3j/web3j/blob/master/crypto/src/test/java/org/web3j/crypto/ECRecoverTest.java#L43
    val signatureData = {
      val vTemp = signature(64)
      val v     = if (vTemp < 27) (vTemp + 27).toByte else vTemp
      val r     = signature.slice(0, 32)
      val s     = signature.slice(32, 64)
      new SignatureData(v, r, s)
    }
    val pk = Sign.signedMessageHashToKey(messageHash, signatureData)
    if (handleLeadingZerosInPublicKey) {
      org.web3j.utils.Numeric.toBytesPadded(pk, 64)
    } else {
      base16Codec.decode(pk.toString(16))
    }
  }

  override def p256verify(
      message: Array[Byte],
      signature: Array[Byte],
      publicKey: Array[Byte]
  ): Either[String, Boolean] = P256Curve.verify(message, signature, publicKey)

  override def ed25519Verify(message: Array[Byte], signature: Array[Byte], publicKey: Array[Byte]): Either[String, Boolean] = {
    import org.bouncycastle.math.ec.rfc8032.Ed25519
    val key = Ed25519.validatePublicKeyFullExport(publicKey, 0)
    Right(key != null && Ed25519.verify(signature, 0, key, message, 0, message.length))
  }

  override def tdxQuoteCollateralKeys(
      quote: Array[Byte],
      root: Array[Byte],
      rootCrl: Array[Byte],
      timestamp: Long
  ): Either[String, (Array[Byte], String, Array[Byte])] =
    com.wavesplatform.crypto.dcap.TdxQuoteVerifier.collateralKeys(quote, root, rootCrl, timestamp)

  override def verifyTdxQuote(
      quote: Array[Byte],
      root: Array[Byte],
      rootCrl: Array[Byte],
      pckCrl: Array[Byte],
      tcb: Array[Byte],
      qe: Array[Byte],
      timestamp: Long
  ): Either[String, TdxQuoteFields] =
    com.wavesplatform.crypto.dcap.TdxQuoteVerifier
      .verify(quote, root, rootCrl, pckCrl, tcb, qe, timestamp)
      .map(report => TdxQuoteFields(report.userReportData, report.mrTd, report.rtmr0, report.rtmr1, report.rtmr2, report.mrConfigId))

  override def parseDstackMrConfig(doc: Array[Byte]): Either[String, (ByteStr, ByteStr)] =
    com.wavesplatform.crypto.dcap.DstackMrConfig.parse(doc)

  override def parseDcapCollateralMetadata(kind: Long, signedBody: Array[Byte]): Either[String, (Array[Byte], Long, Long, Long)] =
    com.wavesplatform.crypto.DcapCollateralMetadata.parse(kind, signedBody)

  override def dcapIssuerRole(certDer: Array[Byte]): Either[String, String] =
    com.wavesplatform.crypto.dcap.DcapIssuer.role(certDer)

  override def validateX509Crl(crlDer: Array[Byte], issuerCertDer: Array[Byte], timestamp: Long): Either[String, (BigInt, Long, Long)] =
    P256Curve.validateCrl(crlDer, issuerCertDer, timestamp)

  override def validateTDXCertChain(
      certChain: Seq[Array[Byte]],
      crls: Seq[Array[Byte]],
      timestamp: Long,
      offline: Boolean
  ): Either[String, Array[Byte]] =
    if (offline) P256Curve.validateCertChainOffline(certChain, crls, timestamp)
    else P256Curve.validateCertChain(certChain, crls, timestamp)

}
