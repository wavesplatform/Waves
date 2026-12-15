package com.wavesplatform.lang

import cats.syntax.either.*
import com.wavesplatform.common.state.ByteStr
import com.wavesplatform.common.utils.{Base58, Base64}
import com.wavesplatform.lang.v1.BaseGlobal
import com.wavesplatform.lang.v1.BaseGlobal.TdxQuoteFields
import com.wavesplatform.lang.v1.evaluator.ctx.impl.Rounding
import com.wavesplatform.lang.v1.evaluator.ctx.impl.crypto.MlDsa
import com.wavesplatform.lang.v1.evaluator.ctx.impl.crypto.RSA.DigestAlgorithm

import java.math.{BigInteger, BigDecimal as BD}
import scala.collection.mutable
import scala.scalajs.js.JSConverters.*
import scala.scalajs.js.typedarray.{ArrayBuffer, Int8Array, TA2AB}
import scala.util.Try

object Global extends BaseGlobal {
  def base58Encode(input: Array[Byte]): Either[String, String] = Right(Base58.encode(input))
  override def base58Decode(input: String, limit: Int): Either[String, Array[Byte]] =
    for {
      _ <- Either.cond(input.length <= limit, {}, s"Input is too long (${input.length}), limit is $limit")
      x <- Try(Base58.decode(input)).toEither.leftMap(_.getMessage)
    } yield x

  override def base64Encode(input: Array[Byte], limit: Int): Either[String, String] =
    Either.cond(input.length <= limit, Base64.encode(input), s"base64Encode input exceeds $limit")
  override def base64Decode(input: String, limit: Int): Either[String, Array[Byte]] =
    for {
      _ <- Either.cond(input.length <= limit, {}, s"Input is too long (${input.length}), limit is $limit")
      x <- Try(Base64.decode(input)).toEither.leftMap(_.getMessage)
    } yield x

  private val hex: Array[Char] = Array('0', '1', '2', '3', '4', '5', '6', '7', '8', '9', 'a', 'b', 'c', 'd', 'e', 'f')
  override def base16EncodeImpl(input: Array[Byte]): Either[String, String] = {
    val output = new StringBuilder(input.length * 2)
    for (b <- input) {
      output.append(hex((b.toInt >> 4) & 0xf))
      output.append(hex(b.toInt & 0xf))
    }
    Right(output.result())
  }

  override def base16DecodeImpl(input: String): Either[String, Array[Byte]] = {
    val size = input.length
    if (size % 2 == 1) {
      Left("Need internal bytes number")
    } else
      input.toSeq
        .sliding(2, 2)
        .map(s => Try(Integer.parseInt(s.unwrap, 16).toByte).toEither.left.map(_ => s"${s.unwrap} isn't base16/hex digit"))
        .foldLeft(new mutable.ArrayBuilder.ofByte().asRight[String]) {
          case (Right(arr), Right(b)) => Right(arr += b)
          case (l @ Left(_), _)       => l
          case (_, Left(e))           => Left(e)
        }
        .map(_.result())
  }

  override def mlDsaVerify(algorithm: MlDsa, message: Array[Byte], signature: Array[Byte], publicKey: Array[Byte]): Boolean =
    impl.Global.mlDsaVerify(algorithm.level, toBuffer(message), toBuffer(signature), toBuffer(publicKey))

  def curve25519verify(message: Array[Byte], sig: Array[Byte], pub: Array[Byte]): Boolean =
    impl.Global.curve25519verify(toBuffer(message), toBuffer(sig), toBuffer(pub))

  override def rsaVerify(alg: DigestAlgorithm, message: Array[Byte], sig: Array[Byte], pub: Array[Byte]): Either[String, Boolean] =
    impl.Global.rsaVerify(alg, toBuffer(message), toBuffer(sig), toBuffer(pub)).asRight[String]

  def keccak256(message: Array[Byte]): Array[Byte]  = hash(message)(impl.Global.keccak256)
  def blake2b256(message: Array[Byte]): Array[Byte] = hash(message)(impl.Global.blake2b256)
  def sha256(message: Array[Byte]): Array[Byte]     = hash(message)(impl.Global.sha256)

  private def toArray(xs: ArrayBuffer): Array[Byte]                                  = new Int8Array(xs).toArray
  private def hash(message: Array[Byte])(f: ArrayBuffer => ArrayBuffer): Array[Byte] = toArray(f(toBuffer(message)))

  def toBuffer(xs: Array[Byte]): ArrayBuffer = {
    val r = new Int8Array(xs.length)
    r.set(xs.toJSArray)
    r.buffer
  }

  override def merkleVerify(rootBytes: Array[Byte], proofBytes: Array[Byte], valueBytes: Array[Byte]): Boolean =
    impl.Global.merkleVerify(toBuffer(rootBytes), toBuffer(proofBytes), toBuffer(valueBytes))

  def toLongExact(v: BigInt) = Either.cond(v.isValidLong, v.toLong, s"$v out of range")

  override def pow(b: Long, bp: Int, e: Long, ep: Int, rp: Int, round: Rounding, useNewPrecision: Boolean): Either[String, Long] =
    calcScaled(Math.pow)(b, bp, e, ep, rp, round).flatMap(toLongExact)

  override def log(b: Long, bp: Long, e: Long, ep: Long, rp: Long, round: Rounding): Either[String, Long] =
    calcScaled(Math.log(_) / Math.log(_))(b, bp, e, ep, rp, round).flatMap(toLongExact)

  override def powBigInt(b: BigInt, bp: Long, e: BigInt, ep: Long, rp: Long, round: Rounding, useNewPrecision: Boolean): Either[String, BigInt] =
    calcScaled(Math.pow)(b, bp, e, ep, rp, round)

  override def logBigInt(b: BigInt, bp: Long, e: BigInt, ep: Long, rp: Long, round: Rounding): Either[String, BigInt] =
    calcScaled(Math.log(_) / Math.log(_))(b, bp, e, ep, rp, round)

  private def calcScaled(calc: (Double, Double) => Double)(
      base: BigInt,
      baseScale: Long,
      exponent: BigInt,
      exponentScale: Long,
      resultScale: Long,
      round: Rounding
  ): Either[String, BigInt] =
    tryEi {
      val result = calc(
        base.toDouble * Math.pow(10, -baseScale.toDouble),
        exponent.toDouble * Math.pow(10, -exponentScale.toDouble)
      )
      unscaled(result, resultScale, round)
    }

  private def tryEi[R](r: => Either[String, R]): Either[String, R] =
    Try(r).toEither
      .leftMap(e => if (e.getMessage != null) e.getMessage else e.toString)
      .flatten

  private def unscaled(
      value: Double,
      scale: Long,
      round: Rounding
  ): Either[String, BigInt] = {
    val decimal =
      if (value.toLong.toDouble == value && value - 1 < Long.MaxValue) BD.valueOf(value.toLong)
      else BD.valueOf(value)

    val scaled = decimal.setScale(scale.toInt, round.mode).unscaledValue
    Right(BigInt(scaled))
  }

  implicit class BigIntOps(val v: BigInteger) extends AnyVal {
    // absent in scala.js BigInteger
    def longExact: Either[String, Long] =
      Either.cond(
        v.bitLength <= 63,
        v.longValue,
        "BigInteger out of long range"
      )
  }

  override def groth16Verify(verifyingKey: Array[Byte], proof: Array[Byte], inputs: Array[Byte]): Boolean = ???

  override def bn256Groth16Verify(verifyingKey: Array[Byte], proof: Array[Byte], inputs: Array[Byte]): Boolean = ???

  override def ecrecover(messageHash: Array[Byte], signature: Array[Byte], handleLeadingZerosInPublicKey: Boolean): Array[Byte] = ???

  override def p256verify(
      message: Array[Byte],
      signature: Array[Byte],
      publicKey: Array[Byte]
  ): Either[String, Boolean] = ???

  override def ed25519Verify(
      @scala.annotation.unused message: Array[Byte],
      @scala.annotation.unused signature: Array[Byte],
      @scala.annotation.unused publicKey: Array[Byte]
  ): Either[String, Boolean] = Left("Ed25519 verification requires the JVM")

  override def tdxQuoteCollateralKeys(
      @scala.annotation.unused quote: Array[Byte],
      @scala.annotation.unused root: Array[Byte],
      @scala.annotation.unused rootCrl: Array[Byte],
      @scala.annotation.unused timestamp: Long
  ): Either[String, (Array[Byte], String, Array[Byte])] =
    Left("TDX quote verification requires the JVM")

  override def verifyTdxQuote(
      @scala.annotation.unused quote: Array[Byte],
      @scala.annotation.unused root: Array[Byte],
      @scala.annotation.unused rootCrl: Array[Byte],
      @scala.annotation.unused pckCrl: Array[Byte],
      @scala.annotation.unused tcb: Array[Byte],
      @scala.annotation.unused qe: Array[Byte],
      @scala.annotation.unused timestamp: Long
  ): Either[String, TdxQuoteFields] =
    Left("TDX quote verification requires the JVM")

  override def parseDstackMrConfig(@scala.annotation.unused doc: Array[Byte]): Either[String, (ByteStr, ByteStr)] =
    Left("Dstack MR config parsing requires the JVM")

  override def parseDcapCollateralMetadata(
      @scala.annotation.unused kind: Long,
      @scala.annotation.unused signedBody: Array[Byte]
  ): Either[String, (Array[Byte], Long, Long, Long)] =
    Left("DCAP collateral metadata parsing requires the JVM")

  override def dcapIssuerRole(@scala.annotation.unused certDer: Array[Byte]): Either[String, String] =
    Left("DCAP certificate profile validation requires the JVM")

  override def validateX509Crl(
      @scala.annotation.unused crlDer: Array[Byte],
      @scala.annotation.unused issuerCertDer: Array[Byte],
      @scala.annotation.unused timestamp: Long
  ): Either[String, (BigInt, Long, Long)] =
    Left("X.509 CRL validation requires the JVM")

  override def validateTDXCertChain(
      @scala.annotation.unused certChain: Seq[Array[Byte]],
      @scala.annotation.unused crls: Seq[Array[Byte]],
      @scala.annotation.unused timestamp: Long,
      offline: Boolean
  ): Either[String, Array[Byte]] =
    if (offline) Left("X.509 certificate chain validation requires the JVM") else ???
}
