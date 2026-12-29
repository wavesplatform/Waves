package com.wavesplatform.lang.evaluator

import com.wavesplatform.common.utils.Base64
import com.wavesplatform.lang.directives.values.{V9, V10}
import com.wavesplatform.lang.v1.compiler.Terms.{FALSE, TRUE}
import org.bouncycastle.crypto.AsymmetricCipherKeyPair
import org.bouncycastle.crypto.generators.MLDSAKeyPairGenerator
import org.bouncycastle.crypto.params.{MLDSAKeyGenerationParameters, MLDSAParameters, MLDSAPublicKeyParameters, ParametersWithRandom}
import org.bouncycastle.crypto.signers.MLDSASigner

import java.security.SecureRandom

class MlDsaTest extends EvaluatorSpec {
  private def keyPair(parameters: MLDSAParameters, random: SecureRandom): AsymmetricCipherKeyPair = {
    val generator = new MLDSAKeyPairGenerator
    generator.init(new MLDSAKeyGenerationParameters(random, parameters))
    generator.generateKeyPair()
  }

  for ((level, parameters) <- Seq(44 -> MLDSAParameters.ml_dsa_44, 65 -> MLDSAParameters.ml_dsa_65, 87 -> MLDSAParameters.ml_dsa_87)) {
    property(s"ML-DSA-$level verifies raw keys and signatures starting in V10") {
      val random = new SecureRandom
      val keys   = keyPair(parameters, random)
      val signer = new MLDSASigner
      val msg    = Array[Byte](1, 2, 3)
      signer.init(true, new ParametersWithRandom(keys.getPrivate, random))
      signer.update(msg, 0, msg.length)
      val signature = signer.generateSignature()
      val publicKey = keys.getPublic.asInstanceOf[MLDSAPublicKeyParameters].getEncoded

      def call(message: Array[Byte], sig: Array[Byte], key: Array[Byte]): String =
        s"mlDsa${level}Verify(base64'${Base64.encode(message)}', base64'${Base64.encode(sig)}', base64'${Base64.encode(key)}')"

      val validCall = call(msg, signature, publicKey)
      evalVerRange(validCall, V9, V9).isLeft shouldBe true
      evalVerRange(validCall, V10, V10) shouldBe Right(TRUE)
      evalVerRange(call(msg.reverse, signature, publicKey), V10, V10) shouldBe Right(FALSE)
      evalVerRange(call(msg, signature.updated(0, (signature.head ^ 1).toByte), publicKey), V10, V10) shouldBe Right(FALSE)
      evalVerRange(call(msg, signature.dropRight(1), publicKey), V10, V10) shouldBe Right(FALSE)
      evalVerRange(call(msg, signature, publicKey.dropRight(1)), V10, V10) shouldBe Right(FALSE)
    }
  }
}
