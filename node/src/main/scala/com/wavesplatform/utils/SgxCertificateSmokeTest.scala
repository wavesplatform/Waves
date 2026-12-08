package com.wavesplatform.utils

import cats.Id
import com.wavesplatform.common.state.ByteStr
import com.wavesplatform.common.utils.EitherExt2.*
import com.wavesplatform.lang.Global
import com.wavesplatform.lang.directives.values.V9
import com.wavesplatform.lang.v1.FunctionHeader.Native
import com.wavesplatform.lang.v1.compiler.Terms.*
import com.wavesplatform.lang.v1.evaluator.Contextful.NoContext
import com.wavesplatform.lang.v1.evaluator.EvaluatorV1
import com.wavesplatform.lang.v1.evaluator.EvaluatorV1.idEvalFMonad
import com.wavesplatform.lang.v1.evaluator.FunctionIds.{SECP256VERIFY, VALIDATE_CERT_CHAIN}
import com.wavesplatform.lang.v1.evaluator.ctx.impl.CryptoContext

import java.time.Instant
import scala.util.Using

private[utils] object SgxCertificateSmokeTest {
  def run(): Unit = {
    val context   = CryptoContext.evalContext[Id](Global, V9, fixEcrecover = true)
    val evaluator = new EvaluatorV1[Id, NoContext]()
    val timestamp = 1769499118300L

    def read(name: String): Array[Byte] =
      Using.resource(getClass.getResourceAsStream(s"/com/wavesplatform/lang/$name"))(_.readAllBytes())

    def bytes(value: Array[Byte]): EVALUATED         = CONST_BYTESTR(ByteStr(value)).explicitGet()
    def list(values: Vector[Array[Byte]]): EVALUATED = ARR(values.map(bytes), limited = true).explicitGet()

    val chain = Vector(read("sgx-cert.bin"), read("platform-cert.bin"), read("root-cert.bin"))
    val crls  = Vector(read("IntelSGXRootCA.der"), read("pckcrl"))

    def validate(chain: Vector[Array[Byte]], crls: Vector[Array[Byte]], at: Long = timestamp): FUNCTION_CALL =
      FUNCTION_CALL(Native(VALIDATE_CERT_CHAIN), List(list(chain), list(crls), CONST_LONG(at)))

    val verifyReport = FUNCTION_CALL(
      Native(SECP256VERIFY),
      List(bytes(read("qe-report.bin")), bytes(read("qe-report.sig.bin")), validate(chain, crls))
    )
    require(evaluator.apply[EVALUATED](context, verifyReport) == Right(TRUE), "Intel SGX QE report verification failed")

    def rejected(label: String, expression: FUNCTION_CALL, expectedError: String): Unit = {
      val result = evaluator.apply[EVALUATED](context, expression).left.map(_.message)
      require(result.left.exists(_.contains(expectedError)), s"$label produced an unexpected result: $result")
    }

    rejected("Untrusted SGX intermediate as root", validate(chain.init, crls.tail), "Intel SGX Root CA")
    rejected("Intel SGX root without a leaf", validate(chain.takeRight(1), Vector.empty), "at least two certificates")
    rejected(
      "RSA-PSS certificate",
      validate(chain.updated(0, read("smoke/rsa-pss-cert.der")), crls),
      "Certificate signatures must use ECDSA with SHA-256"
    )
    rejected("RSA CRL", validate(chain, crls.updated(1, read("smoke/rsa-crl.der"))), "CRL signatures must use ECDSA with SHA-256")

    require(evaluator.apply[EVALUATED](context, validate(chain.updated(0, Array.emptyByteArray), crls)).isLeft, "Malformed SGX certificate accepted")
    require(evaluator.apply[EVALUATED](context, validate(chain, crls, at = 0L)).isLeft, "SGX certificate accepted before its validity period")
    require(
      evaluator.apply[EVALUATED](context, validate(chain, crls, at = 2000000000000L)).isLeft,
      "SGX certificate accepted after its expiry"
    )
    val staleCrlDate = Instant.parse("2026-03-01T00:00:00Z").toEpochMilli
    require(evaluator.apply[EVALUATED](context, validate(chain, crls, at = staleCrlDate)).isLeft, "Expired SGX CRL accepted")
    val crl          = crls.last
    val corruptedCrl = crl.updated(crl.length - 1, (crl.last ^ 1).toByte)
    require(evaluator.apply[EVALUATED](context, validate(chain, crls.updated(1, corruptedCrl))).isLeft, "Corrupted SGX CRL accepted")
  }
}
