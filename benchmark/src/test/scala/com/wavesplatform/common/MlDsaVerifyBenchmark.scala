package com.wavesplatform.common

import com.wavesplatform.common.MlDsaVerifyBenchmark.MlDsaVerifyState
import com.wavesplatform.common.state.ByteStr
import com.wavesplatform.common.utils.EitherExt2.explicitGet
import com.wavesplatform.lang.directives.values.V10
import com.wavesplatform.lang.v1.FunctionHeader.Native
import com.wavesplatform.lang.v1.compiler.Terms.{CONST_BYTESTR, EXPR, FUNCTION_CALL, TRUE}
import com.wavesplatform.lang.v1.eval
import com.wavesplatform.lang.v1.evaluator.FunctionIds.*
import org.bouncycastle.crypto.generators.MLDSAKeyPairGenerator
import org.bouncycastle.crypto.params.{MLDSAKeyGenerationParameters, MLDSAParameters, MLDSAPublicKeyParameters, ParametersWithRandom}
import org.bouncycastle.crypto.signers.MLDSASigner
import org.openjdk.jmh.annotations.*
import org.openjdk.jmh.infra.Blackhole

import java.security.SecureRandom
import java.util.concurrent.TimeUnit
import scala.compiletime.uninitialized

@OutputTimeUnit(TimeUnit.MICROSECONDS)
@BenchmarkMode(Array(Mode.AverageTime))
@Threads(1)
@Fork(1)
@Warmup(iterations = 30, time = 1)
@Measurement(iterations = 30, time = 1)
class MlDsaVerifyBenchmark {
  @Benchmark
  def mlDsa44Verify(st: MlDsaVerifyState, bh: Blackhole): Unit = bh.consume(eval(st.expr44, V10))

  @Benchmark
  def mlDsa65Verify(st: MlDsaVerifyState, bh: Blackhole): Unit = bh.consume(eval(st.expr65, V10))

  @Benchmark
  def mlDsa87Verify(st: MlDsaVerifyState, bh: Blackhole): Unit = bh.consume(eval(st.expr87, V10))
}

object MlDsaVerifyBenchmark {
  @State(Scope.Benchmark)
  class MlDsaVerifyState {
    @Param(Array("128", "1024", "8192", "16384", "32768", "65536", "131072", "153600"))
    var dataSize = 0

    var expr44: EXPR = uninitialized
    var expr65: EXPR = uninitialized
    var expr87: EXPR = uninitialized

    @Setup def setup(): Unit = {
      val random = new SecureRandom
      val message = new Array[Byte](dataSize)
      random.nextBytes(message)

      def expression(id: Short, parameters: MLDSAParameters): EXPR = {
        val generator = new MLDSAKeyPairGenerator
        generator.init(new MLDSAKeyGenerationParameters(random, parameters))
        val keys = generator.generateKeyPair()
        val signer = new MLDSASigner
        signer.init(true, new ParametersWithRandom(keys.getPrivate, random))
        signer.update(message, 0, message.length)
        val expr = FUNCTION_CALL(
          Native(id),
          List(
            CONST_BYTESTR(ByteStr(message), CONST_BYTESTR.DataTxSize).explicitGet(),
            CONST_BYTESTR(ByteStr(signer.generateSignature())).explicitGet(),
            CONST_BYTESTR(ByteStr(keys.getPublic.asInstanceOf[MLDSAPublicKeyParameters].getEncoded)).explicitGet()
          )
        )
        require(eval(expr, V10) == TRUE)
        expr
      }

      expr44 = expression(MLDSA44VERIFY, MLDSAParameters.ml_dsa_44)
      expr65 = expression(MLDSA65VERIFY, MLDSAParameters.ml_dsa_65)
      expr87 = expression(MLDSA87VERIFY, MLDSAParameters.ml_dsa_87)
    }
  }
}
