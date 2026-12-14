package com.wavesplatform.lang.v1

import cats.Id
import com.wavesplatform.common.utils.EitherExt2.*
import com.wavesplatform.lang.v1.compiler.Terms.*
import com.wavesplatform.lang.v1.evaluator.Contextful.NoContext
import com.wavesplatform.lang.v1.evaluator.ContextfulNativeFunction
import com.wavesplatform.lang.v1.evaluator.ctx.NativeFunction
import com.wavesplatform.lang.v1.evaluator.ctx.impl.PureContext
import org.openjdk.jmh.annotations.*
import org.openjdk.jmh.infra.Blackhole

import java.util.concurrent.TimeUnit
import scala.compiletime.uninitialized

@State(Scope.Benchmark)
@OutputTimeUnit(TimeUnit.MICROSECONDS)
@BenchmarkMode(Array(Mode.AverageTime))
@Fork(1)
class ReplaceAllBenchmark {
  private val function = PureContext.replaceAll.asInstanceOf[NativeFunction[NoContext]].ev.asInstanceOf[ContextfulNativeFunction.Simple[NoContext]]
  private var args: List[EVALUATED] = uninitialized

  @Param(Array("sameSize", "fits", "noMatch", "empty", "dense", "maxEmpty", "maxDense"))
  var scenario: String = uninitialized

  @Setup def setup(): Unit = {
    val inputs = scenario match {
      case "sameSize" => List("A" * 32767, "A", "B")
      case "fits"     => List("A" * 16383, "A", "BB")
      case "noMatch"  => List("A" * 32767, "X", "B" * 32767)
      case "empty"    => List("A" * 4096, "", "B" * 1024)
      case "dense"    => List("A" * 4096, "A", "B" * 1024)
      case "maxEmpty" => List("A" * 32767, "", "B" * 32767)
      case "maxDense" => List("A" * 32767, "A", "B" * 32767)
    }
    args = inputs.map(s => CONST_STRING(s).explicitGet())
  }

  @Benchmark def replaceAll(bh: Blackhole): Unit =
    bh.consume(function.evaluate[Id]((), args))
}
