package com.wavesplatform.lang.evaluator.string

import com.wavesplatform.common.utils.EitherExt2.*
import com.wavesplatform.lang.directives.values.V9
import com.wavesplatform.lang.evaluator.EvaluatorSpec
import com.wavesplatform.lang.v1.FunctionHeader.Native
import com.wavesplatform.lang.v1.compiler.Terms.*
import com.wavesplatform.lang.v1.evaluator.FunctionIds

class ReplaceAllTest extends EvaluatorSpec {
  private def replaceAll(source: String, target: String, replacement: String) = {
    val args = List(source, target, replacement).map(s => CONST_STRING(s, reduceLimit = false).explicitGet())
    evalExpr(FUNCTION_CALL(Native(FunctionIds.REPLACEALL), args), V9, V9)
  }

  property("replaceAll reports the full size even when the result cannot fit in a JVM string") {
    replaceAll("A" * 65536, "", "B" * 65536) shouldBe Left("String size=4295098368 exceeds 32767 bytes")
  }

  property("replaceAll rejects large empty and non-empty target expansions") {
    val source      = "A" * 32768
    val replacement = "B" * 32768
    replaceAll(source, "", replacement) shouldBe Left("String size=1073807360 exceeds 32767 bytes")
    replaceAll(source, "A", replacement) shouldBe Left("String size=1073741824 exceeds 32767 bytes")
  }

  property("replaceAll counts non-overlapping matches and accepts exactly the byte limit") {
    replaceAll("a" * 21845, "aa", "bbb") shouldBe CONST_STRING("bbb" * 10922 + "a")
    replaceAll("abc", "x", "z" * 32767) shouldBe CONST_STRING("abc")
    replaceAll("a" * 16383, "", "b") shouldBe CONST_STRING("ba" * 16383 + "b")
  }

  property("replaceAll checks UTF-8 bytes even when the character count fits") {
    replaceAll("a" * 16384, "a", "é") shouldBe Left("String size=32768 exceeds 32767 bytes")
  }

  property("replaceAll reports the same UTF-8 size as literal replacement across surrogate boundaries") {
    for ((source, target, replacement) <- List(
           ("😀" * 5000, "", "é😀"),
           ("aaa" * 6000, "aa", "😀😀"),
           ("😀" * 8000, "\ud83d", "abc\ud83d"),
           ("😀" * 8000, "\ude00", "\ude00abc")
         )) {
      val size = source.replace(target, replacement).getBytes(java.nio.charset.StandardCharsets.UTF_8).length
      replaceAll(source, target, replacement) shouldBe Left(s"String size=$size exceeds 32767 bytes")
    }
  }
}
