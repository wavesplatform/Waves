package com.wavesplatform.lang.compiler

import com.wavesplatform.lang.v1.FunctionHeader.{Native, User}
import com.wavesplatform.lang.v1.compiler.Terms.*
import com.wavesplatform.test.FreeSpec

import java.util.concurrent.FutureTask

class TermRenderingTest extends FreeSpec {
  "renders deeply nested IF conditions without overflowing the stack" in {
    // A small stack exercises the recursion limit without building huge intermediate strings.
    val depth = 6000
    val tree  = (1 to depth).foldLeft[EXPR](REF("x"))((cond, _) => IF(cond, TRUE, FALSE))

    val render = new FutureTask[String](() => tree.toString)
    new Thread(null, render, "small-stack", 256L << 10).start()

    render.get() shouldBe ("IF(" * depth + "REF(x)" + ",true,false)" * depth)
  }

  "preserves scriptText formatting for declarations and function calls" in {
    val function = FUNC("f", List("a", "b"), GETTER(REF("a"), "value"))
    val call     = FUNCTION_CALL(User("f"), List(CONST_LONG(1), FUNCTION_CALL(Native(2), Nil)))
    val tree     = BLOCK(function, LET_BLOCK(LET("x", call), BLOCK(FAILED_DEC(), FAILED_EXPR())))
    val expected = "BLOCK(FUNC(f,List(a, b),GETTER(REF(a),value))," +
      "LET_BLOCK(LET(x,FUNCTION_CALL(User(f),List(1, FUNCTION_CALL(Native(2),List())))),BLOCK(Error,error)))"

    tree.toString shouldBe expected
    tree.toStr() shouldBe expected
    function.toStr() shouldBe "FUNC(f,List(a, b),GETTER(REF(a),value))"
  }
}
