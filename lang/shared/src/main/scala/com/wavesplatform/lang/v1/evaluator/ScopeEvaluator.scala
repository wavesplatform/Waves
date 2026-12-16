package com.wavesplatform.lang.v1.evaluator

import cats.{Id, Monad}
import cats.syntax.either.*
import com.wavesplatform.lang.*
import com.wavesplatform.lang.directives.values.StdLibVersion
import com.wavesplatform.lang.v1.FunctionHeader
import com.wavesplatform.lang.v1.compiler.Terms.*
import com.wavesplatform.lang.v1.compiler.Types.CASETYPEREF
import com.wavesplatform.lang.v1.evaluator.ContextfulNativeFunction.{Extended, Simple}
import com.wavesplatform.lang.v1.evaluator.EvaluatorV2.LogKeys.*
import com.wavesplatform.lang.v1.evaluator.EvaluatorV2.{constructorArgsTypesError, logFunc, nativeError, nativeException, nativeResult}
import com.wavesplatform.lang.v1.evaluator.ScopeEvaluator.*
import com.wavesplatform.lang.v1.evaluator.ctx.*
import com.wavesplatform.lang.v1.traits.Environment
import monix.eval.Coeval

import scala.collection.mutable.ListBuffer
import scala.util.control.NonFatal

/** Evaluates against chains of scopes. An incomplete evaluation retains the unused complexity and log without building a residual tree.
  * See docs/notes/ride-evaluator.md.
  */
final class ScopeEvaluator(
    ctx: LoggedEvaluationContext[Environment, Id],
    stdLibVersion: StdLibVersion,
    limit: Int,
    correctFunctionCallScope: Boolean,
    newMode: Boolean,
    enableExecutionLog: Boolean,
    checkConstructorArgsTypes: Boolean,
    fixedThrownError: Boolean
) {
  private val overheadCost: Int = if (newMode) 0 else 1

  def run(expr: EXPR): Coeval[Outcome] = {
    val execution = new Run(expr)
    def drive(): Coeval[Outcome] =
      Coeval.defer {
        val result = execution.continue()
        if (result == null)
          execution.suspension.attempt.flatMap { outcome =>
            execution.resumeWith(outcome); drive()
          }
        else Coeval.now(result)
      }
    drive()
  }

  private final class Run(start: EXPR) {
    private val functions = ctx.ec.functions
    private var frames    = new Array[Frame](64)
    private var depth     = 0

    // INCOMPLETE carries outstanding work up to a LET. RETRY resumes it on a later reference.
    // EVAL: evaluate `expr` in `scope` with `budget`; RETURN: hand `value` and `budget` to the top frame; ERROR: unwind with `error`.
    private var state: Int            = EVAL
    private var expr: EXPR            = start
    private var scope: Scope          = null
    private var budget: Int           = limit
    private var value: EVALUATED      = null
    private var error: ExecutionError = null

    private var pending: Pending     = null
    private var suspended: Suspended = null

    // A bit per hash bucket of every name this run has bound. Every scope is made of cells this run created, so a name whose bit is clear
    // is in none of them and a reference to it is a global: that skips the longest walks, those for `this`, `height` or `unit`.
    private val boundNames = new Array[Long](BoundNamesWords)

    private def bind(cell: LetCell): LetCell = {
      boundNames((cell.hash >>> 6) & (BoundNamesWords - 1)) |= 1L << cell.hash
      cell
    }

    private def mayBeBound(hash: Int): Boolean = (boundNames((hash >>> 6) & (BoundNamesWords - 1)) & (1L << hash)) != 0

    // The log dedupes by LET node. EvaluatorV2 had one node per LET of the script tree outside function bodies, the one logCall logs the
    // invocation argument with, and a fresh one per call inside them.
    private val rootLets: java.util.IdentityHashMap[LET, Unit] = if (enableExecutionLog) letsOutsideFunctions(start) else null

    def suspension: Coeval[(Either[ExecutionError, EVALUATED], Int)] = suspended.coeval

    // Runs until the evaluation ends, or returns null when it stops at an Extended native call.
    def continue(): Outcome = {
      var result: Outcome = null
      while (result == null && suspended == null) {
        state match {
          case EVAL  => step()
          case RETRY => retry()
          case RETURN =>
            if (depth == 0) result = Right((value, budget))
            else resume(pop())
          case ERROR =>
            if (depth == 0) result = Left((error, budget))
            else
              pop() match {
                case f: LetFrame => if (enableExecutionLog) ctx.log(f.cell.logKey, Left(error))
                case _           =>
              }
          case INCOMPLETE =>
            if (depth == 0) result = Incomplete(budget)
            else resume(pop())
        }
      }
      result
    }

    def resumeWith(outcome: Either[Throwable, (Either[ExecutionError, EVALUATED], Int)]): Unit = {
      val call = suspended
      suspended = null
      completeNative(nativeResult(call.function, outcome.fold(throw _, identity), limit, fixedThrownError))
    }

    private def push(f: Frame): Unit = {
      if (depth == frames.length) frames = java.util.Arrays.copyOf(frames, depth * 2)
      frames(depth) = f
      depth += 1
    }

    private def pop(): Frame = {
      depth -= 1
      val f = frames(depth)
      frames(depth) = null
      f
    }

    private def returnValue(v: EVALUATED, u: Int): Unit = {
      state = RETURN
      value = v
      budget = u
    }

    private def fail(e: ExecutionError, u: Int): Unit = {
      state = ERROR
      error = e
      budget = u
    }

    private def fail(message: String, u: Int): Unit = fail(CommonError(message), u)

    private def incomplete(work: Pending): Unit = {
      pending = work
      state = INCOMPLETE
    }

    // A context function restores its precalculated budget. A later REF can then finish an incomplete LET.
    // Keep only the outstanding frames so completed arguments (including invokes) never run twice.
    private def retry(): Unit = pending match {
      case cell: LetCell => evaluateRef(cell)
      case Await(frame, child) =>
        push(frame)
        pending = child
      case Ready(v) => returnValue(v, budget)
      case f: CallFrame =>
        val args = f.pendingArgs.reverse
        f.pendingArgs = Nil
        retryArgs(f, args)
    }

    private def retryArgs(f: CallFrame, args: List[(Int, Pending)]): Unit =
      if (args.isEmpty) continueCall(f, budget)
      else if (budget <= 0) {
        f.pendingArgs = args.reverse ::: f.pendingArgs
        incomplete(f)
      } else {
        push(new RetryFrame(f, args))
        pending = args.head._2
        state = RETRY
      }

    private def evaluate(e: EXPR, s: Scope, u: Int): Unit = {
      state = EVAL
      expr = e
      scope = s
      budget = u
    }

    private def step(): Unit =
      expr match {
        case ev: EVALUATED => returnValue(ev, budget)
        case block: BLOCK_DEF =>
          block.dec match {
            case let: LET =>
              val cell = bind(new LetCell(let.name, let.value, scope))
              if (rootLets != null && rootLets.containsKey(let)) cell.logKey = let
              scope = cell
            case func: FUNC => scope = new FuncEntry(func, scope)
            case _          =>
          }
          expr = block.body
        case REF(key) =>
          val hash = key.hashCode
          if (!mayBeBound(hash)) evaluateGlobalVar(key)
          else
            findLet(key, hash, scope) match {
              case null => evaluateGlobalVar(key)
              case cell => evaluateRef(cell)
            }
        case i: IF =>
          push(new IfFrame(i, scope))
          expr = i.cond
        case g: GETTER =>
          push(new GetterFrame(g.field))
          expr = g.expr
        case fc: FUNCTION_CALL => continueCall(new CallFrame(fc, scope), budget)
        case f: FAILED_EXPR    => fail(s"Unexpected $f", budget)
      }

    private def resume(frame: Frame): Unit = frame match {
      case f: CallFrame =>
        if (state == INCOMPLETE) {
          f.pendingArgs = (f.values.size, pending) :: f.pendingArgs
          f.values += null
        } else f.values += value
        continueCall(f, budget)
      case r: RetryFrame =>
        val index = r.args.head._1
        if (state == INCOMPLETE) r.call.pendingArgs = (index, pending) :: r.call.pendingArgs
        else r.call.values(index) = value
        retryArgs(r.call, r.args.tail)
      case f: LetFrame if state == INCOMPLETE =>
        f.cell.pending = pending
        incomplete(f.cell)
      case _: IfFrame | _: GetterFrame if state == INCOMPLETE => incomplete(Await(frame, pending))
      case f: LetFrame =>
        f.cell.value = value
        letValue(f.cell)
      case f: IfFrame =>
        value match {
          case CONST_BOOLEAN(_) if budget <= 0 => incomplete(Await(f, Ready(value)))
          case CONST_BOOLEAN(true)             => evaluate(f.ifExpr.ifTrue, f.scope, budget - overheadCost)
          case CONST_BOOLEAN(false)            => evaluate(f.ifExpr.ifFalse, f.scope, budget - overheadCost)
          case _                               => fail("Non-boolean result in cond", budget)
        }
      case f: GetterFrame =>
        value match {
          case co: CaseObj if budget > 0 => returnValue(co.fields(f.field), budget - overheadCost)
          case _: CaseObj                => incomplete(Await(f, Ready(value)))
          case ev                        => fail(s"GETTER of non-case-object $ev with field '${f.field}", budget)
        }
      case f: NewModeFrame =>
        if (enableExecutionLog && state == RETURN) logLetAhead()
        if (budget == f.limit) {
          if (budget >= 1 && f.function.isInstanceOf[FunctionHeader.User] && enableExecutionLog) {
            ctx.log(LET(s"${f.function.funcName}.$Complexity", TRUE), CONST_LONG(1).asRight[ExecutionError])
            ctx.log(LET(ComplexityLimit, TRUE), CONST_LONG(budget - 1).asRight[ExecutionError])
          }
          budget -= 1
        }
      case f: PrecalculatedFrame =>
        if (enableExecutionLog && state == RETURN) logLetAhead()
        budget = f.unused
    }

    private def evaluateRef(cell: LetCell): Unit =
      if (cell.value != null) letValue(cell)
      else {
        push(new LetFrame(cell))
        if (cell.pending == null) evaluate(cell.expr, cell.next, budget)
        else {
          pending = cell.pending
          cell.pending = null
          state = RETRY
        }
      }

    // EvaluatorV2 wrote a call's value into the LET it is the value of, which logs it, before the frames that only adjust complexity ran.
    private def logLetAhead(): Unit = {
      var i = depth - 1
      while (i >= 0 && (frames(i).isInstanceOf[NewModeFrame] || frames(i).isInstanceOf[PrecalculatedFrame])) i -= 1
      if (i >= 0) frames(i) match {
        case f: LetFrame => ctx.log(f.cell.logKey, Right(value))
        case _           =>
      }
    }

    // The value of a LET reaching the expression that referenced it, as EvaluatorV2's LetFrame passes it on.
    private def letValue(cell: LetCell): Unit = {
      if (enableExecutionLog) ctx.log(cell.logKey, Right(cell.value))
      if (budget > 0) returnValue(cell.value, budget - overheadCost) else incomplete(cell)
    }

    private def evaluateGlobalVar(key: String): Unit =
      ctx.ec.letDefs.get(key) match {
        case Some(lazyVal) =>
          lazyVal.value.value.fold(e => fail(e.message, budget), v => returnValue(v, budget - overheadCost))
        case None => fail(s"A definition of '$key' not found", budget)
      }

    // Evaluates the arguments left to right while complexity remains, then the function itself; an evaluated argument costs nothing.
    private def continueCall(f: CallFrame, u: Int): Unit = {
      while (u > 0 && f.remaining.nonEmpty && f.remaining.head.isInstanceOf[EVALUATED]) {
        f.values += f.remaining.head.asInstanceOf[EVALUATED]
        f.remaining = f.remaining.tail
      }
      if (u <= 0) incomplete(f)
      else if (f.remaining.nonEmpty) {
        val next = f.remaining.head
        f.remaining = f.remaining.tail
        push(f)
        next match {
          case call: FUNCTION_CALL =>
            val child = new CallFrame(call, f.scope)
            f.fc.function match {
              case user: FunctionHeader.User if functions.containsUser(user) => f.recordArgCall(child)
              case _                                                         =>
            }
            state = EVAL
            continueCall(child, u)
          case _ => evaluate(next, f.scope, u)
        }
      } else if (f.pendingArgs.nonEmpty) incomplete(f)
      else {
        val args = f.values.toList
        if (enableExecutionLog) logFunc(FUNCTION_CALL(f.fc.function, args), ctx, stdLibVersion, u, enableExecutionLog)
        evaluateFunction(f, args, u)
      }
    }

    private def evaluateFunction(f: CallFrame, args: List[EVALUATED], u: Int): Unit = {
      if (newMode) push(new NewModeFrame(f.fc.function, u))
      f.fc.function match {
        case native: FunctionHeader.Native => evaluateNativeFunction(f, native, args, u)
        case user: FunctionHeader.User =>
          functions.user(user) match {
            case Some(uf) =>
              val body = uf.ev[Id](ctx.ec.environment, f.startArgs)
              if (newMode) {
                val precalculated = u - uf.costByLibVersion(stdLibVersion).toInt
                push(new PrecalculatedFrame(precalculated))
                evaluate(body, bindArgs(uf.argList, args, f.scope), precalculated)
              } else evaluate(body, bindArgs(uf.argList, args, f.scope), u)
            case None =>
              findUserFunction(user.name, f.scope) match {
                case null => evaluateConstructor(args, u, user.name)
                case entry =>
                  val bodyScope = if (correctFunctionCallScope) entry.next else f.scope
                  evaluate(entry.declaration.body, bindArgs(entry.declaration.args, args, bodyScope), u)
              }
          }
      }
    }

    // Arguments are LETs holding their values, the later shadowing the earlier, as EvaluatorV2 wraps the function body in blocks.
    private def bindArgs(names: List[String], values: List[EVALUATED], scope: Scope): Scope = {
      var s  = scope
      var ns = names
      var vs = values
      while (ns.nonEmpty && vs.nonEmpty) {
        val cell = bind(new LetCell(ns.head, vs.head, s))
        cell.value = vs.head
        s = cell
        ns = ns.tail
        vs = vs.tail
      }
      s
    }

    private def evaluateNativeFunction(call: CallFrame, header: FunctionHeader.Native, args: List[EVALUATED], u: Int): Unit = {
      val native = functions.native(header.name)
      if (native == null) fail(s"function '$header' not found", u)
      else {
        val cost = native.costByLibVersion(stdLibVersion).toInt
        if (u < cost) incomplete(call)
        else {
          native.ev match {
            case f: Extended[Environment] =>
              // The legacy Coeval monad memoizes flatMap and starts a nested run loop when forced.
              val coeval = Coeval
                .defer(f.evaluate[Id](ctx.ec.environment, args, u - cost)(using summon[Monad[Id]], Coeval.catsSync))
                .map { case (result, unusedComplexity) =>
                  result.map { case (evaluated, log) =>
                    log.foreach { case (logItemName, logItemValue) => ctx.log(LET(logItemName, TRUE), logItemValue) }
                    evaluated
                  } -> unusedComplexity
                }
              suspended = Suspended(native, coeval)
            case f: Simple[Environment] =>
              // nativeResult without the tuple and closure it takes the outcome in
              var thrown: ExecutionError = null
              val result =
                try f.evaluate(ctx.ec.environment, args)
                catch { case NonFatal(e) => thrown = nativeException(native, e); null }
              if (thrown != null) fail(thrown, 0)
              else
                result match {
                  case Right(v) => returnValue(v, u - cost)
                  case Left(e) =>
                    val (error, unused) = nativeError(native, e, u - cost, limit, fixedThrownError)
                    fail(error, unused)
                }
          }
        }
      }
    }

    private def completeNative(result: Either[(ExecutionError, Int), (EVALUATED, Int)]): Unit =
      result match {
        case Right((v, u)) => returnValue(v, u)
        case Left((e, u))  => fail(e, u)
      }

    private def evaluateConstructor(args: List[EVALUATED], u: Int, name: String): Unit =
      ctx.ec.typeDefs.get(name) match {
        case Some(objectType: CASETYPEREF) =>
          val argsError = if (checkConstructorArgsTypes) constructorArgsTypesError(objectType, args) else None
          argsError match {
            case Some(e) => fail(e, u)
            case None    => returnValue(CaseObj(objectType, (objectType.fields.map(_._1) zip args).toMap), u)
          }
        case _ => fail(s"Function or type '$name' not found", u)
      }
  }
}

object ScopeEvaluator {
  enum Mode {
    // V2: EvaluatorV2 only. Scope: this evaluator. Check: this evaluator, then EvaluatorV2 on the same inputs, reporting any difference.
    case V2, Scope, Check
  }

  @volatile var mode: Mode = sys.props.get("waves.evaluator") match {
    case Some("scope") => Mode.Scope
    case Some("check") => Mode.Check
    case _             => Mode.V2
  }

  // Called with a description of a difference in check mode. The default also prints it: the exception may become a failed transaction.
  @volatile var onMismatch: String => Unit = { message =>
    System.err.println(s"EVALUATOR MISMATCH: $message")
    throw new IllegalStateException(message)
  }

  // Where EvaluatorV2 would stop with a partially evaluated tree.
  final case class Incomplete(unusedComplexity: Int)
  type Outcome = Either[(ExecutionError, Int), (EVALUATED, Int)] | Incomplete

  type Result = Either[(ExecutionError, Int, Log[Id]), (EXPR, Int, Log[Id])]

  def applyLimitedCoeval(
      expr: EXPR,
      logExtraInfo: ContractEvaluator.LogExtraInfo,
      limit: Int,
      ctx: EvaluationContext[Environment, Id],
      stdLibVersion: StdLibVersion,
      correctFunctionCallScope: Boolean,
      newMode: Boolean,
      checkConstructorArgsTypes: Boolean,
      enableExecutionLog: Boolean,
      fixedThrownError: Boolean,
      check: Boolean
  ): Coeval[Result] = {
    def evaluate(context: EvaluationContext[Environment, Id]): Coeval[Result] = {
      val log = ListBuffer[LogItem[Id]]()
      val loggedCtx =
        if (enableExecutionLog) EnabledLogEvaluationContext[Environment, Id](name => value => log.append((name, value)), context)
        else DisabledLogEvaluationContext[Environment, Id](context)
      val evaluator =
        new ScopeEvaluator(
          loggedCtx,
          stdLibVersion,
          limit,
          correctFunctionCallScope,
          newMode,
          enableExecutionLog,
          checkConstructorArgsTypes,
          fixedThrownError
        )
      Coeval
        .defer {
          EvaluatorV2.logCall(loggedCtx, logExtraInfo, expr, enableExecutionLog)
          evaluator.run(expr)
        }
        .attempt
        .map {
          case Left(e)              => Left((e.getMessage, limit, log.toList))
          case Right(Left((e, u)))  => Left((e, u, log.toList))
          case Right(Right((v, u))) => Right((v, u, log.toList))
          // The EXPR interface uses an unevaluated expression to signal incompleteness. Callers never resume it.
          case Right(Incomplete(u)) => Right((expr, u, log.toList))
        }
    }

    if (!check) evaluate(ctx)
    else {
      val environmentLog = new EnvironmentLog
      // Pure contexts (tests, the REPL) have no environment, just a placeholder.
      def withEnvironment(wrap: Environment[Id] => Environment[Id]) = (ctx.environment: Any) match {
        case environment: Environment[Id] @unchecked => ctx.copy(environment = wrap(environment))
        case _                                       => ctx
      }
      evaluate(withEnvironment(new RecordingEnvironment(_, environmentLog))).flatMap { result =>
        var replaying: ReplayingEnvironment = null
        val replayingCtx = withEnvironment { environment =>
          replaying = new ReplayingEnvironment(environment, environmentLog)
          replaying
        }
        EvaluatorV2
          .applyLimitedCoevalV2(
            expr,
            logExtraInfo,
            limit,
            replayingCtx,
            stdLibVersion,
            correctFunctionCallScope,
            newMode,
            checkConstructorArgsTypes,
            enableExecutionLog,
            fixedThrownError
          )
          .map { expected =>
            if (replaying != null && replaying.unreplayed != 0)
              onMismatch(s"EvaluatorV2 made ${replaying.unreplayed} environment calls fewer for $expr")
            val comparable = expected match {
              case Right((partial, u, log)) if !partial.isInstanceOf[EVALUATED] => Right((expr, u, log))
              case other                                                        => other
            }
            if (comparable != result) onMismatch(s"${difference(result, comparable)} for $expr")
            result
          }
      }
    }
  }

  private def difference(actual: Result, expected: Result): String = {
    def parts(r: Result)                             = r.fold({ case (e, u, l) => (Left(e), u, l) }, { case (v, u, l) => (Right(v), u, l) })
    val (actualValue, actualUnused, actualLog)       = parts(actual)
    val (expectedValue, expectedUnused, expectedLog) = parts(expected)
    if (actualValue != expectedValue) s"ScopeEvaluator returned $actualValue where EvaluatorV2 returned $expectedValue"
    else if (actualUnused != expectedUnused) s"ScopeEvaluator left $actualUnused complexity where EvaluatorV2 left $expectedUnused"
    else {
      val i = actualLog.lazyZip(expectedLog).toSeq.indexWhere { case (a, b) => a != b } match {
        case -1 => actualLog.length min expectedLog.length
        case i  => i
      }
      s"ScopeEvaluator logged ${actualLog.lift(i)} where EvaluatorV2 logged ${expectedLog.lift(i)} at log entry $i " +
        s"(${actualLog.length} and ${expectedLog.length} entries)"
    }
  }

  private final val BoundNamesWords = 16 // a power of 2

  private final val EVAL       = 0
  private final val RETURN     = 1
  private final val ERROR      = 2
  private final val INCOMPLETE = 3
  private final val RETRY      = 4

  // A scope is a chain of declarations, innermost first, like EvaluatorV2's list of enclosing blocks; null is the empty scope.
  private sealed abstract class Scope(val next: Scope) {
    // The nearest LET and FUNC from here on, so that a lookup of either skips the other: dApps interleave hundreds of both.
    def let: LetCell
    val func: FuncEntry
  }

  // A LET entered in a scope: evaluated at most once, in the scope it was declared in, like the LET node EvaluatorV2 writes its value into.
  private final class LetCell(val name: String, val expr: EXPR, next: Scope) extends Scope(next) with Pending {
    def let: LetCell     = this
    val func: FuncEntry  = if (next == null) null else next.func
    val hash: Int        = name.hashCode
    val previousLet      = if (next == null) null else next.let
    var value: EVALUATED = null
    var pending: Pending = null

    private var key: LET = null
    def logKey: LET = {
      if (key == null) key = LET(name, expr)
      key
    }
    def logKey_=(let: LET): Unit = key = let
  }

  private final class FuncEntry(val declaration: FUNC, next: Scope) extends Scope(next) {
    val let: LetCell    = if (next == null) null else next.let
    val func: FuncEntry = this
    val hash: Int       = declaration.name.hashCode
  }

  private sealed trait Pending
  private final case class Await(frame: Frame, child: Pending) extends Pending
  private final case class Ready(value: EVALUATED)             extends Pending

  private sealed abstract class Frame
  private final class RetryFrame(val call: CallFrame, val args: List[(Int, Pending)]) extends Frame
  private final class CallFrame(val fc: FUNCTION_CALL, val scope: Scope) extends Frame with Pending {
    // In reverse argument order. Each position reserves a slot in values until a later REF finishes it.
    var pendingArgs: List[(Int, Pending)] = Nil
    var remaining: List[EXPR]             = fc.args
    val values: ListBuffer[EVALUATED]     = ListBuffer.empty

    // The calls among the arguments, by position, once they are being evaluated.
    private var argCalls: List[(Int, CallFrame)] = Nil

    def recordArgCall(child: CallFrame): Unit = argCalls = (values.size, child) :: argCalls

    // The arguments as EvaluatorV2 passed them to a context function: the original expressions, except that it had written the evaluated
    // arguments into every call among them (`value` builds its error message from those).
    def startArgs: List[EXPR] =
      if (argCalls.isEmpty) fc.args
      else {
        var calls = argCalls.reverse
        var index = 0
        fc.args.map { arg =>
          val result = calls match {
            case (position, child) :: rest if position == index =>
              calls = rest
              FUNCTION_CALL(child.fc.function, child.values.toList)
            case _ => arg
          }
          index += 1
          result
        }
      }
  }
  private final class LetFrame(val cell: LetCell)                                extends Frame
  private final class IfFrame(val ifExpr: IF, val scope: Scope)                  extends Frame
  private final class GetterFrame(val field: String)                             extends Frame
  private final class NewModeFrame(val function: FunctionHeader, val limit: Int) extends Frame
  private final class PrecalculatedFrame(val unused: Int)                        extends Frame

  private final case class Suspended(function: NativeFunction[Environment], coeval: Coeval[(Either[ExecutionError, EVALUATED], Int)])

  private def letsOutsideFunctions(root: EXPR): java.util.IdentityHashMap[LET, Unit] = {
    val lets = new java.util.IdentityHashMap[LET, Unit]()
    val work = new java.util.ArrayDeque[EXPR]()
    work.push(root)
    while (!work.isEmpty) {
      work.pop() match {
        case b: BLOCK_DEF =>
          b.dec match {
            case let: LET =>
              lets.put(let, ())
              work.push(let.value)
            case _ =>
          }
          work.push(b.body)
        case i: IF             => work.push(i.cond); work.push(i.ifTrue); work.push(i.ifFalse)
        case g: GETTER         => work.push(g.expr)
        case fc: FUNCTION_CALL => fc.args.foreach(work.push)
        case _                 =>
      }
    }
    lets
  }

  private def findLet(key: String, hash: Int, scope: Scope): LetCell = {
    var cell = if (scope == null) null else scope.let
    while (cell != null && !(cell.hash == hash && cell.name.equals(key))) cell = cell.previousLet
    cell
  }

  private def findUserFunction(name: String, scope: Scope): FuncEntry = {
    val hash  = name.hashCode
    var entry = if (scope == null) null else scope.func
    while (entry != null && !(entry.hash == hash && entry.declaration.name.equals(name))) entry = if (entry.next == null) null else entry.next.func
    entry
  }

}
