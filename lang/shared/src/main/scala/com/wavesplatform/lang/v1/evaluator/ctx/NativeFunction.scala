package com.wavesplatform.lang.v1.evaluator.ctx

import cats.Monad
import cats.syntax.applicative.*
import com.wavesplatform.lang.ExecutionError
import com.wavesplatform.lang.directives.DirectiveDictionary
import com.wavesplatform.lang.directives.values.StdLibVersion
import com.wavesplatform.lang.v1.FunctionHeader
import com.wavesplatform.lang.v1.compiler.Terms.{EVALUATED, EXPR}
import com.wavesplatform.lang.v1.compiler.Types.*
import com.wavesplatform.lang.v1.evaluator.{ContextfulNativeFunction, ContextfulUserFunction}

import scala.annotation.meta.field
import scala.collection.SortedMap
import scala.collection.immutable.TreeMap
import scala.scalajs.js.annotation.*

sealed abstract class BaseFunction[C[_[_]]] {
  @JSExport def signature: FunctionTypeSignature
  @JSExport def header: FunctionHeader = signature.header
  @JSExport def name: String
  @JSExport def args: Seq[String]
  @JSExport def deprecated: Boolean = false

  val costByLibVersionMap: SortedMap[StdLibVersion, Long]

  // Asked for every function call a script makes, so the cost per version is kept by version id; -1 where the map has none.
  private lazy val costsById: Array[Long] = {
    val versions = DirectiveDictionary[StdLibVersion].all
    val costs    = Array.fill(versions.map(_.id).max + 1)(-1L)
    versions.foreach { v =>
      costByLibVersionMap.get(v).orElse(costByLibVersionMap.maxBefore(v).map(_._2)).foreach(cost => costs(v.id) = cost)
    }
    costs
  }

  def costByLibVersion(version: StdLibVersion): Long = {
    val costs = costsById
    if (version.id < costs.length && costs(version.id) >= 0) costs(version.id) else costOf(version)
  }

  private def costOf(version: StdLibVersion): Long =
    costByLibVersionMap.get(version) match {
      case Some(cost) => cost
      case None =>
        costByLibVersionMap
          .maxBefore(version)
          .fold(throw new IllegalArgumentException(s"requirement failed: $name $signature ver=$version, cost=$costByLibVersionMap"))(_._2)
    }
}

object BaseFunction {
  implicit def header[C[_[_]]](bf: BaseFunction[C]): FunctionHeader = bf.header
}

@JSExportTopLevel("FunctionTypeSignature")
case class FunctionTypeSignature(result: TYPE, args: Seq[(String, TYPE)], header: FunctionHeader)

@JSExportTopLevel("NativeFunction")
case class NativeFunction[C[_[_]]](
    name: String,
    costByLibVersionMap: SortedMap[StdLibVersion, Long],
    signature: FunctionTypeSignature,
    ev: ContextfulNativeFunction[C],
    args: Seq[String]
) extends BaseFunction[C] {
  final override val header: FunctionHeader.Native = signature.header match {
    case header: FunctionHeader.Native => header
    case other                         => throw new IllegalArgumentException(s"Native function '$name' has a non-native header: $other")
  }
}

object NativeFunction {
  def withEnvironment[C[_[_]]](name: String, cost: Long, internalName: Short, resultType: TYPE, args: (String, TYPE)*)(
      ev: ContextfulNativeFunction[C]
  ): NativeFunction[C] =
    new NativeFunction(
      name = name,
      costByLibVersionMap = TreeMap.from(DirectiveDictionary[StdLibVersion].all.map(_ -> cost)),
      signature = FunctionTypeSignature(result = resultType, args = args.map(a => (a._1, a._2)), header = FunctionHeader.Native(internalName)),
      ev = ev /*ev.orElse { case _ => "Passed argument with wrong type".asLeft[EVALUATED].pure[F] }(_, _)*/,
      args = args.map(_._1)
    )

  def withEnvironment[C[_[_]]](
      name: String,
      costByLibVersion: Map[StdLibVersion, Long],
      internalName: Short,
      resultType: TYPE,
      args: (String, TYPE)*
  )(ev: ContextfulNativeFunction[C]): NativeFunction[C] =
    new NativeFunction(
      name = name,
      TreeMap.from(costByLibVersion),
      signature = FunctionTypeSignature(result = resultType, args = args.map(a => (a._1, a._2)), header = FunctionHeader.Native(internalName)),
      ev = ev,
      args = args.map(_._1)
    )

  def apply[C[_[_]]](name: String, cost: Long, internalName: Short, resultType: TYPE, args: (String, TYPE)*)(
      evl: List[EVALUATED] => Either[ExecutionError, EVALUATED]
  ): NativeFunction[C] =
    withEnvironment[C](name, cost, internalName, resultType, args*)(new ContextfulNativeFunction.Simple[C](name, resultType, args.toSeq) {
      override def evaluate[F[_]: Monad](env: C[F], args: List[EVALUATED]): F[Either[ExecutionError, EVALUATED]] =
        evl(args).pure[F]
    })

  def apply[C[_[_]]](name: String, costByLibVersion: Map[StdLibVersion, Long], internalName: Short, resultType: TYPE, args: (String, TYPE)*)(
      evl: List[EVALUATED] => Either[ExecutionError, EVALUATED]
  ): NativeFunction[C] =
    withEnvironment[C](name, costByLibVersion, internalName, resultType, args*)(new ContextfulNativeFunction.Simple[C](name, resultType, args.toSeq) {
      override def evaluate[F[_]: Monad](env: C[F], args: List[EVALUATED]): F[Either[ExecutionError, EVALUATED]] =
        evl(args).pure[F]
    })
}

@JSExportTopLevel("UserFunction")
case class UserFunction[C[_[_]]](
    name: String,
    @(JSExport @field) internalName: String,
    costByLibVersionMap: SortedMap[StdLibVersion, Long],
    signature: FunctionTypeSignature,
    ev: ContextfulUserFunction[C],
    args: Seq[String]
) extends BaseFunction[C] {
  final override val header: FunctionHeader.User = signature.header match {
    case header: FunctionHeader.User => header
    case other                       => throw new IllegalArgumentException(s"User function '$name' has a non-user header: $other")
  }

  // The evaluator needs the names as a List on every call.
  private[lang] val argList: List[String] = args.toList
}

object UserFunction {
  def withEnvironment[C[_[_]]](name: String, cost: Long, resultType: TYPE, args: (String, TYPE)*)(ev: ContextfulUserFunction[C]): UserFunction[C] =
    UserFunction.withEnvironment(
      name = name,
      internalName = name,
      TreeMap.from(DirectiveDictionary[StdLibVersion].all.map(_ -> cost)),
      resultType,
      args*
    )(ev)

  def apply[C[_[_]]](name: String, cost: Long, resultType: TYPE, args: (String, TYPE)*)(ev: EXPR): UserFunction[C] =
    UserFunction.withEnvironment[C](name, cost, resultType, args*)(new ContextfulUserFunction[C] {
      override def apply[F[_]: Monad](context: C[F], startArgs: List[EXPR]): EXPR = ev
    })

  def deprecated[C[_[_]]](name: String, cost: Long, resultType: TYPE, args: (String, TYPE)*)(ev: EXPR): UserFunction[C] =
    UserFunction.deprecated(name, name, TreeMap.from(DirectiveDictionary[StdLibVersion].all.map(_ -> cost)), resultType, args*)(ev)

  def apply[C[_[_]]](name: String, costByLibVersion: Map[StdLibVersion, Long], resultType: TYPE, args: (String, TYPE)*)(ev: EXPR): UserFunction[C] =
    UserFunction(name, name, TreeMap.from(costByLibVersion), resultType, args*)(ev)

  def apply[C[_[_]]](name: String, internalName: String, cost: Long, resultType: TYPE, args: (String, TYPE)*)(ev: EXPR): UserFunction[C] =
    UserFunction.withEnvironment[C](name, internalName, DirectiveDictionary[StdLibVersion].all.map(_ -> cost).toMap, resultType, args*)(
      ContextfulUserFunction.pure[C](ev)
    )

  def withEnvironment[C[_[_]]](
      name: String,
      internalName: String,
      costByLibVersion: Map[StdLibVersion, Long],
      resultType: TYPE,
      args: (String, TYPE)*
  )(ev: ContextfulUserFunction[C]): UserFunction[C] =
    new UserFunction(
      name = name,
      internalName = internalName,
      costByLibVersionMap = TreeMap.from(costByLibVersion),
      signature = FunctionTypeSignature(result = resultType, args = args.map(a => (a._1, a._2)), header = FunctionHeader.User(internalName, name)),
      ev = ev,
      args = args.map(_._1)
    )

  def apply[C[_[_]]](
      name: String,
      internalName: String,
      costByLibVersion: Map[StdLibVersion, Long],
      resultType: TYPE,
      args: (String, TYPE)*
  )(ev: EXPR): UserFunction[C] =
    withEnvironment[C](name, internalName, costByLibVersion, resultType, args*)(
      ContextfulUserFunction.pure[C](ev)
    )

  def deprecated[C[_[_]]](
      name: String,
      internalName: String,
      costByLibVersion: Map[StdLibVersion, Long],
      resultType: TYPE,
      args: (String, TYPE)*
  )(ev: EXPR): UserFunction[C] =
    new UserFunction[C](
      name = name,
      internalName = internalName,
      costByLibVersionMap = TreeMap.from(costByLibVersion),
      signature = FunctionTypeSignature(result = resultType, args = args.map(a => (a._1, a._2)), header = FunctionHeader.User(internalName, name)),
      ContextfulUserFunction.pure[C](ev),
      args = args.map(_._1)
    ) {
      override def deprecated = true
    }
}
