package com.wavesplatform.lang.v1.evaluator.ctx

import com.wavesplatform.lang.v1.FunctionHeader

import scala.collection.mutable.ArrayBuffer

final class RuntimeFunctionMap[C[_[_]]] private (
    private val firstId: Int,
    private val natives: Array[NativeFunction[C]],
    private val users: Map[FunctionHeader.User, UserFunction[C]]
) {
  def native(id: Short): NativeFunction[C] = {
    val index = id.toInt - firstId
    if (index >= 0 && index < natives.length) natives(index) else null
  }

  def user(header: FunctionHeader.User): Option[UserFunction[C]] = users.get(header)

  def containsUser(header: FunctionHeader.User): Boolean = users.contains(header)

  def get(header: FunctionHeader): Option[BaseFunction[C]] = header match {
    case FunctionHeader.Native(id)   => Option(native(id))
    case header: FunctionHeader.User => user(header)
  }

  def values: Iterator[BaseFunction[C]] = natives.iterator.filter(_ != null) ++ users.valuesIterator

  lazy val size: Int = natives.count(_ != null) + users.size

  def withUser(function: UserFunction[C]): RuntimeFunctionMap[C] =
    new RuntimeFunctionMap(firstId, natives, users.updated(function.header, function))

  def ++(other: RuntimeFunctionMap[C]): RuntimeFunctionMap[C] =
    if ((natives eq other.natives) || other.natives.isEmpty) new RuntimeFunctionMap(firstId, natives, users ++ other.users)
    else if (natives.isEmpty) new RuntimeFunctionMap(other.firstId, other.natives, users ++ other.users)
    else RuntimeFunctionMap.from(values ++ other.values)
}

object RuntimeFunctionMap {
  def empty[C[_[_]]]: RuntimeFunctionMap[C] = new RuntimeFunctionMap(0, Array.empty[NativeFunction[C]], Map.empty)

  def from[C[_[_]]](functions: IterableOnce[BaseFunction[C]]): RuntimeFunctionMap[C] = {
    val natives = ArrayBuffer.empty[NativeFunction[C]]
    val users   = Map.newBuilder[FunctionHeader.User, UserFunction[C]]
    var firstId = Int.MaxValue
    var lastId  = Int.MinValue
    functions.iterator.foreach {
      case f: NativeFunction[C] =>
        val id = f.header.name.toInt
        firstId = math.min(firstId, id)
        lastId = math.max(lastId, id)
        natives += f
      case f: UserFunction[C] => users += f.header -> f
    }
    if (natives.isEmpty) firstId = 0
    val table = new Array[NativeFunction[C]](if (natives.isEmpty) 0 else lastId - firstId + 1)
    natives.foreach(f => table(f.header.name.toInt - firstId) = f)
    new RuntimeFunctionMap(firstId, table, users.result())
  }
}
