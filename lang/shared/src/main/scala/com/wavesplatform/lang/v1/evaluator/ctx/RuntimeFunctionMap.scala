package com.wavesplatform.lang.v1.evaluator.ctx

import com.wavesplatform.lang.v1.FunctionHeader

import scala.collection.immutable.AbstractMap

// Keep the index with the shared map so copies of an evaluation context can reuse it.
private[lang] final class RuntimeFunctionMap[C[_[_]]](underlying: Map[FunctionHeader, BaseFunction[C]])
    extends AbstractMap[FunctionHeader, BaseFunction[C]] {
  private val (firstId, natives) = {
    val entries = underlying.iterator.collect { case (FunctionHeader.Native(id), f) => id.toInt -> f }.toArray
    val first   = entries.iterator.map(_._1).minOption.getOrElse(0)
    val last    = entries.iterator.map(_._1).maxOption.getOrElse(-1)
    val table   = new Array[NativeFunction[C]](last - first + 1)
    entries.foreach { case (id, f) => table(id - first) = f.asInstanceOf[NativeFunction[C]] }
    (first, table)
  }

  def native(id: Short): NativeFunction[C] = {
    val index = id.toInt - firstId
    if (index >= 0 && index < natives.length) natives(index) else null
  }

  override def size: Int                                                          = underlying.size
  override def get(key: FunctionHeader): Option[BaseFunction[C]]                  = underlying.get(key)
  override def iterator: Iterator[(FunctionHeader, BaseFunction[C])]              = underlying.iterator
  override def removed(key: FunctionHeader): Map[FunctionHeader, BaseFunction[C]] = underlying.removed(key)

  override def updated[V >: BaseFunction[C]](key: FunctionHeader, value: V): Map[FunctionHeader, V] =
    underlying.updated(key, value)
}
