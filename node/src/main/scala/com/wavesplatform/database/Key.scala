package com.wavesplatform.database

import com.google.common.base.CaseFormat
import com.google.common.io.BaseEncoding
import com.wavesplatform.database.RDB.CF

abstract class Key[V](
    val name: String,
    val keyBytes: Array[Byte],
    val columnFamily: CF = CF.Default
) {
  def parse(bytes: Array[Byte]): V
  def encode(v: V): Array[Byte]

  override lazy val toString: String = s"$name(${BaseEncoding.base16().encode(keyBytes)})"

  override def equals(obj: Any): Boolean = obj match {
    case that: Key[?] => columnFamily == that.columnFamily && java.util.Arrays.equals(this.keyBytes, that.keyBytes)
    case _            => false
  }

  override def hashCode(): Int = 31 * columnFamily.ordinal + java.util.Arrays.hashCode(keyBytes)
}

object Key {
  private val converter   = CaseFormat.UPPER_CAMEL.converterTo(CaseFormat.LOWER_HYPHEN)
  private val keyTagToStr = KeyTag.values.sortBy(_.ordinal).map(v => converter.convert(v.toString))

  def apply[V](
      keyTag: KeyTag,
      keySuffix: Array[Byte],
      parser: Array[Byte] => V,
      encoder: V => Array[Byte]
  ): Key[V] =
    fromBytes(keyTag, keyTag.prefixBytes ++ keySuffix, parser, encoder)

  private[database] def fromBytes[V](
      keyTag: KeyTag,
      bytes: Array[Byte],
      parser: Array[Byte] => V,
      encoder: V => Array[Byte]
  ): Key[V] =
    new Key[V](keyTagToStr(keyTag.ordinal), bytes, keyTag.columnFamily) {
      override def parse(bytes: Array[Byte]): V = parser(bytes)
      override def encode(v: V): Array[Byte]    = encoder(v)
    }

  def opt[V](
      keyTag: KeyTag,
      keySuffix: Array[Byte],
      parser: Array[Byte] => V,
      encoder: V => Array[Byte]
  ): Key[Option[V]] =
    apply[Option[V]](
      keyTag,
      keySuffix,
      Option(_).map(parser),
      _.fold[Array[Byte]](Array.emptyByteArray)(encoder)
    )
}
