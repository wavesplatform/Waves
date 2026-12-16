package com.wavesplatform.database

import com.google.common.base.CaseFormat
import com.google.common.io.BaseEncoding
import org.rocksdb.ColumnFamilyHandle

abstract class Key[V](
    val name: String,
    val keyBytes: Array[Byte],
    val columnFamilyHandle: Option[ColumnFamilyHandle] = None
) {
  def parse(bytes: Array[Byte]): V
  def encode(v: V): Array[Byte]

  override lazy val toString: String = s"$name(${BaseEncoding.base16().encode(keyBytes)})"

  override def equals(obj: Any): Boolean = obj match {
    case that: Key[?] => java.util.Arrays.equals(this.keyBytes, that.keyBytes)
    case _            => false
  }

  override def hashCode(): Int = java.util.Arrays.hashCode(keyBytes)
}

object Key {
  private val converter   = CaseFormat.UPPER_CAMEL.converterTo(CaseFormat.LOWER_HYPHEN)
  private val keyTagToStr = KeyTag.values.sortBy(_.ordinal).map(v => converter.convert(v.toString))

  def apply[V](
      keyTag: KeyTag,
      keySuffix: Array[Byte],
      parser: Array[Byte] => V,
      encoder: V => Array[Byte],
      cfh: Option[ColumnFamilyHandle] = None
  ): Key[V] =
    fromBytes(keyTag, keyTag.prefixBytes ++ keySuffix, parser, encoder, cfh)

  private[database] def fromBytes[V](
      keyTag: KeyTag,
      bytes: Array[Byte],
      parser: Array[Byte] => V,
      encoder: V => Array[Byte],
      cfh: Option[ColumnFamilyHandle]
  ): Key[V] =
    new Key[V](keyTagToStr(keyTag.ordinal), bytes, cfh) {
      override def parse(bytes: Array[Byte]): V = parser(bytes)
      override def encode(v: V): Array[Byte]    = encoder(v)
    }

  def opt[V](
      keyTag: KeyTag,
      keySuffix: Array[Byte],
      parser: Array[Byte] => V,
      encoder: V => Array[Byte],
      cfh: Option[ColumnFamilyHandle] = None
  ): Key[Option[V]] =
    apply[Option[V]](
      keyTag,
      keySuffix,
      Option(_).map(parser),
      _.fold[Array[Byte]](Array.emptyByteArray)(encoder),
      cfh
    )
}
