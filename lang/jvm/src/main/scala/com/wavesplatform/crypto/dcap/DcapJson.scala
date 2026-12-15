package com.wavesplatform.crypto.dcap

import cats.syntax.traverse.*
import com.fasterxml.jackson.databind.JsonNode
import com.wavesplatform.common.state.ByteStr
import com.wavesplatform.crypto.DcapCollateralMetadata
import com.wavesplatform.crypto.dcap.TdxTcbInfo.{TcbLevel, TcbStatus}

import java.util.HexFormat
import scala.jdk.CollectionConverters.*
import scala.util.Try

private[dcap] object DcapJson {
  def parse(bytes: Array[Byte]): Either[String, JsonNode] =
    Try(DcapCollateralMetadata.readJson(bytes)).toEither.left.map(_ => "Invalid DCAP JSON")

  extension (json: JsonNode) def \(name: String): JsonNode = json.path(name)

  def text(json: JsonNode, name: String): Either[String, String] =
    Either.cond(json.isTextual, json.textValue(), s"Invalid DCAP $name")

  def integer(json: JsonNode, name: String): Either[String, Int] =
    Either.cond(json.isIntegralNumber && json.canConvertToInt && json.intValue() >= 0, json.intValue(), s"Invalid DCAP $name")

  def hex(json: JsonNode, name: String): Either[String, ByteStr] =
    text(json, name).flatMap(value => Try(ByteStr(HexFormat.of().parseHex(value))).toEither.left.map(_ => s"Invalid DCAP $name"))

  def array(json: JsonNode, name: String): Either[String, Seq[JsonNode]] =
    Either.cond(json.isArray, json.elements().asScala.toVector, s"Invalid DCAP $name")

  def optionalArray(json: JsonNode, name: String): Either[String, Seq[JsonNode]] =
    if (json.isMissingNode) Right(Seq.empty) else array(json, name)

  def tcbLevel(json: JsonNode, valid: Set[TcbStatus]): Either[String, TcbLevel] =
    for {
      name       <- text(json \ "tcbStatus", "tcbStatus")
      status     <- TcbStatus.parse(name).filterOrElse(valid.contains, s"Unexpected TCB status $name")
      advisories <- optionalArray(json \ "advisoryIDs", "advisoryIDs").flatMap(_.traverse(text(_, "advisory ID")))
    } yield TcbLevel(status, advisories)

  def components(json: JsonNode, name: String, count: Int): Either[String, Seq[Int]] =
    array(json, name)
      .flatMap(_.traverse(component => integer(component \ "svn", name)))
      .filterOrElse(values => values.size == count && values.forall(_ <= 255), s"Invalid DCAP $name")

  def masked(value: ByteStr, mask: ByteStr): ByteStr =
    ByteStr(value.arr.zip(mask.arr).map((value, mask) => (value & mask).toByte))
}
