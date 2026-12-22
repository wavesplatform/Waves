package com.wavesplatform.crypto

import com.fasterxml.jackson.core.{JsonFactory, StreamReadConstraints, StreamReadFeature}
import com.fasterxml.jackson.databind.{DeserializationFeature, JsonNode, ObjectMapper}

import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Instant
import java.util.HexFormat
import scala.util.control.NonFatal

private[wavesplatform] object DcapCollateralMetadata {
  private val mapper = new ObjectMapper(
    JsonFactory
      .builder()
      .streamReadConstraints(StreamReadConstraints.builder().maxNestingDepth(32).maxNumberLength(32).build())
      .enable(StreamReadFeature.STRICT_DUPLICATE_DETECTION)
      .build()
  ).enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS)

  def readJson(body: Array[Byte]): JsonNode =
    mapper.readTree(UTF_8.newDecoder().decode(ByteBuffer.wrap(body)).toString)

  def parse(kind: Long, body: Array[Byte]): Either[String, (Array[Byte], Long, Long, Long)] =
    try parse(kind, readJson(body))
    catch {
      case NonFatal(_) => Left("Invalid DCAP collateral JSON or timestamp")
    }

  def parse(kind: Long, json: JsonNode): Either[String, (Array[Byte], Long, Long, Long)] = try {
    def integer(name: String): Either[String, Long] =
      Option(json.get(name)).filter(n => n.isIntegralNumber && n.canConvertToLong).map(_.longValue()).toRight(s"Invalid DCAP $name")

    def text(name: String): Either[String, String] =
      Option(json.get(name)).filter(_.isTextual).map(_.textValue()).toRight(s"Invalid DCAP $name")

    def timestamp(name: String): Either[String, Long] =
      text(name).map(value => Instant.parse(value).toEpochMilli)

    for {
      _       <- Either.cond(json.isObject, (), "Expected one DCAP JSON object")
      id      <- text("id")
      version <- integer("version")
      fmspc <- (kind, id, version) match {
        case (0L, "TDX", 3L) =>
          text("fmspc").flatMap(value =>
            Either.cond(
              value.length == 12 && value.forall(c => "0123456789abcdefABCDEF".contains(c)),
              HexFormat.of().parseHex(value),
              "Invalid DCAP FMSPC"
            )
          )
        case (1L, "TD_QE", 2L) => Right(Array.emptyByteArray)
        case _                 => Left("Unsupported DCAP collateral profile")
      }
      number   <- integer("tcbEvaluationDataNumber").filterOrElse(_ >= 0, "Invalid DCAP evaluation number")
      issuedAt <- timestamp("issueDate")
      expiry   <- timestamp("nextUpdate")
      _        <- Either.cond(issuedAt <= expiry, (), "Invalid DCAP validity window")
    } yield (fmspc, number, issuedAt, expiry)
  } catch {
    case NonFatal(_) => Left("Invalid DCAP collateral JSON or timestamp")
  }
}
