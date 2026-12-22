package com.wavesplatform.crypto.dcap

import com.fasterxml.jackson.databind.JsonNode
import com.wavesplatform.common.state.ByteStr

import java.security.cert.X509Certificate
import java.util.HexFormat
import scala.util.Using

// Adapted from hearth-node-jvm 04956b2e6 (see resources/dcap/SOURCE.md).
private[dcap] object DcapFixtures {
  def bytes(name: String): Array[Byte] = Using.resource(getClass.getResourceAsStream(s"/dcap/$name"))(_.readAllBytes())

  def hexFile(name: String): Array[Byte] = HexFormat.of().parseHex(new String(bytes(name)).trim)

  def hex(s: String): ByteStr = ByteStr(HexFormat.of().parseHex(s))

  def json(name: String): JsonNode = json(bytes(name))

  def json(body: Array[Byte]): JsonNode = DcapJson.parse(body).fold(e => throw new IllegalArgumentException(e), identity)

  // The testnet fixtures are full PCS responses; Waves parses and signs only the inner object.
  def signedBody(name: String, field: String): JsonNode = json(name).get(field)

  def get[A](result: Either[String, A]): A = result.fold(e => throw new IllegalStateException(e), identity)

  // Extract the declared v4 frame from the original fixed-size capture buffers.
  def v4Frame(name: String): Array[Byte] = {
    val raw    = hexFile(name)
    val length = java.nio.ByteBuffer.wrap(raw).order(java.nio.ByteOrder.LITTLE_ENDIAN).getInt(632)
    raw.take(636 + length)
  }

  lazy val testnetQuote: DcapQuote.Quote = get(DcapQuote.parse(v4Frame("testnet-startboost-51018.hex")))

  def terminatedChain(quote: DcapQuote.Quote): Vector[X509Certificate] = {
    val pem = quote.signature.certData.certData.arr
    require(pem.last == 0)
    get(PckCertificateChain.parse(pem.dropRight(1)))
  }

  def pckTcb(quote: DcapQuote.Quote): PckTcb = get(PckCertificate.tcb(terminatedChain(quote).head))
}
