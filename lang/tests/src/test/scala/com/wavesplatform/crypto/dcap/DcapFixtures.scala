package com.wavesplatform.crypto.dcap

import com.fasterxml.jackson.databind.JsonNode
import com.wavesplatform.common.state.ByteStr

import java.io.ByteArrayInputStream
import java.security.cert.{CertificateFactory, X509Certificate}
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

  lazy val testnetQuote: DcapQuote.Quote = get(DcapQuote.parse(hexFile("testnet-startboost-51018.hex")))

  def pckTcb(quote: DcapQuote.Quote): PckTcb = {
    val leaf = CertificateFactory
      .getInstance("X.509")
      .generateCertificate(new ByteArrayInputStream(quote.signature.certData.certData.arr))
      .asInstanceOf[X509Certificate]
    get(PckCertificate.tcb(leaf))
  }
}
