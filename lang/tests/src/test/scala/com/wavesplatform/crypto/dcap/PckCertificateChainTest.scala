package com.wavesplatform.crypto.dcap

import com.wavesplatform.crypto.dcap.DcapFixtures.*
import com.wavesplatform.test.FreeSpec

import java.nio.charset.StandardCharsets.US_ASCII
import java.util.Base64
import javax.security.auth.x500.X500Principal

class PckCertificateChainTest extends FreeSpec {
  private val begin                    = "-----BEGIN CERTIFICATE-----\n"
  private val end                      = "-----END CERTIFICATE-----\n"
  private val pem                      = new String(get(DcapQuote.parse(v4Frame("quotev4.hex"))).signature.certData.certData.arr, US_ASCII)
  private val blocks                   = pem.split(end).map(_ + end).toList
  private val List(leaf, issuer, root) = blocks: @unchecked
  private val der                      = Base64.getMimeDecoder.decode(leaf.stripPrefix(begin).stripSuffix(end))

  private def reject(input: String): Unit =
    PckCertificateChain.parse(input.getBytes(US_ASCII)) shouldBe Left("Invalid PCK certificate chain")

  private def encode(bytes: Array[Byte]): String =
    begin + Base64.getMimeEncoder(64, Array(10.toByte)).encodeToString(bytes) + "\n" + end

  "accepts the exact three Intel certificates in wire order" in {
    val chain = get(PckCertificateChain.parse(pem.getBytes(US_ASCII)))
    chain.map(cert => encode(cert.getEncoded)) shouldBe blocks
  }

  "rejects a BER true value and an explicitly encoded default false in the leaf extension critical flag" in {
    val flag = der.indexOfSlice(Array[Byte](1, 1, -1))
    flag should be >= 0
    for (value <- Seq[Byte](1, 0))
      withClue(s"critical = $value ") { reject(encode(der.updated(flag + 2, value)) + issuer + root) }
  }

  "requires byte-identical names at both links and on the self-issued root" in {
    val chain = get(PckCertificateChain.parse(pem.getBytes(US_ASCII)))
    for ((cert, i) <- chain.zipWithIndex) {
      val name    = cert.getIssuerX500Principal
      val encoded = name.getEncoded
      val changed = encoded.updated(encoded.indexOfSlice("Intel".getBytes(US_ASCII)), 'i'.toByte)
      new X500Principal(changed) shouldBe name

      val bytes = cert.getEncoded
      val block = encode(bytes.patch(bytes.indexOfSlice(encoded), changed, encoded.length))
      withClue(s"certificate $i ") { reject(blocks.updated(i, block).mkString) }
    }
  }

  "rejects missing, extra, repeated and reordered certificates" in {
    Seq("", leaf, leaf + issuer, pem + root, leaf + leaf + root, leaf + root + root, issuer + issuer + root).foreach(reject)
    blocks.permutations.filterNot(_ == blocks).foreach(order => reject(order.mkString))
  }

  "rejects NULs at every position, including after the last LF" in {
    for (i <- 0 to pem.length)
      withClue(s"offset $i ") { reject(pem.patch(i, "\u0000", 0)) }
    reject(pem + "\u0000" * 71)
    reject(pem.dropRight(1) + "\u0000")
  }

  "rejects surrounding and interleaved data, whitespace, comments and non-ASCII bytes" in {
    for (junk <- Seq(" ", "\t", "\n", "\r", "garbage", "# comment\n", "-----BEGIN CRL-----\n")) {
      reject(junk + pem)
      reject(leaf + junk + issuer + root)
      reject(leaf + issuer + junk + root)
      reject(pem + junk)
    }
    for (prefix <- Seq(Array(0xff.toByte), Array(0xef.toByte, 0xbb.toByte, 0xbf.toByte)))
      PckCertificateChain.parse(prefix ++ pem.getBytes(US_ASCII)).isLeft shouldBe true
  }

  "requires exact certificate labels, LF line endings and the final newline" in {
    Seq(
      pem.drop(1),
      pem.dropRight(1),
      pem.dropRight(end.length),
      pem.replace("\n", "\r\n"),
      pem.replace("\n", "\r"),
      pem.replaceFirst("BEGIN", "begin"),
      pem.replaceFirst("END", "end"),
      pem.replace("CERTIFICATE", "X509 CERTIFICATE"),
      pem.replaceFirst("CERTIFICATE", "CERTIFICATE "),
      pem.replace(begin, begin + "Header: value\n")
    ).foreach(reject)
  }

  "requires canonical Base64 wrapping, alphabet, padding and unused bits" in {
    val body = root.stripPrefix(begin).stripSuffix(end).stripSuffix("\n")
    body.endsWith("I=") shouldBe true
    Seq(
      "",
      body.replace("\n", ""),
      body.replace("\n", "\n\n"),
      body.patch(63, "\n", 0),
      body.patch(1, " ", 0),
      body.patch(1, "\t", 0),
      body.updated(0, '-'),
      body.updated(0, '_'),
      body.updated(2, '='),
      body.dropRight(1),
      body + "=",
      body.dropRight(2) + "J="
    ).foreach(invalid => reject(leaf + issuer + begin + invalid + "\n" + end))
  }

  "rejects raw DER, malformed DER, multiple objects, oversized payloads and DER suffixes" in {
    PckCertificateChain.parse(der).isLeft shouldBe true
    for (invalid <- Seq(Array[Byte](1), der.dropRight(1), der ++ der, der :+ 0.toByte, new Array[Byte](4097), leaf.getBytes(US_ASCII)))
      reject(encode(invalid) + issuer + root)
  }

  "rejects a terminal NUL from captured v4 and v5 chains" in {
    for (quote <- Seq(testnetQuote, get(DcapQuote.parse(bytes("quotev5.dat"))))) {
      val raw = quote.signature.certData.certData.arr
      raw.last shouldBe 0.toByte
      PckCertificateChain.parse(raw).isLeft shouldBe true
      get(PckCertificateChain.parse(raw.dropRight(1))).size shouldBe 3
    }
  }
}
