package com.wavesplatform.crypto.dcap

import com.wavesplatform.crypto.dcap.DcapFixtures.*
import com.wavesplatform.test.FreeSpec

import java.io.ByteArrayInputStream
import java.security.cert.{CertificateFactory, X509Certificate}
import scala.jdk.CollectionConverters.*

/** Ported from the pckTcb cases of hearth-node-jvm 04956b2e6 IntelPkiTest, whose expected values were cross-checked
  * there with `openssl asn1parse` on each leaf's SGX extension. The CRL and chain cases of that suite map to the V10
  * collateral registration tests in node-tests.
  */
class PckCertificateTest extends FreeSpec {
  private def chain(name: String): Seq[X509Certificate] = {
    val quote = get(DcapQuote.parse(hexFile(name)))
    CertificateFactory
      .getInstance("X.509")
      .generateCertificates(new ByteArrayInputStream(quote.signature.certData.certData.arr))
      .asScala
      .toSeq
      .map(_.asInstanceOf[X509Certificate])
  }

  "tcb" - {
    "reads the FMSPC of a PCK leaf" in {
      get(PckCertificate.tcb(chain("quotev3.hex").head)).fmspc shouldBe hex("00606a000000")
    }

    "reads the platform's TCB components of a PCK leaf" in {
      get(PckCertificate.tcb(chain("testnet-startboost-51018.hex").head)) shouldBe PckTcb(
        hex("b0c06f000000"),
        hex("0000"),
        Seq(4, 4, 2, 2, 4, 1, 0, 5, 0, 0, 0, 0, 0, 0, 0, 0),
        11
      )
    }

    "rejects a certificate with no SGX extension" in {
      PckCertificate.tcb(chain("testnet-startboost-51018.hex").last) shouldBe Left("PCK certificate has no SGX extension")
    }
  }
}
