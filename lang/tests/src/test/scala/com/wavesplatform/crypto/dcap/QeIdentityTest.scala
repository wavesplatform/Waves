package com.wavesplatform.crypto.dcap

import com.wavesplatform.common.state.ByteStr
import com.wavesplatform.crypto.DcapCollateralMetadata
import com.wavesplatform.crypto.dcap.DcapFixtures.*
import com.wavesplatform.crypto.dcap.TdxTcbInfo.{TcbLevel, TcbStatus}
import com.wavesplatform.test.FreeSpec

import java.time.Instant

/** Ported from hearth-node-jvm 04956b2e6: the QE report of the Hearth testnet StartBoost quote against the QE Identity
  * testnet held for it.
  */
class QeIdentityTest extends FreeSpec {
  private val qeReport   = testnetQuote.signature.qeReportBody
  private val qeIdentity = get(QeIdentity.parse(signedBody("testnet-qe-identity.json", "enclaveIdentity")))

  "evaluate" - {
    "rates testnet's Quoting Enclave UpToDate" in {
      qeIdentity.evaluate(qeReport) shouldBe Right(TcbLevel(TcbStatus.UpToDate, Seq.empty))
    }

    "rates an older Quoting Enclave by the first level at or below its ISVSVN" in {
      val levels = qeIdentity.copy(tcbLevels =
        Seq(
          QeIdentity.Level(8, TcbLevel(TcbStatus.UpToDate, Seq.empty)),
          QeIdentity.Level(4, TcbLevel(TcbStatus.OutOfDate, Seq("INTEL-SA-00615")))
        )
      )
      levels.evaluate(qeReport) shouldBe Right(TcbLevel(TcbStatus.OutOfDate, Seq("INTEL-SA-00615")))
    }

    "rejects a Quoting Enclave below every level" in {
      qeIdentity.evaluate(qeReport.copy(isvSvn = 3)) shouldBe Left("QE ISVSVN 3 is below every TCB level")
    }

    "rejects a Quoting Enclave not signed by Intel" in {
      qeIdentity.evaluate(qeReport.copy(mrSigner = ByteStr(Array.fill[Byte](32)(1)))) shouldBe a[Left[?, ?]]
    }

    "rejects a different enclave product" in {
      qeIdentity.evaluate(qeReport.copy(isvProdId = qeReport.isvProdId + 1)) shouldBe a[Left[?, ?]]
    }

    "compares MISCSELECT and attributes under their masks" in {
      // Bit 0x04 of attribute byte 0 is masked out, bit 0x01 is not
      val maskedBit   = qeReport.sgxAttributes.arr.updated(0, (qeReport.sgxAttributes.arr(0) | 0x04).toByte)
      val unmaskedBit = qeReport.sgxAttributes.arr.updated(0, (qeReport.sgxAttributes.arr(0) ^ 0x01).toByte)
      qeIdentity.evaluate(qeReport.copy(sgxAttributes = ByteStr(maskedBit))).map(_.status) shouldBe Right(TcbStatus.UpToDate)
      qeIdentity.evaluate(qeReport.copy(sgxAttributes = ByteStr(unmaskedBit))) shouldBe a[Left[?, ?]]
      qeIdentity.evaluate(qeReport.copy(miscSelect = 1)) shouldBe a[Left[?, ?]]
    }
  }

  "metadata" - {
    "rejects the identity of an SGX Quoting Enclave" in {
      val sgxQe = new String(bytes("testnet-qe-identity.json")).replace("\"TD_QE\"", "\"QE\"").getBytes
      DcapCollateralMetadata.parse(1, json(sgxQe).get("enclaveIdentity")) shouldBe a[Left[?, ?]]
    }

    "reads the validity window" in {
      val (_, number, issuedAt, expiry) = get(DcapCollateralMetadata.parse(1, signedBody("testnet-qe-identity.json", "enclaveIdentity")))
      number shouldBe 20L
      Instant.ofEpochMilli(issuedAt) shouldBe Instant.parse("2026-10-14T04:33:08Z")
      Instant.ofEpochMilli(expiry) shouldBe Instant.parse("2026-11-13T04:33:08Z")
    }
  }
}
