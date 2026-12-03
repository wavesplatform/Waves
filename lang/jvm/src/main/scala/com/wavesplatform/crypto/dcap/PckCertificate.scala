// Adapted from hearth-node-jvm 04956b2e6. See the MIT license in this directory.
package com.wavesplatform.crypto.dcap

import cats.syntax.either.*
import cats.syntax.traverse.*
import com.wavesplatform.common.state.ByteStr

import java.security.cert.X509Certificate
import scala.util.control.NonFatal

private[dcap] object PckCertificate {
  private val SgxExtensionOid = "1.2.840.113741.1.13.1"
  private val TcbOid          = "1.2.840.113741.1.13.1.2"
  private val PceIdOid        = "1.2.840.113741.1.13.1.3"
  private val FmspcOid        = "1.2.840.113741.1.13.1.4"
  private val PceSvnOid       = s"$TcbOid.17"
  private val CpuSvnCount     = 16

  def tcb(cert: X509Certificate): Either[String, PckTcb] =
    try {
      Option(cert.getExtensionValue(SgxExtensionOid)).toRight("PCK certificate has no SGX extension").flatMap { raw =>
        // Same double DER-encoding as crlNumber below: an OCTET STRING wrapping the SGX extension's own SEQUENCE
        // of SEQUENCE{OID, value} entries (RFC 5280-style extension list, Intel's own private OID tree). The TCB
        // entry nests one more such list, of the CPU SVN components and PCESVN.
        val entries = sgxEntries(org.bouncycastle.asn1.ASN1Sequence.getInstance(org.bouncycastle.asn1.ASN1OctetString.getInstance(raw).getOctets))
        def integer(entries: Map[String, org.bouncycastle.asn1.ASN1Encodable], oid: String) =
          entries.get(oid).map(org.bouncycastle.asn1.ASN1Integer.getInstance(_).intValueExact()).toRight(s"SGX extension has no $oid field")
        for {
          fmspc <- entries
            .get(FmspcOid)
            .map(v => ByteStr(org.bouncycastle.asn1.ASN1OctetString.getInstance(v).getOctets))
            .toRight("SGX extension has no FMSPC field")
          pceId <- entries
            .get(PceIdOid)
            .map(v => ByteStr(org.bouncycastle.asn1.ASN1OctetString.getInstance(v).getOctets))
            .toRight("SGX extension has no PCE ID field")
          tcb <- entries.get(TcbOid).map(v => sgxEntries(org.bouncycastle.asn1.ASN1Sequence.getInstance(v))).toRight("SGX extension has no TCB field")
          cpuSvn <- (1 to CpuSvnCount).toList.traverse(i => integer(tcb, s"$TcbOid.$i"))
          pceSvn <- integer(tcb, PceSvnOid)
          _ <- Either.raiseUnless(fmspc.size == 6 && pceId.size == 2 && cpuSvn.forall(n => n >= 0 && n <= 255) && pceSvn >= 0 && pceSvn <= 65535)(
            "Invalid PCK TCB fields"
          )
        } yield PckTcb(fmspc, pceId, cpuSvn, pceSvn)
      }
    } catch {
      case NonFatal(e) => Left(s"failed to read the TCB from PCK certificate: ${e.getMessage}")
    }

  private def sgxEntries(entries: org.bouncycastle.asn1.ASN1Sequence): Map[String, org.bouncycastle.asn1.ASN1Encodable] =
    (0 until entries.size()).map { i =>
      val entry = org.bouncycastle.asn1.ASN1Sequence.getInstance(entries.getObjectAt(i))
      org.bouncycastle.asn1.ASN1ObjectIdentifier.getInstance(entry.getObjectAt(0)).getId -> entry.getObjectAt(1)
    }.toMap

}
