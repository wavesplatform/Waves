---
purpose: Consensus encoding of TDX quotes and embedded PCK certificate chains for Ride V10
---

# TDX quote and PCK certificate chain encoding

Both `tdxQuoteCollateralKeys` and `verifyTdxQuote` enforce these Waves rules before using any certificate. They narrow the [Intel TDX DCAP quote format](https://download.01.org/intel-sgx/latest/dcap-latest/linux/docs/Intel_TDX_DCAP_Quoting_Library_API.pdf#page=39) to one PEM representation. A verifier must reject invalid input without trimming, skipping bytes, reordering certificates or repairing lengths.

## Framing

The input contains exactly one TDX quote of at most 16,384 bytes. All lengths are little-endian byte counts. The unsigned 32-bit signature data length must account for every byte after that length field. The v4 and v5 signature contains a 64-byte signature, a 64-byte attestation public key and one type 6 certification record. A certification record has a 16-bit type, a 32-bit payload length and exactly that many payload bytes.

The type 6 payload contains the 384-byte QE report, 64-byte signature, 16-bit authentication data length, authentication data and one type 5 certification record. The type 5 record must end at the end of the type 6 payload, which must end at the end of the signature data. Reject truncation, overflow and any unused bytes at every level, including zero padding.

## Type 5 payload

Concatenate exactly three ASCII PEM blocks in order, PCK leaf, PCK issuer CA and root CA. Every block has this encoding, where LF is one byte 0x0a.

1. Write the literal `-----BEGIN CERTIFICATE-----` followed by LF.
2. Encode one DER X.509 certificate of at most 4,096 bytes in standard RFC 4648 Base64 with required `=` padding and zero unused bits. Split into lines of 64 characters. The final line contains 4 to 64 characters in multiples of four. End every line with LF.
3. Write the literal `-----END CERTIFICATE-----` followed by LF, including for the root.

The next block starts immediately after the preceding LF. The root's final LF ends the payload. Reject NUL anywhere in the PEM, CRLF, blank lines, headers, comments, BOMs, non-ASCII bytes, whitespace within lines and any prefix or suffix. The decoded bytes must parse as one certificate, consume the entire buffer and match the DER encoding of the reconstructed X.509 certificate byte for byte. Omit default fields such as an extension's critical flag when false. Zero bytes within decoded DER are legal.

The leaf must be an end entity. The two CAs must be distinct. The DER bytes of each child's issuer name must equal those of its parent's subject name. The root's issuer and subject must also be byte-identical. Do not normalize case, whitespace or ASN.1 string types. The root DER must equal the root supplied to the Ride function. The registry supplies its configured trust anchor. Parsing alone does not authenticate the chain. Collateral lookup validates the issuer against the root and root CRL. Full verification also checks the leaf, PCK CRL, report signatures, key binding and TCB policy.

## Producer example

[Hearth block 5028](http://94.130.105.239:5520/blocks/at/5028), transaction `c39962356151826106627d4b4396adae555bae23a3c5b8317fbd035ec7b097e9`, contains a 5,006-byte buffer. Using zero-based half-open ranges, the PEM occupies [1258, 4935), one NUL at 4935 belongs to type 5, and [4936, 5006) lies outside the declared quote. Both forms of padding are forbidden.

For this v4 sample with 32 authentication bytes, a producer can discard the 70 spare buffer bytes, remove the single PEM terminator and update these unsigned lengths before signing the upload. Other report versions and authentication lengths can move the fields.

| Offset | Field | Captured | Canonical |
| ---: | --- | ---: | ---: |
| 632 | Signature data length | 4300 | 4299 |
| 766 | Type 6 payload length | 4166 | 4165 |
| 1254 | Type 5 payload length | 3678 | 3677 |

The resulting quote is 4,935 bytes. The quote signature covers the header and TD report. The PCK signature covers the QE report. Neither covers these lengths or the PEM representation. Keep both reports and all certificate DER bytes intact.

## Verification

Run `sbt 'lang-tests/testOnly com.wavesplatform.crypto.dcap.*;node-tests/testOnly *CollateralRegistrationTest'`. The tests retain the original capture buffers, check each rejection separately and verify both normalized dstack quotes using historical Intel collateral.
