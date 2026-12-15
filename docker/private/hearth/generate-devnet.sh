#!/bin/bash
# Regenerates the synthetic DCAP kit the private node uses without TDX hardware (node/tests/src/test/resources/hearth/devnet).
# It keeps the TD report, QE report and attestation key of startboost/synthetic.quote and issues a new synthetic PKI,
# CRLs, TCB Info and QE Identity valid until 2036, so StartBoost works on a chain that runs on wall-clock time.
# Needs openssl 3 and python3. Private keys stay in a temporary directory and are deleted.
set -euo pipefail

root=$(git -C "$(dirname "$0")" rev-parse --show-toplevel)
fixtures=$root/node/tests/src/test/resources/hearth
src=$fixtures/startboost
out=$fixtures/devnet
from=20261201000000Z
until=20361130000000Z
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cd "$work"
mkdir -p "$out"

# Intel names start with CN in DER order, and DcapIssuer compares the exact name.
intel() { echo "/CN=$1/O=Intel Corporation/L=Santa Clara/ST=CA/C=US"; }
key() { openssl genpkey -algorithm EC -pkeyopt ec_paramgen_curve:P-256 -out "$1.key"; }

# Certificate profiles match startboost/ and what DcapIssuer.role and the PCK chain checks expect.
cat > ext.cnf <<'EOF'
[root]
basicConstraints = critical, CA:TRUE
keyUsage = critical, keyCertSign, cRLSign
subjectKeyIdentifier = hash
authorityKeyIdentifier = keyid
[pckCa]
basicConstraints = critical, CA:TRUE, pathlen:0
keyUsage = critical, keyCertSign, cRLSign
subjectKeyIdentifier = hash
authorityKeyIdentifier = keyid
[signer]
basicConstraints = critical, CA:FALSE
keyUsage = critical, digitalSignature
subjectKeyIdentifier = hash
authorityKeyIdentifier = keyid
[pck]
basicConstraints = critical, CA:FALSE
keyUsage = critical, digitalSignature
subjectKeyIdentifier = hash
authorityKeyIdentifier = keyid
EOF

# The PCK leaf carries the SGX extension (FMSPC, TCB components, PCE ID) of the quote's original leaf.
python3 - "$src/synthetic.quote" <<'EOF'
import struct, sys
q = open(sys.argv[1], 'rb').read()
auth = struct.unpack_from('<H', q, 1218)[0]
o = 1220 + auth
_, n = struct.unpack_from('<HI', q, o)
open('chain.pem', 'wb').write(q[o + 6:o + 6 + n])
EOF
openssl x509 -in chain.pem -outform DER -out old-pck.der
sgx=$(openssl asn1parse -inform DER -in old-pck.der | sed -n '/113741.1.13.1$/{n;p}' | sed 's/.*\[HEX DUMP\]://')
[ -n "$sgx" ] || { echo "SGX extension not found in the quote's PCK certificate" >&2; exit 1; }
echo "1.2.840.113741.1.13.1 = DER:$sgx" >> ext.cnf

key root
openssl req -new -x509 -key root.key -subj "/CN=Synthetic TDX Devnet Root" -not_before $from -not_after $until \
  -config <(printf '[req]\ndistinguished_name=dn\n[dn]\n'; cat ext.cnf) -extensions root -sha256 -out root.pem

child() { # name subject issuer extensions
  key "$1"
  openssl req -new -key "$1.key" -subj "$2" -out "$1.csr"
  openssl x509 -req -in "$1.csr" -CA "$3.pem" -CAkey "$3.key" -set_serial "0x$(openssl rand -hex 8)" \
    -not_before $from -not_after $until -extfile ext.cnf -extensions "$4" -sha256 -out "$1.pem"
}
child pckCa "$(intel "Intel SGX PCK Platform CA")" root pckCa
child signer "$(intel "Intel SGX TCB Signing")" root signer
child pck "$(intel "Intel SGX PCK Certificate")" pckCa pck

# Full CRLs with a CRL Number and no revocations, from a throwaway CA database.
crl() { # issuer out
  local db=$work/db-$1
  mkdir -p "$db"
  : > "$db/index.txt"
  echo 01 > "$db/crlnumber"
  cat > "$db/ca.cnf" <<EOF
[ca]
default_ca = ca_default
[ca_default]
database = $db/index.txt
crlnumber = $db/crlnumber
default_md = sha256
crl_extensions = crl_ext
[crl_ext]
authorityKeyIdentifier = keyid
EOF
  openssl ca -batch -config "$db/ca.cnf" -gencrl -cert "$1.pem" -keyfile "$1.key" \
    -crl_lastupdate $from -crl_nextupdate $until -out "$2.pem" 2> /dev/null
  openssl crl -in "$2.pem" -outform DER -out "$out/$2.der"
}
crl root root-crl
crl pckCa pck-crl

for c in root pckCa signer; do openssl x509 -in $c.pem -outform DER -out $c.der; done
cp root.der "$out/root.der"
cp pckCa.der "$out/pck-issuer.der"
cp signer.der "$out/tcb-signer.der"

# Raw r||s P-256 signature over a file.
sign() { # key in out
  openssl dgst -sha256 -sign "$1" -out sig.der "$2"
  python3 - sig.der "$3" <<'EOF'
import sys
d = open(sys.argv[1], 'rb').read()
def read_int(i):
    assert d[i] == 2
    n = d[i + 1]
    return int.from_bytes(d[i + 2:i + 2 + n], 'big'), i + 2 + n
assert d[0] == 0x30
r, i = read_int(2)
s, _ = read_int(i)
open(sys.argv[2], 'wb').write(r.to_bytes(32, 'big') + s.to_bytes(32, 'big'))
EOF
}

# Same TCB Info and QE Identity bodies with the new window; the contract verifies these exact bytes.
for name in tcb qe; do
  sed -e 's/"issueDate": *"[^"]*"/"issueDate":"2026-12-01T00:00:00Z"/' -e 's/"nextUpdate": *"[^"]*"/"nextUpdate":"2036-11-30T00:00:00Z"/' \
    "$src/$name.json" | tr -d '\n' > "$out/$name.json"
  sign signer.key "$out/$name.json" "$out/$name.sig"
done

# The quote keeps its TD report and attestation key; the QE report is re-signed by the new PCK leaf, whose chain replaces
# the old one. The TD report signature is redone by `hearth boost` for each challenge.
cat pck.pem pckCa.pem root.pem > newchain.pem
python3 - "$src/synthetic.quote" newchain.pem qe-report.bin <<'EOF'
import struct, sys
q = open(sys.argv[1], 'rb').read()
open(sys.argv[3], 'wb').write(q[770:770 + 384])
EOF
sign pck.key qe-report.bin qe-report.sig
python3 - "$src/synthetic.quote" newchain.pem qe-report.sig "$out/quote.bin" <<'EOF'
import struct, sys
q = bytearray(open(sys.argv[1], 'rb').read())
chain = open(sys.argv[2], 'rb').read()
sig = open(sys.argv[3], 'rb').read()
auth = struct.unpack_from('<H', q, 1218)[0]
inner = bytes(q[770:770 + 384]) + sig + q[1218:1220 + auth] + struct.pack('<HI', 5, len(chain)) + chain
signature = bytes(q[636:764]) + struct.pack('<HI', 6, len(inner)) + inner
open(sys.argv[4], 'wb').write(bytes(q[:632]) + struct.pack('<I', len(signature)) + signature)
EOF

cp "$src/test-attestation-key.pkcs8" "$out/attestation-key.pkcs8"
python3 - "$out" <<'EOF'
import hashlib, json, pathlib, sys
out = pathlib.Path(sys.argv[1])
quote = (out / 'quote.bin').read_bytes()
doc = {
    'app_id': 'devnet', 'compose_hash': '01' * 32, 'init_script_hashes': [],
    'instance_id': 'devnet', 'key_provider': 'kms', 'key_provider_id': '02', 'version': 3,
}
(out / 'mr-config.json').write_text(json.dumps(doc, separators=(',', ':')))
policy = {
    'os': [hashlib.sha256(quote[184:232] + quote[376:520]).hexdigest()],
    'compose': [doc['compose_hash']],
    'kms': [hashlib.sha256(bytes.fromhex(doc['key_provider_id'])).hexdigest()],
}
(out / 'policy.json').write_text(json.dumps(policy, indent=2) + '\n')
EOF
echo "Wrote $out"
