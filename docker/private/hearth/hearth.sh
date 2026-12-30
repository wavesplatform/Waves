#!/bin/bash
# Deploys and drives the Hearth registry dApp on the private node through its REST API and wallet.
set -euo pipefail

NODE=${HEARTH_NODE:-http://localhost:6869}
API_KEY=${HEARTH_API_KEY:-waves-private-node}
HOME_DIR=${HEARTH_HOME:-/usr/share/waves/hearth}
CONTRACT=${HEARTH_CONTRACT:-$HOME_DIR/collateral.ride}
DEVNET=$HOME_DIR/devnet
STATE=${HEARTH_STATE:-/var/lib/waves/hearth}
# Wallet account 1 of the private node seed; waves.conf names it as hearth-registry-address.
DAPP=${HEARTH_DAPP:-3MGqWUDyZuENhGUK7MqcavBbgtTgfMeDzUW}
RICH=${HEARTH_RICH:-3M4qwDomRabJKLZxuXhwfqLApQkU592nWxF}
WAVES=100000000

usage() {
  cat << EOF
Usage: hearth <command> [options]

  up    Run setup, collateral and commit with the devnet defaults: a registry that accepts the bundled synthetic quote.

  setup [--root devnet|intel|FILE] [--policy FILE] [--supply N] [--recipient ADDRESS]
        Fund the registry account, deploy the contract (or upgrade it when the source changed) and call its one-time
        setup: the DCAP root certificate, the three StartBoost allowlists and the initial Cred supply.
        --root devnet (default) uses the bundled synthetic PKI and policy.
        --root intel trusts the Intel SGX Root CA and requires --policy.
        --supply is in the smallest Cred unit (8 decimals, default 1000000.00000000) and goes to --recipient
        (default: the miner account).
  policy FILE
        Replace all three StartBoost allowlists. The JSON file has os, compose and kms arrays of 32-byte hex values.
        OS entries hash MRTD || RTMR0 || RTMR1 || RTMR2. KMS entries hash the hex-decoded key_provider_id.
  collateral [DIR]
        Register DCAP collateral from DIR (default: the devnet kit): root-crl.der, pck-issuer.der, pck-crl.der,
        tcb-signer.der, tcb.json + tcb.sig and qe.json + qe.sig (exact signed PCS bodies, raw 64-byte r||s
        signatures). Rerun it with fresh files before they expire.
  commit [--watch] [ADDRESS...]
        Commit the given wallet accounts (default: the miner) to the next generation period.
        Once anyone commits, only committed generators mine, so keep the miner committed every period:
        --watch keeps committing as each period opens.
  boost [--validator ADDRESS]
        Devnet only: bind the synthetic quote to a fresh challenge and a new enclave key, and register the enclave
        for the next period with the miner as operator. The validator (default: the miner) is committed first.
        The enclave's Ed25519 private key is saved under $STATE for signing settlements.
  status
        Show the registry address, balance, script complexity, Cred asset, root and StartBoost allowlists.

Environment: HEARTH_NODE ($NODE), HEARTH_API_KEY, HEARTH_CONTRACT ($CONTRACT).
EOF
}

die() {
  echo "hearth: $*" >&2
  exit 1
}
log() { echo "==> $*" >&2; }

api_get() { curl -sSf "$NODE$1"; }

# Prints the response body; fails with the node's error message on a non-2xx status.
api_post() {
  local path=$1 body=$2 content=${3:-application/json} out status
  out=$(curl -sS -w '\n%{http_code}' -X POST -H "X-API-Key: $API_KEY" -H "Content-Type: $content" --data-binary "$body" "$NODE$path")
  status=${out##*$'\n'}
  out=${out%$'\n'*}
  [[ $status == 2* ]] || die "POST $path failed ($status): $out"
  printf '%s' "$out"
}

wait_for_node() {
  for _ in $(seq 1 120); do
    curl -sf "$NODE/node/status" > /dev/null && return
    sleep 1
  done
  die "node API at $NODE is not up"
}

# Broadcasts a signed transaction and waits until it is in a block.
broadcast() {
  local id info attempts=${2:-60}
  id=$(api_post /transactions/broadcast "$1" | jq -r .id)
  for _ in $(seq 1 "$attempts"); do
    if info=$(curl -sf "$NODE/transactions/info/$id"); then
      [ "$(jq -r '.applicationStatus // "succeeded"' <<< "$info")" = succeeded ] || die "transaction $id failed: $info"
      echo "$id"
      return
    fi
    sleep 1
  done
  die "transaction $id was not confirmed after $attempts checks"
}

# Signs the transaction with the wallet key of its sender, then broadcasts it.
submit() { broadcast "$(api_post /transactions/sign "$1")"; }

b64() { openssl base64 -A -in "$1"; }
sha256_b64() { openssl dgst -sha256 -binary "$1" | openssl base64 -A; }
hex_b64() { printf '%s' "$1" | sed 's/../\\x&/g' | xargs -0 printf | openssl base64 -A; }
# The node prints binary values as base64 with a prefix; invoke and data requests take plain base64.
plain_b64() { sed 's/^base64://'; }

bin_arg() { jq -n --arg v "$1" '{type: "binary", value: $v}'; }
str_arg() { jq -n --arg v "$1" '{type: "string", value: $v}'; }
int_arg() { jq -n --argjson v "$1" '{type: "integer", value: $v}'; }

# Invokes a registry callable: invoke SENDER FUNCTION FEE ARG...
invoke() {
  local sender=$1 fn=$2 fee=$3
  shift 3
  submit "$(jq -n --arg s "$sender" --arg d "$DAPP" --arg fn "$fn" --argjson fee "$fee" --argjson args "$(jq -s . <<< "$*")" \
    '{type: 16, version: 2, sender: $s, dApp: $d, call: {function: $fn, args: $args}, payment: [], fee: $fee}')"
}

# Stores FILE as a binary Data entry of the miner account under KEY, for callables that take (source, dataKey).
upload() {
  local key=$1 file=$2 size
  size=$(wc -c < "$file")
  [ "$size" -le 32767 ] || die "$file is larger than a binary data entry"
  submit "$(jq -n --arg s "$RICH" --arg k "$key" --arg v "$(b64 "$file")" --argjson fee $(((size + ${#key} + 1023) / 1024 * 100000 + 100000)) \
    '{type: 12, version: 2, sender: $s, data: [{key: $k, type: "binary", value: $v}], fee: $fee}')" > /dev/null
}

ensure_dapp_in_wallet() {
  if ! api_get /addresses | jq -e --arg a "$DAPP" 'index($a)' > /dev/null; then
    api_post /addresses '' > /dev/null
    api_get /addresses | jq -e --arg a "$DAPP" 'index($a)' > /dev/null ||
      die "$DAPP is not in the node wallet: is HEARTH_DAPP the wallet's account 1?"
  fi
}

data_value() { api_get "/addresses/data/$DAPP?key=$1" | jq -r '.[0].value // empty'; }

policy_args() {
  local file=$1 entries hex values
  jq -es 'length == 1' "$file" >/dev/null || return 1
  for entries in os compose kms; do
    values=$(jq -r --arg key "$entries" '
      .[$key] | if type == "array" and length <= 32 and all(.[]; type == "string" and test("^[0-9a-fA-F]{64}$"))
               then .[] else error("Invalid policy list " + $key) end' "$file") || return
    while IFS= read -r hex; do
      [ -z "$hex" ] || bin_arg "$(hex_b64 "$hex")"
    done <<< "$values" | jq -sc '{type: "list", value: .}' || return 1
  done
}

cmd_policy() {
  [ "$#" -eq 1 ] || die "usage: hearth policy FILE"
  local policy
  policy=$(policy_args "$1") || die "invalid policy file $1"
  wait_for_node
  ensure_dapp_in_wallet
  invoke "$DAPP" updateBoostPolicy 900000 "$policy"
}

cmd_setup() {
  local root=devnet policy_file="" supply=$((1000000 * WAVES)) recipient=$RICH root_file
  while [ $# -gt 0 ]; do
    case $1 in
      --root) root=$2; shift 2 ;;
      --policy) policy_file=$2; shift 2 ;;
      --supply) supply=$2; shift 2 ;;
      --recipient) recipient=$2; shift 2 ;;
      *) die "unknown setup option $1" ;;
    esac
  done
  case $root in
    devnet)
      root_file=$DEVNET/root.der
      policy_file=${policy_file:-$DEVNET/policy.json}
      ;;
    intel) root_file=$HOME_DIR/intel-root.der ;;
    *) root_file=$root ;;
  esac
  [ -f "$root_file" ] || die "root certificate $root_file not found"
  [ -f "$policy_file" ] || die "--policy must name a StartBoost policy JSON file"
  local policy
  policy=$(policy_args "$policy_file") || die "invalid policy file $policy_file"
  [ -f "$CONTRACT" ] || die "contract source $CONTRACT not found"

  wait_for_node
  ensure_dapp_in_wallet

  local balance funding=$((10 * WAVES))
  balance=$(api_get "/addresses/balance/$DAPP" | jq .balance)
  # Top up only when low, so reruns do not move funds every time.
  if [ "$balance" -lt $((funding / 2)) ]; then
    log "Funding $DAPP with $((funding - balance)) wavelets"
    submit "$(jq -n --arg s "$RICH" --arg r "$DAPP" --argjson a "$((funding - balance))" \
      '{type: 4, version: 3, sender: $s, recipient: $r, amount: $a, fee: 100000}')" > /dev/null
  fi

  local compiled script deployed fee
  compiled=$(api_post /utils/script/compileCode "$(cat "$CONTRACT")" text/plain)
  script=$(jq -r .script <<< "$compiled")
  deployed=$(api_get "/addresses/scriptInfo/$DAPP" | jq -r '.script // empty')
  if [ "$deployed" != "$script" ]; then
    log "Deploying $CONTRACT to $DAPP (complexity $(jq .complexity <<< "$compiled"))"
    # 0.01 WAVES per started KiB, plus the smart account fee when upgrading a script with a paid verifier.
    fee=$((($(plain_b64 <<< "$script" | base64 -d | wc -c) + 1023) / 1024 * 1000000))
    [ -z "$deployed" ] || fee=$((fee + 400000))
    submit "$(jq -n --arg s "$DAPP" --arg script "$script" --argjson fee "$fee" \
      '{type: 13, version: 2, sender: $s, script: $script, fee: $fee}')" > /dev/null
  else
    log "Contract is up to date"
  fi

  if [ -n "$(data_value pki:root)" ]; then
    log "Registry is already set up"
  else
    log "Setting up with root $root_file, policy $policy_file, $supply Cred units to $recipient"
    # 0.005 WAVES, 0.004 for the dApp's verifier and 1 WAVES for issuing Cred.
    invoke "$DAPP" setup 100900000 "$(bin_arg "$(b64 "$root_file")")" "$policy" \
      "$(int_arg "$supply")" "$(str_arg "$recipient")" > /dev/null
  fi
  cmd_status
}

pck_role() {
  case $(openssl x509 -inform DER -in "$1" -noout -subject) in
    *"PCK Processor CA"*) echo pckProcessor ;;
    *"PCK Platform CA"*) echo pckPlatform ;;
    *) die "$1 is not a PCK Platform or Processor CA certificate" ;;
  esac
}

# SHA-256 of the raw 64-byte X||Y key, the registry's PCK issuer ID.
pck_issuer_id() { openssl x509 -inform DER -in "$1" -pubkey -noout | openssl pkey -pubin -outform DER | tail -c 64 | openssl dgst -sha256 -binary | openssl base64 -A; }

# Registers a CRL: register_crl FUNCTION FILE ARG... (ARG are the callable's arguments before source, dataKey, part)
register_crl() {
  local fn=$1 file=$2 key size part
  shift 2
  key=hearth:crl
  size=$(wc -c < "$file")
  upload "$key" "$file"
  # Over 4 KiB, each chunk is copied by its own invoke before part -1 activates the CRL.
  if [ "$size" -gt 4096 ]; then
    for ((part = 0; part * 4096 < size; part++)); do
      invoke "$RICH" "$fn" 500000 "$@" "$(str_arg "$RICH")" "$(str_arg "$key")" "$(int_arg "$part")" > /dev/null
    done
  fi
  invoke "$RICH" "$fn" 500000 "$@" "$(str_arg "$RICH")" "$(str_arg "$key")" "$(int_arg -1)" > /dev/null
}

cmd_collateral() {
  local dir=${1:-$DEVNET} f role
  for f in root-crl.der pck-issuer.der pck-crl.der tcb-signer.der tcb.json tcb.sig qe.json qe.sig; do
    [ -f "$dir/$f" ] || die "$dir/$f not found"
  done
  wait_for_node
  [ -n "$(data_value pki:root)" ] || die "the registry is not set up yet: run hearth setup first"
  role=$(pck_role "$dir/pck-issuer.der")

  log "Registering the root CRL"
  register_crl registerRootCrl "$dir/root-crl.der"
  log "Registering the $role and TCB Signing certificates"
  invoke "$RICH" registerIssuer 500000 "$(str_arg "$role")" "$(bin_arg "$(b64 "$dir/pck-issuer.der")")" > /dev/null
  invoke "$RICH" registerIssuer 500000 "$(str_arg tcbSigning)" "$(bin_arg "$(b64 "$dir/tcb-signer.der")")" > /dev/null
  log "Registering the PCK CRL"
  register_crl registerPckCrl "$dir/pck-crl.der" "$(str_arg "$role")" "$(bin_arg "$(pck_issuer_id "$dir/pck-issuer.der")")"
  local kind name signer_id
  signer_id=$(sha256_b64 "$dir/tcb-signer.der")
  for kind in 0 1; do
    name=$([ $kind = 0 ] && echo tcb || echo qe)
    log "Registering $([ $kind = 0 ] && echo "TCB Info" || echo "QE Identity")"
    upload "hearth:$name" "$dir/$name.json"
    invoke "$RICH" registerSignedCollateral 500000 "$(int_arg $kind)" "$(str_arg "$RICH")" "$(str_arg "hearth:$name")" \
      "$(bin_arg "$signer_id")" "$(bin_arg "$(b64 "$dir/$name.sig")")" > /dev/null
  done
  log "Collateral registration sequence complete"
}

# Prints the start of the next generation period, from a commitment the node signs but nobody broadcasts.
next_period() { api_post /transactions/sign "$(jq -n --arg s "$RICH" '{type: 19, version: 1, sender: $s}')" | jq .generationPeriodStart; }

# Commits a wallet account to the next period unless it already is; the node fills in the period, endorser key and
# proof of possession from the wallet key.
commit_next() {
  local signed start
  signed=$(api_post /transactions/sign "$(jq -n --arg s "$1" '{type: 19, version: 1, sender: $s}')")
  start=$(jq .generationPeriodStart <<< "$signed")
  if api_get "/generators/at/$start" | jq -e --arg a "$1" 'any(.[]; .address == $a)' > /dev/null; then
    log "$1 is already committed to the period starting at $start"
  else
    log "Committed $1 to the period starting at $start ($(broadcast "$signed"))"
  fi
}

cmd_commit() {
  local watch=false addr
  [ "${1:-}" != --watch ] || {
    watch=true
    shift
  }
  [ $# -gt 0 ] || set -- "$RICH"
  wait_for_node
  while true; do
    for addr in "$@"; do commit_next "$addr"; done
    $watch || return 0
    sleep 30
  done
}

cmd_boost() {
  local validator=$RICH
  while [ $# -gt 0 ]; do
    case $1 in
      --validator) validator=$2; shift 2 ;;
      *) die "unknown boost option $1" ;;
    esac
  done
  wait_for_node
  commit_next "$RICH"
  [ "$validator" = "$RICH" ] || commit_next "$validator"

  local period height challenge vrf enclave pub quote
  period=$(next_period)
  height=$(api_get /blocks/height | jq .height)
  # A recent block below the one the invoke lands in.
  challenge=$((height - 1))
  vrf=$(api_get "/blocks/headers/at/$challenge" | jq -r .VRF)
  [ "$vrf" != null ] || die "block $challenge has no VRF"

  mkdir -p "$STATE"
  enclave=$STATE/enclave-$period.pem
  [ -f "$enclave" ] || openssl genpkey -algorithm ed25519 -out "$enclave"
  pub=$(openssl pkey -in "$enclave" -pubout -outform DER | tail -c 32 | od -An -v -tx1 | tr -d ' \n')
  quote=$STATE/quote-$period.bin
  java -cp "$HOME_DIR" SignQuote "$DEVNET/quote.bin" "$DEVNET/attestation-key.pkcs8" "$quote" \
    "$DAPP" "$RICH" "$validator" "$period" "$challenge" "$vrf" "$pub" "$DEVNET/mr-config.json"

  log "Registering enclave $pub for the period starting at $period (validator $validator)"
  upload hearth:quote "$quote"
  local signer_id
  signer_id=$(sha256_b64 "$DEVNET/tcb-signer.der")
  invoke "$RICH" startBoost 500000 "$(str_arg "$RICH")" "$(str_arg hearth:quote)" "$(str_arg "$validator")" \
    "$(int_arg "$period")" "$(int_arg "$challenge")" "$(bin_arg "$signer_id")" "$(bin_arg "$signer_id")" \
    "$(bin_arg "$(b64 "$DEVNET/mr-config.json")")" > /dev/null
  rm -f "$quote"
  log "Enclave registered; its private key is $enclave"
}

cred_asset() {
  local id
  id=$(api_get "/transactions/address/$DAPP/limit/1000" |
    jq -r '.[0][] | select(.type == 16 and .call.function == "setup") | .id' | head -1)
  [ -z "$id" ] || api_get "/transactions/info/$id" | jq -r '.stateChanges.issues[0].assetId // empty'
}

to_hex() { plain_b64 | base64 -d | od -An -v -tx1 | tr -d ' \n'; }

cmd_status() {
  local script root
  script=$(api_get "/addresses/scriptInfo/$DAPP")
  root=$(data_value pki:root)
  jq -n \
    --arg registry "$DAPP" \
    --argjson height "$(api_get /blocks/height | jq .height)" \
    --argjson balance "$(api_get "/addresses/balance/$DAPP" | jq .balance)" \
    --argjson complexity "$(jq '.complexity // 0' <<< "$script")" \
    --arg asset "$(cred_asset)" \
    --arg root "$([ -z "$root" ] || plain_b64 <<< "$root" | base64 -d | openssl x509 -inform DER -noout -subject 2> /dev/null)" \
    --arg os "$(data_value boost:os | to_hex)" \
    --arg compose "$(data_value boost:compose | to_hex)" \
    --arg kms "$(data_value boost:kms | to_hex)" \
    'def opt: if . == "" then null else . end;
     {registry: $registry, height: $height, balance: $balance, scriptComplexity: $complexity, cred: ($asset | opt),
      root: ($root | opt), startBoostPolicy: {os: [$os | scan(".{64}")], compose: [$compose | scan(".{64}")], kms: [$kms | scan(".{64}")]}}'
}

cmd_up() {
  cmd_setup
  cmd_collateral
  cmd_commit
}

# deploy.sh reuses the argument builders and collateral registration with a local signer.
[[ ${BASH_SOURCE[0]} == "$0" ]] || return 0

[ $# -gt 0 ] || {
  usage
  exit 1
}
command -v jq > /dev/null || die "jq is required"
cmd=$1
shift
case $cmd in
  up) cmd_up ;;
  setup) cmd_setup "$@" ;;
  policy) cmd_policy "$@" ;;
  collateral) cmd_collateral "$@" ;;
  commit) cmd_commit "$@" ;;
  boost) cmd_boost "$@" ;;
  status)
    wait_for_node
    cmd_status
    ;;
  -h | --help | help) usage ;;
  *)
    usage
    exit 1
    ;;
esac
