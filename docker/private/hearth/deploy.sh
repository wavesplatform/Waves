#!/bin/bash
# Run from a checkout. Only public REST calls leave the host.
set +x
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
source "$here/hearth.sh"

usage() {
  cat <<'HELP'
Usage: deploy.sh stagenet|testnet COMMAND [--broadcast]
  status
  deploy
  setup RECIPIENT POLICY.json [SUPPLY_IN_SMALLEST_UNITS]
  policy POLICY.json
  collateral UPLOADER DIRECTORY

Default is a read-only preview. With --broadcast, enter the registry's Base58
private key at the prompt (for collateral, use the uploader's key instead).
HEARTH_NODE overrides the public REST endpoint.
HELP
}

case ${1:-} in
  stagenet) chain=83; DAPP=3MWSH3yxv6ctdL1hDPrbzFi5mg2Drhwp7hv ;;
  testnet)  chain=84; DAPP=3N65eznrQtQZ4TvDoZdkDciT3GC1wpW1rBb ;;
  -h|--help) usage; exit 0 ;;
  *) usage >&2; exit 1 ;;
esac
network=$1
action=${2:-}
[ -n "$action" ] || die "missing command"
shift 2
live=false
if [[ $# -gt 0 && ${!#} == --broadcast ]]; then
  live=true
  set -- "${@:1:$#-1}"
fi
NODE=${HEARTH_NODE:-https://nodes-$network.wavesnodes.com}
fixtures=$here/../../../node/tests/src/test/resources/hearth
# Waves 1.7.0
image=wavesplatform/wavesnode:1.7.0 #ghcr.io/wavesplatform/waves@sha256:6052be3e2cfc115e83c5705a0c17ba84d41c74ba33e70baa7c7868c5324281ee
util=com.wavesplatform.utils.UtilApp
signer=$DAPP
unset signing_key

run_java() {
  docker run --rm -i --network none --user waves --entrypoint java "$image" \
    -Dwaves.defaults.blockchain.type="$network" -Dlogback.stdout.level=OFF \
    -XX:-UsePerfData -XX:+DisableAttachMechanism -cp '/usr/share/waves/lib/*' "$@"
}

validate_address() {
  [[ $1 =~ ^[1-9A-HJ-NP-Za-km-z]{35}$ ]] &&
    api_get "/addresses/validate/$1" | jq -e '.valid == true' >/dev/null ||
    die "invalid $network address: $1"
}

# Public nodes never need an API key.
api_post() {
  curl -sS --fail-with-body -H 'Content-Type: application/json' --data-binary "$2" "$NODE$1" |
    jq -ce --arg id "$(jq -r .id <<< "$2")" 'if .id == $id then . else error(tostring) end'
}

submit() {
  local request fee signed
  request=$(jq -ce 'del(.sender)' <<< "$1")
  fee=$(jq -r .fee <<< "$request")
  log "$(jq -r '.call.function // ("type " + (.type|tostring))' <<< "$request") fee $fee wavelets"
  available=$((available - fee))
  [ "$available" -ge 0 ] || die "insufficient available balance on $signer"
  $live || return 0
  if [[ -z ${signing_key:-} ]]; then
    read -rs -p "Base58 private key for $signer on $network: " signing_key </dev/tty
    echo >&2
    [[ $signing_key =~ ^[1-9A-HJ-NP-Za-km-z]{32,44}$ ]] || die "invalid Base58 key"
  fi
  # The Java launcher reads its argument file from the pipe. Keep secrets out of argv and Docker metadata.
  signed=$(printf "%s transaction sign-with-sk --private-key %s --input-str '%s'\n" "$util" "$signing_key" "$request" |
    run_java @/dev/stdin 2>/dev/null) || die "UtilApp signing failed"
  jq -e --arg sender "$signer" --argjson chain "$chain" \
    '.sender == $sender and .chainId == $chain and (.proofs | length == 1) and .id' <<< "$signed" >/dev/null ||
    die "signing failed or key does not match $signer on $network"
  log "Broadcasting $(jq -r .id <<< "$signed")"
  broadcast "$signed" 300
}

script_info() { api_get "/addresses/scriptInfo/$DAPP" | jq -er '.script // ""'; }

log "$network $NODE registry $DAPP"
validate_address "$DAPP"
feature=$(api_get /activation/status | jq -r '.features[] | select(.id == 27) | .blockchainStatus')
deployed=$(script_info)
root=$(data_value pki:root)
fingerprint=$(openssl dgst -sha256 -r "$fixtures/intel-root.der")
[[ ${fingerprint%% *} == 44a0196b2b99f889b8e149e95b807a350e7424964399e885a7cbb8ccfab674d3 ]] ||
  die "unexpected Intel SGX Root CA fingerprint"
intel=$(b64 "$fixtures/intel-root.der")
if [[ $action == status ]]; then
  [ $# -eq 0 ] && ! $live || die "status takes no options"
  cred=$(data_value reserve:asset)
  api_get "/addresses/balance/details/$DAPP" |
    jq --arg feature "$feature" --arg script "$deployed" --arg root "$root" --arg intel "base64:$intel" \
      --arg cred "$cred" \
      '{address,available,feature27:$feature,deployed:($script!=""),initialized:($root!=""),intelRoot:($root==$intel),cred:$cred}'
  exit
fi
[[ $feature == ACTIVATED ]] || die "feature 27 is not active"
[[ -z $root || $root == "base64:$intel" ]] || die "registry has a different trust root"
if [[ $action == collateral ]]; then
  [ $# -eq 2 ] || die "collateral requires UPLOADER DIRECTORY"
  RICH=$1
  validate_address "$RICH"
  [[ $RICH != "$DAPP" ]] || die "use a separate uploader"
  signer=$RICH
fi
available=$(api_get "/addresses/balance/details/$signer" | jq -er '.available')
[[ $available =~ ^[0-9]+$ ]] || die "invalid available balance"
$live || log "Preview only. Add --broadcast to sign and submit."
compiled=$(run_java "$util" script compile --out-format base64 < "$fixtures/collateral.ride")
[[ $compiled =~ ^Cg[A-Za-z0-9+/]+=*$ ]] || die "Ride V10 compilation failed"
script=base64:$compiled
if [[ $action != deploy ]]; then
  [[ $script == "$deployed" ]] || die "deploy this checkout's script first"
  [[ $action == setup || -n $root ]] || die "run setup first"
fi

case $action in
  deploy)
    [ $# -eq 0 ] || die "deploy takes no arguments"
    [[ $script != "$deployed" ]] || { log "Already deployed"; exit 0; }
    size=$(printf %s "$compiled" | openssl base64 -d -A | wc -c)
    fee=$(((size + 1023) / 1024 * 1000000))
    if [[ -n $deployed ]]; then
      log "Replacing existing script"
      fee=$((fee + 400000))
    fi
    submit "$(jq -n --arg script "$script" --argjson fee "$fee" '{type:13,version:2,script:$script,fee:$fee}')"
    if $live; then [[ $(script_info) == "$script" ]] || die "script mismatch after deployment"; fi
    ;;
  setup)
    [[ $# == 2 || $# == 3 ]] || die "setup requires RECIPIENT POLICY.json [SUPPLY]"
    [[ -z $root ]] || die "already initialized"
    validate_address "$1"
    [[ $1 != "$DAPP" ]] || die "use a separate Cred recipient"
    supply=${3:-100000000000000}
    [[ $supply =~ ^[1-9][0-9]{0,15}$ && $supply -le 9007199254740991 ]] || die "invalid supply or exceeds jq safe integer range"
    policy=$(policy_args "$2") || die "invalid policy"
    log "One-time setup: Intel SGX Root CA, $supply Cred units to $1"
    invoke "$DAPP" setup 100900000 "$(bin_arg "$intel")" "$policy" "$(int_arg "$supply")" "$(str_arg "$1")"
    if $live; then
      [[ $(data_value pki:root) == "base64:$intel" && -n $(data_value reserve:asset) ]] || die "setup verification failed"
    fi
    ;;
  policy)
    [ $# -eq 1 ] || die "policy requires POLICY.json"
    policy=$(policy_args "$1") || die "invalid policy"
    invoke "$DAPP" updateBoostPolicy 900000 "$policy"
    ;;
  collateral)
    [[ -d $2 ]] || die "missing collateral directory"
    cmd_collateral "$2"
    ;;
  *) usage >&2; exit 1 ;;
esac
