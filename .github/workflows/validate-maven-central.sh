#!/usr/bin/env bash
set -euo pipefail

api=https://central.sonatype.com/api/v1/publisher
token=$(printf '%s:%s' "${SONATYPE_USERNAME:?}" "${SONATYPE_PASSWORD:?}" | base64 -w0)
echo "::add-mask::$token"

central() {
  curl --silent --show-error --fail --connect-timeout 15 \
    --header "Authorization: Bearer $token" "$@"
}

# Never retry the upload. Each request creates a new deployment.
deployment=$(central --max-time 600 --form bundle=@target/sona-bundle/bundle.zip \
  "$api/upload?publishingType=USER_MANAGED")
if [[ ! "$deployment" =~ ^[0-9a-fA-F-]{36}$ ]]; then
  echo "::error::Maven Central did not return a valid deployment ID"
  exit 1
fi
echo "Maven Central deployment $deployment"

trap '
  if ! central --max-time 30 --retry 2 --request DELETE "$api/deployment/$deployment"; then
    echo "::error::Could not drop $deployment. Check the Central Portal and drop it manually once validation finishes."
    exit 1
  fi
' EXIT

deadline=$((SECONDS + 900))
while (( SECONDS < deadline )); do
  response=$(central --max-time 30 --retry 3 --request POST "$api/status?id=$deployment")
  state=$(jq -er '.deploymentState' <<< "$response")
  echo "Maven Central validation: $state"
  case "$state" in
    VALIDATED) exit 0 ;;
    PENDING|VALIDATING) sleep 10 ;;
    FAILED)
      jq '.errors' <<< "$response"
      exit 1
      ;;
    *)
      echo "::error::Unexpected Maven Central deployment state: $state"
      exit 1
      ;;
  esac
done

echo "::error::Timed out waiting for Maven Central validation of $deployment"
exit 1
