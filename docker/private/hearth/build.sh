#!/bin/bash
# Builds the node image from this checkout, then the private node image with the Hearth toolkit on top of it.
# Usage: docker/private/hearth/build.sh [--no-stage] [TAG]   (TAG defaults to hearth)
set -euo pipefail

stage=true
[ "${1:-}" != --no-stage ] || { stage=false; shift; }
tag=${1:-hearth}
cd "$(git -C "$(dirname "$0")" rev-parse --show-toplevel)"

# The published wavesnode image predates Ride V10 and the work boost, so the base must come from this checkout.
$stage && sbt stageForDocker
docker buildx build --load -t "wavesplatform/wavesnode:$tag" docker
docker buildx build --load \
  --build-arg "baseImage=wavesplatform/wavesnode:$tag" \
  --build-context hearth=node/tests/src/test/resources/hearth \
  -t "wavesplatform/waves-private-node:$tag" docker/private
echo "Built wavesplatform/waves-private-node:$tag"
