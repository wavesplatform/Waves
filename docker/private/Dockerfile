ARG baseImage=wavesplatform/wavesnode:latest
FROM ghcr.io/jqlang/jq:1.8.1@sha256:4f34c6d23f4b1372ac789752cc955dc67c2ae177eb1b5860b75cdc5091ce6f91 AS jq

# The node image has a JRE only, which cannot run a .java source file.
FROM eclipse-temurin:21-jdk-noble AS tools
COPY hearth/SignQuote.java /src/
RUN javac --release 17 -d /out /src/SignQuote.java

FROM $baseImage
COPY waves.custom.conf /etc/waves/waves.conf
# Hearth toolkit: `hearth up` deploys the registry dApp named by hearth-registry-address in waves.custom.conf.
# The hearth build context is node/tests/src/test/resources/hearth: the contract source, the Intel root and the devnet kit.
COPY --from=jq /jq /usr/local/bin/jq
COPY --chmod=755 hearth/hearth.sh /usr/local/bin/hearth
COPY --from=tools /out/SignQuote.class /usr/share/waves/hearth/
COPY --from=hearth collateral.ride intel-root.der /usr/share/waves/hearth/
COPY --from=hearth devnet /usr/share/waves/hearth/devnet
