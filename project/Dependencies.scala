import sbt.Keys.scalaVersion
import sbt.{Def, *}
import scalapb.compiler.Version.scalapbVersion

object Dependencies {
  private def nettyModule(module: String) = "io.netty" % s"netty-$module" % "4.2.20.Final"

  private def jlineModule(module: String) = "org.jline" % s"jline-$module" % "4.7.0"

  val gProtoVersion = "4.36.2"
  val gProto        = "com.google.protobuf" % "protobuf-java" % Dependencies.gProtoVersion
  val overrides = Def.setting(
    Seq(
      "org.scala-lang"           %% "scala3-library" % scalaVersion.value,
      "com.google.code.gson"      % "gson"           % "2.15.0",
      "com.squareup.okio"         % "okio-jvm"       % "3.18.2",
      "org.apache.httpcomponents" % "httpclient"     % "4.5.14",
      "org.slf4j"                 % "slf4j-api"      % "2.0.20",
      "org.msgpack"               % "msgpack-core"   % "0.9.12",
      nettyModule("codec-http2"),
      nettyModule("codec-http"),
      nettyModule("handler-proxy"),
      nettyModule("codec-socks"),
      nettyModule("resolver-dns"),
      jacksonModule("core", "core"),
      jacksonDatabind,
      jacksonModule("datatype", "datatype-jdk8"),
      jacksonModule("datatype", "datatype-jsr310"),
      "tools.jackson.core" % "jackson-core"     % "3.3.0",
      "tools.jackson.core" % "jackson-databind" % "3.3.0",
      // Scala 3.10.1 REPL toolchain ships jline 4.4.8; 4.5.0 fixes GHSA-rcc3-r7r7-qvg2 and GHSA-p73x-fv3x-mvv6. Keep all four modules on one version
      jlineModule("reader"),
      jlineModule("terminal"),
      jlineModule("terminal-jni"),
      jlineModule("native")
    )
  )

  // Node protobuf schemas
  lazy val protoSchemasLib =
    ("com.wavesplatform" % "protobuf-schemas" % "1.6.1").classifier("protobuf-src").intransitive()

  private def pekkoModule(module: String) = "org.apache.pekko" %% s"pekko-$module" % "1.7.1"

  private def pekkoHttpModule(module: String, version: String = "1.4.2") = "org.apache.pekko" %% module % version

  private def kamonModule(module: String) = "io.kamon" %% s"kamon-$module" % "2.8.1"

  private def jacksonModule(group: String, module: String, version: String = "2.21.8") = s"com.fasterxml.jackson.$group" % s"jackson-$module" % version

  private def web3jModule(module: String) = "org.web3j" % module % "4.13.0" // 4.14+ requires Java 21 https://github.com/LFDT-web3j/web3j/releases/tag/v4.14.0

  // 3.5.x reorders Coeval effects and corrupts SerdeV1 CaseObj output (SerdeTest, EvaluatedPBSerializationTest fail)
  def monixModule(module: String): Def.Initialize[ModuleID] = Def.setting("io.monix" %% s"monix-$module" % "3.4.1")

  // Match scalapb-runtime-grpc so the transport and core use the same gRPC API.
  private def grpcModule(module: String) = "io.grpc" % module % "1.86.0"

  val pekkoHttp       = pekkoHttpModule("pekko-http")
  val googleGuava     = "com.google.guava"    % "guava"             % "33.8.0-jre"
  val kamonCore       = kamonModule("core")
  val machinist       = "org.typelevel"      %% "machinist"         % "0.6.8"
  val logback         = "ch.qos.logback"      % "logback-classic"   % "1.6.8"
  val asyncHttpClient = "org.asynchttpclient" % "async-http-client" % "3.0.14"
  val curve25519      = "com.wavesplatform"   % "curve25519-java"   % "0.7.0-SNAPSHOT"
  val nettyHandler    = nettyModule("handler")

  val jacksonDatabind = jacksonModule("core", "databind")

  val playJson = "org.playframework" %% "play-json" % "3.0.6"

  val scalaTest   = "org.scalatest" %% "scalatest" % "3.2.20" % Test

  private def sttp3Module(module: String) = "com.softwaremill.sttp.client3" %% module % "3.11.0"

  val sttp3      = sttp3Module("core")
  val sttp3Monix = sttp3Module("monix")

  val console = Seq("com.github.scopt" %% "scopt" % "4.2.0")

  // Backs consensus P-256 checks; bump only with proof of identical results.
  private val conscryptVersion = "2.10.0"
  val conscryptLinuxClassifiers = Map("amd64" -> "linux-x86_64", "arm64" -> "linux-aarch_64")
  val conscryptUberArtifact = "conscrypt-openjdk-uber"
  val LinuxNative = config("linux-native")
  val conscryptForLinux = conscryptLinuxClassifiers.values.toSeq.map { classifier =>
    ("org.conscrypt" % "conscrypt-openjdk" % conscryptVersion).classifier(classifier)
  }

  def conscryptLinuxJar(report: UpdateReport, arch: String): File = {
    val classifier = conscryptLinuxClassifiers(arch)
    report.select(
      configurationFilter(LinuxNative.name),
      moduleFilter(organization = "org.conscrypt", name = "conscrypt-openjdk"),
      artifactFilter(classifier = classifier)
    ).headOption.getOrElse(sys.error(s"Conscrypt JAR for $classifier is missing from the update report"))
  }

  val cryptoProviders = Seq(
    "org.conscrypt" % conscryptUberArtifact % conscryptVersion,
    "org.bouncycastle" % "bcprov-jdk18on" % "1.87"
  )

  val lang = Def.setting(
    Seq(
      // defined here because %% can only be used within a task or setting macro
      // explicit dependency can likely be removed when monix 3 is released
      monixModule("eval").value,
      "org.typelevel" %% s"cats-core" % "2.13.0",
      "com.lihaoyi"   %% "fastparse"  % "3.1.1",
      "org.typelevel" %% "cats-mtl"   % "1.7.0",
      "ch.obermuhlner"  % "big-math"   % "2.3.2",
      googleGuava, // BaseEncoding.base16()
      curve25519,
      "com.wavesplatform" % "zwaves" % "0.2.1",
      web3jModule("crypto"),
      protoSchemasLib % "protobuf"
    ) ++ cryptoProviders
  )

  lazy val scalapbRuntimeJS = Def.setting(
    Seq(
      "com.thesamet.scalapb" %% "scalapb-runtime" % scalapbVersion,
      "com.thesamet.scalapb" %% "scalapb-runtime" % scalapbVersion % "protobuf"
    )
  )

  lazy val it = scalaTest +: Seq(
    logback,
    "com.github.jnr" % "jnr-unixsocket" % "0.39.10", // To support Apple ARM
    "com.spotify"    % "docker-client"  % "8.16.0",
    jacksonModule("dataformat", "dataformat-properties", "2.23.0"),
    asyncHttpClient
  ).map(_ % Test)

  lazy val test = scalaTest +: Seq(
    logback,
    "org.scalatestplus" %% "scalacheck-1-16"     % "3.2.14.0",
    "org.scalacheck"    %% "scalacheck"          % "1.20.0",
    "org.scalamock"     %% "scalamock"           % "7.6.3",
    "org.scalamock"     %% "scalamock-scalatest" % "7.6.3"
  ).map(_ % Test)

  lazy val logDeps = Seq(
    logback              % Runtime,
    pekkoModule("slf4j") % Runtime
  )

  // Check https://github.com/facebook/rocksdb/issues/13893 before bumping
  private val rocksdb = "org.rocksdb" % "rocksdbjni" % "11.14.0"
  // Linux-only natives of the above; the docker image ships this jar instead (see stageForDocker).
  val rocksdbForLinux: ModuleID = rocksdb.classifier("linux64")

  val scalaLogging: ModuleID = "com.typesafe.scala-logging" %% "scala-logging" % "3.9.6"
  lazy val node = Def.setting(
    Seq(
      rocksdb,
      "commons-net"            % "commons-net"               % "3.13.0",
      "commons-io"             % "commons-io"                % "2.22.0",
      "com.github.pureconfig" %% "pureconfig-core"           % "0.17.11",
      "com.github.pureconfig" %% "pureconfig-generic-scala3" % "0.17.11",
      "net.logstash.logback"   % "logstash-logback-encoder"  % "9.0" % Runtime,
      kamonCore,
      kamonModule("pekko-http"),
      kamonModule("executors"),
      "org.influxdb" % "influxdb-java" % "2.25",
      googleGuava,
      "com.google.code.findbugs" % "jsr305" % "3.0.2" % Compile, // javax.annotation stubs
      playJson,
      pekkoModule("actor"),
      pekkoModule("stream"),
      pekkoHttp,
      "org.bitlet" % "weupnp" % "0.1.4",
      monixModule("reactive").value,
      nettyHandler,
      scalaLogging,
      "eu.timepit"        %% "refined"  % "0.11.4",
      "com.esaulpaugh"     % "headlong" % "13.3.1",
      "com.github.jbellis" % "jamm"     % "0.4.0", // Weighing caches
      "com.jprofiler"      % "jprofiler-probe-embedded" % "16.3.1", // ImportProbe; no-op without the JProfiler agent
      web3jModule("abi"),
      "com.wavesplatform"         % "blst-java"                    % "0.3.15-1"
    ) ++ console ++ logDeps ++ protobuf.value
  )

  lazy val nodeTests = Seq(
    pekkoModule("testkit"),
    pekkoHttpModule("pekko-http-testkit")
  ) ++ test ++ logDeps

  lazy val scalapbRuntime = Def.setting(
    Seq(
      gProto,
      gProto % "protobuf"
    )
  )

  lazy val protobuf = Def.setting {
    scalapbRuntime.value :+ protoSchemasLib % "protobuf"
  }

  lazy val grpc: Seq[ModuleID] = Seq(
    grpcModule("grpc-netty"),
    grpcModule("grpc-services"),
    "com.thesamet.scalapb" %% "scalapb-runtime-grpc" % scalapbVersion,
    protoSchemasLib         % "protobuf"
  )

  lazy val rideRunner = Def.setting(
    Seq(
      rocksdb,
      "com.github.ben-manes.caffeine" % "caffeine"                 % "3.3.1",
      "net.logstash.logback"          % "logstash-logback-encoder" % "9.0" % Runtime,
      kamonModule("caffeine"),
      kamonModule("prometheus"),
      sttp3,
      sttp3Monix,
      "org.scala-lang.modules"             %% "scala-xml"              % "2.5.0", // JUnit reports
      pekkoHttpModule("pekko-http-testkit") % Test,
      "com.softwaremill.diffx"             %% "diffx-core"             % "0.9.0" % Test,
      "com.softwaremill.diffx"             %% "diffx-scalatest-should" % "0.9.0" % Test,
      grpcModule("grpc-inprocess")          % Test
    ) ++ Dependencies.console ++ Dependencies.logDeps ++ Dependencies.test
  )

  lazy val circe = Def.setting {
    val circeVersion = "0.14.17"
    Seq(
      "io.circe" %% "circe-core",
      "io.circe" %% "circe-generic",
      "io.circe" %% "circe-parser"
    ).map(_ % circeVersion)
  }

  // https://github.com/sbt/sbt-javaagent#scopes
  // dist (only sbt-native-packager), because causes using logs before needed, so System.setProperty in RideRunnerWithPreparedStateApp has no effect.
  lazy val kanela =
    Seq("io.kamon" % "kanela-agent" % "2.0.0" % "dist")
}
