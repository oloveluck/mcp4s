ThisBuild / tlBaseVersion    := "0.4"
ThisBuild / organization     := "io.github.oloveluck"
ThisBuild / organizationName := "MCP4S Contributors"
ThisBuild / startYear        := Some(2025)
ThisBuild / licenses         := Seq(License.Apache2)
ThisBuild / developers       := List(tlGitHubDev("oloveluck", "MCP4S Contributors"))
ThisBuild / homepage         := Some(url("https://github.com/mcp4s/mcp4s"))
ThisBuild / scmInfo          := Some(
  ScmInfo(url("https://github.com/mcp4s/mcp4s"), "scm:git:git@github.com:mcp4s/mcp4s.git")
)

val Scala3 = "3.9.0"
ThisBuild / scalaVersion       := Scala3
ThisBuild / crossScalaVersions := Seq(Scala3)
// Build and test on the current JDK (temurin 25) in CI, but keep emitting
// JVM 17-compatible bytecode (tlJdkRelease) so downstream users can stay on JVM 17+.
ThisBuild / tlJdkRelease               := Some(17)
ThisBuild / githubWorkflowJavaVersions := Seq(JavaSpec.temurin("25"))

// Only publish from tags (v*). Don't auto-publish snapshots on `main` pushes — the
// Central Portal snapshot repo isn't enabled for this namespace (was 403'ing).
ThisBuild / tlCiReleaseBranches := Seq()

// Scala Native CI jobs need the LLVM/clang toolchain and GC libs.
ThisBuild / githubWorkflowBuildPreamble ++= Seq(
  WorkflowStep.Run(
    commands =
      List("sudo apt-get update", "sudo apt-get install -y clang libstdc++-12-dev libgc-dev"),
    name = Some("Install Scala Native dependencies"),
    cond = Some("matrix.project == 'rootNative'")
  )
)

// The dependency-graph submission job needs `contents: write`, which this repo's
// default GITHUB_TOKEN doesn't grant (403). Disable it rather than weaken permissions.
ThisBuild / tlCiDependencyGraphJob := false

// Run the MCP conformance suite as a dedicated CI job (manages the server itself).
// Pin the CI JDK to temurin 25 (matching githubWorkflowJavaVersions) — added jobs
// otherwise default to JDK 11, too old to build this project.
ThisBuild / githubWorkflowAddedJobs += WorkflowJob(
  id = "conformance",
  name = "MCP Conformance",
  scalas = List(Scala3),
  javas = List(JavaSpec.temurin("25")),
  steps = githubWorkflowJobSetup.value.toList ++ List(
    WorkflowStep.Use(
      UseRef.Public("actions", "setup-node", "v7"),
      name = Some("Setup Node.js"),
      params = Map("node-version" -> "22")
    ),
    WorkflowStep.Sbt(List("conformance"), name = Some("Run MCP conformance suite")),
    WorkflowStep.Sbt(
      List("conformanceNext"),
      name = Some("Run MCP conformance suite for protocol 2026-07-28")
    )
  )
)

// scala-steward binaries now require JRE 17+, but sbt-typelevel 0.8.7 hardcodes
// JDK 11 into its validate-steward job (UnsupportedClassVersionError in CI).
// Disable the built-in job and add the same job pinned to temurin 25.
ThisBuild / tlCiStewardValidateConfig := None
ThisBuild / githubWorkflowAddedJobs += WorkflowJob(
  id = "validate-steward",
  name = "Validate Steward Config",
  javas = List(JavaSpec.temurin("25")),
  scalas = List.empty,
  steps = WorkflowStep.Checkout ::
    WorkflowStep.SetupJava(List(JavaSpec.temurin("25")), enableCaching = false) :::
    WorkflowStep.Use(
      UseRef.Public("coursier", "setup-action", "v3"),
      Map("apps" -> "scala-steward")
    ) ::
    WorkflowStep.Run(List("scala-steward validate-repo-config .scala-steward.conf")) :: Nil
)

// Pre-1.0 library — no binary-compatibility checks yet.
ThisBuild / tlMimaPreviousVersions := Set.empty

// === Dependency versions (newest stable available for JVM + JS + Scala Native 0.5) ===
// http4s and circe are intentionally held on their stable lines: their newer
// releases (http4s 1.0.0-Mxx, circe 0.15.0-Mx) are milestones with no Scala Native
// build, which would break the cross-build.
//
// http4s is additionally pinned to 0.23.34 (not the newest 0.23.x): 0.23.35 regressed
// ember's parallel request throughput — with 0.23.35/0.23.36 the "parallel is faster
// than sequential" perf test flips (parallel ~5.2s vs sequential ~2.1s for 10 slow
// calls), i.e. concurrent calls serialize. 0.23.34 is the last good release.
val CatsEffect      = "3.7.1"
val Circe           = "0.14.16"
val Fs2             = "3.14.0"
val Http4s          = "0.23.34"
val Otel4s          = "1.1.0"
val JdkHttpClient   = "0.9.2"
val ScodecBits      = "1.2.5"
val MunitCatsEffect = "2.2.0"
val MunitScalaCheck = "1.3.1"
val Laika           = "1.3.2"
val Weaver          = "0.13.0"
val HdrHistogram    = "2.2.2"

lazy val commonSettings = Seq(
  scalacOptions ++= Seq(
    "-new-syntax",
    "-Wunused:all",
    "-Wvalue-discard",
    "-Wnonunit-statement",
    "-Wshadow:all",
    "-Wimplausible-patterns"
  ),
  libraryDependencies ++= Seq(
    "org.typelevel" %%% "munit-cats-effect" % MunitCatsEffect % Test,
    "org.scalameta" %%% "munit-scalacheck"  % MunitScalaCheck % Test
  )
)

lazy val root = tlCrossRootProject.aggregate(core, server, client, testkit, examples, benchmarks)

lazy val core = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .crossType(CrossType.Full)
  .in(file("core"))
  .settings(name := "mcp4s-core")
  .settings(commonSettings)
  .settings(
    libraryDependencies ++= Seq(
      "org.typelevel" %%% "cats-effect"   % CatsEffect,
      "co.fs2"        %%% "fs2-core"      % Fs2,
      "io.circe"      %%% "circe-core"    % Circe,
      "io.circe"      %%% "circe-generic" % Circe,
      "io.circe"      %%% "circe-parser"  % Circe,
      "org.typelevel" %%% "otel4s-core"   % Otel4s,
      "org.scodec"    %%% "scodec-bits"   % ScodecBits
    )
  )

lazy val server = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .crossType(CrossType.Full)
  .in(file("server"))
  .dependsOn(core)
  .settings(name := "mcp4s-server")
  .settings(commonSettings)
  .settings(
    libraryDependencies ++= Seq(
      "org.typelevel" %%% "cats-effect"         % CatsEffect,
      "co.fs2"        %%% "fs2-core"            % Fs2,
      "co.fs2"        %%% "fs2-io"              % Fs2,
      "org.http4s"    %%% "http4s-ember-server" % Http4s,
      "org.http4s"    %%% "http4s-client"       % Http4s,
      "org.http4s"    %%% "http4s-dsl"          % Http4s,
      "org.http4s"    %%% "http4s-circe"        % Http4s,
      "org.typelevel" %%% "otel4s-core"         % Otel4s
    )
  )

lazy val client = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .crossType(CrossType.Full)
  .in(file("client"))
  .dependsOn(core)
  .settings(name := "mcp4s-client")
  .settings(commonSettings)
  .settings(
    libraryDependencies ++= Seq(
      "org.typelevel" %%% "cats-effect"         % CatsEffect,
      "co.fs2"        %%% "fs2-core"            % Fs2,
      "org.http4s"    %%% "http4s-ember-client" % Http4s,
      "org.http4s"    %%% "http4s-circe"        % Http4s,
      "org.typelevel" %%% "otel4s-core"         % Otel4s
    )
  )
  // The WebSocket client transport is JVM-only: http4s's JdkWSClient is built on
  // java.net.http (JDK 11+) and has no JS/Native build.
  .jvmSettings(
    libraryDependencies += "org.http4s" %% "http4s-jdk-http-client" % JdkHttpClient
  )

// Reusable, cross-platform test fixtures (configurable servers + deterministic
// clients) for exercising mcp4s servers/clients. Published so downstream users can
// test their own MCP servers, and reused by `examples` tests and `benchmarks`.
lazy val testkit = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("testkit"))
  .dependsOn(server, client)
  .settings(name := "mcp4s-testkit")
  .settings(commonSettings)
  // The weaver-based compliance/performance harness runs live ember servers and uses
  // HdrHistogram, so it is JVM-only (sources under testkit/.jvm/src). weaver-cats is a
  // compile-scope dep so the abstract suites can live in `main` for downstream users.
  .jvmSettings(
    libraryDependencies ++= Seq(
      "org.typelevel"   %% "weaver-cats"  % Weaver,
      "org.hdrhistogram" % "HdrHistogram" % HdrHistogram
    ),
    testFrameworks += new TestFramework("weaver.framework.CatsEffect"),
    Test / parallelExecution := false
  )

// Examples are JVM-only: they run the ember server and provide a concrete
// OpenTelemetry backend (otel4s-oteljava).
lazy val examples = project
  .in(file("examples"))
  .enablePlugins(NoPublishPlugin)
  .dependsOn(server.jvm, client.jvm, testkit.jvm)
  .settings(commonSettings)
  .settings(
    name                                   := "mcp4s-examples",
    libraryDependencies += "org.typelevel" %% "otel4s-oteljava" % Otel4s,
    // Integration tests bind ember servers to ports; run them sequentially.
    Test / parallelExecution := false,
    // Every ```scala fence in docs/content compiles as part of Test/compile, so
    // `sbt test` verifies the documentation against the real API on every build.
    Test / sourceGenerators += Def.task {
      DocSnippets.generate(
        (ThisBuild / baseDirectory).value / "docs" / "content",
        (Test / sourceManaged).value / "docsnippets",
        streams.value.log
      )
    }.taskValue,
    // Doc snippets legitimately leave imports/values unused; silence lints for the
    // generated sources only, keeping them fatal-warning-safe without weakening the
    // real tests in this module.
    Test / scalacOptions += "-Wconf:src=src_managed/.*:silent",
    Test / compile / watchTriggers +=
      (ThisBuild / baseDirectory).value.toGlob / "docs" / "content" / ** / "*.md"
  )

// JVM-only performance benchmarks: JMH microbenchmarks for the request hot path
// plus an end-to-end throughput/latency driver. Run with `benchmarks/Jmh/run`.
lazy val benchmarks = project
  .in(file("benchmarks"))
  .enablePlugins(NoPublishPlugin, JmhPlugin)
  .dependsOn(server.jvm, client.jvm, testkit.jvm)
  .settings(
    name := "mcp4s-benchmarks",
    // JMH-generated harness code and the benchmark bodies legitimately discard
    // values / use non-unit statements, so relax those lints for this module only.
    scalacOptions ~= (_.filterNot(
      Set("-Wnonunit-statement", "-Wvalue-discard", "-Wunused:all")
    ))
  )

// Documentation site, generated from docs/content with Laika (JVM-only).
// `sbt docs/run` renders the site to docs/target/site.
lazy val docs = project
  .in(file("docs"))
  .enablePlugins(NoPublishPlugin)
  .settings(
    name                                   := "mcp4s-docs",
    libraryDependencies += "org.typelevel" %% "laika-io" % Laika
  )

// =============================================================================
// MCP conformance testing
// =============================================================================
// The official MCP conformance suite (https://github.com/modelcontextprotocol/
// conformance) lives in the `conformance/` git submodule and is driven via npx.
// These tasks manage the full lifecycle: start the examples ConformanceServer,
// wait for it to become healthy, run the suite, then shut the server down.
//
//   sbt conformance                          run the "active" suite on :3000
//   sbt "conformance --scenario tools-list"  run a single scenario
//   sbt "conformance --suite all"            run all scenarios (incl. pending)
//   sbt "conformance --url http://h:p/mcp"   target a different server URL
//   sbt conformanceList                      list available scenarios
//
// Protocol 2026-07-28 is covered by the pre-release suite (0.2.0 alphas are on npm
// only), pinned in conformance-next/package.json with its expected failures in
// conformance-next/baseline.yml:
//
//   sbt conformanceNext          server and client suites for 2026-07-28, plus the
//                                suite's 2025-11-25 scenarios against the same builds
//   sbt "conformanceNext server" only the server side ("client" for the client side)
// =============================================================================

lazy val conformance = inputKey[Unit](
  "Start the ConformanceServer, run the MCP conformance suite against it, then stop it."
)
lazy val conformanceList = taskKey[Unit]("List available MCP conformance scenarios.")

def conformanceDir(base: File): File = base / "conformance"

def ensureConformanceDeps(base: File, log: sbt.util.Logger): File = {
  val dir = conformanceDir(base)
  if (!(dir / "src" / "index.ts").exists()) {
    log.info("Initializing conformance git submodule...")
    sys.process.Process(Seq("git", "submodule", "update", "--init", "conformance"), base) ! log
  }
  if (!(dir / "node_modules").exists()) {
    log.info("Installing conformance npm dependencies (npm ci)...")
    if ((sys.process.Process(Seq("npm", "ci"), dir) ! log) != 0)
      sys.error("npm ci failed in conformance/")
  }
  dir
}

def waitForHealth(url: String, log: sbt.util.Logger, timeoutSeconds: Int): Unit = {
  import java.net.{HttpURLConnection, URI}
  def ok(): Boolean =
    try {
      val c = URI.create(url).toURL.openConnection().asInstanceOf[HttpURLConnection]
      c.setConnectTimeout(1000); c.setReadTimeout(1000); c.setRequestMethod("GET")
      val code = c.getResponseCode; c.disconnect(); code >= 200 && code < 300
    } catch { case _: Throwable => false }
  val deadline = System.currentTimeMillis() + timeoutSeconds * 1000L
  log.info(s"Waiting for server health at $url ...")
  while (!ok()) {
    if (System.currentTimeMillis() > deadline)
      sys.error(s"Server did not become healthy at $url within ${timeoutSeconds}s")
    Thread.sleep(1000)
  }
  log.info("Server is healthy.")
}

conformanceList := {
  val log = streams.value.log
  val dir = ensureConformanceDeps((ThisBuild / baseDirectory).value, log)
  if ((sys.process.Process(Seq("npx", "tsx", "src/index.ts", "list", "--server"), dir) ! log) != 0)
    sys.error("conformance list failed")
}

conformance := {
  val parsed = complete.DefaultParsers.spaceDelimited("<arg>").parsed
  val log    = streams.value.log
  val base   = (ThisBuild / baseDirectory).value
  val dir    = ensureConformanceDeps(base, log)

  // Parse CLI flags (mirrors the previous `mill conformance` interface).
  def flag(name: String): Option[String] = {
    val i = parsed.indexOf(name); if (i >= 0 && i + 1 < parsed.size) Some(parsed(i + 1)) else None
  }
  val url          = flag("--url").getOrElse("http://localhost:3000/mcp")
  val healthUrl    = url.replaceAll("/mcp/?$", "") + "/health"
  val scenarioArgs = flag("--scenario")
    .map(s => Seq("--scenario", s))
    .getOrElse(Seq("--suite", flag("--suite").getOrElse("active")))
  val verboseArgs  = if (parsed.contains("--verbose")) Seq("--verbose") else Seq.empty
  val baseline     = base / "conformance-baseline.yml"
  val baselineArgs =
    if (baseline.exists()) Seq("--expected-failures", baseline.getAbsolutePath) else Seq.empty
  val cmd = Seq("npx", "tsx", "src/index.ts", "server", "--url", url) ++
    scenarioArgs ++ verboseArgs ++ baselineArgs

  // Start the ConformanceServer as a background job; .value runs before the body.
  val service = bgJobService.value
  val handle  = (examples / Compile / bgRunMain).toTask(" mcp4s.examples.ConformanceServer").value
  try {
    waitForHealth(healthUrl, log, timeoutSeconds = 60)
    log.info(s"Running conformance: ${cmd.mkString(" ")}")
    if ((sys.process.Process(cmd, dir) ! log) != 0) sys.error("Conformance tests failed")
    log.info("Conformance tests passed.")
  } finally {
    log.info("Stopping ConformanceServer...")
    service.stop(handle)
  }
}

lazy val conformanceNext = inputKey[Unit](
  "Run the pre-release MCP conformance suite (protocol 2026-07-28) against the examples server and client."
)

def ensureConformanceNextDeps(base: File, log: sbt.util.Logger): File = {
  val dir = base / "conformance-next"
  if (!(dir / "node_modules").exists()) {
    log.info("Installing the pre-release conformance suite (npm ci)...")
    if ((sys.process.Process(Seq("npm", "ci"), dir) ! log) != 0)
      sys.error("npm ci failed in conformance-next/")
  }
  dir
}

conformanceNext := {
  val parsed   = complete.DefaultParsers.spaceDelimited("<arg>").parsed
  val log      = streams.value.log
  val base     = (ThisBuild / baseDirectory).value
  val dir      = ensureConformanceNextDeps(base, log)
  val baseline = Seq("--expected-failures", (dir / "baseline.yml").getAbsolutePath)
  val sides    = if (parsed.isEmpty) Set("server", "client") else parsed.toSet
  val runner   = Seq("npx", "conformance")

  def run(args: Seq[String]): Unit = {
    val cmd = runner ++ args
    log.info(s"Running: ${cmd.mkString(" ")}")
    if ((sys.process.Process(cmd, dir) ! log) != 0)
      sys.error(s"Conformance failed: ${args.take(2).mkString(" ")}")
  }

  // The client is started once per scenario, so run it straight from the classpath. The suite
  // starts every scenario at once, so on a two-core CI runner dozens of JVMs share the CPU:
  // start them lean (C1 only, serial GC) and give each scenario more than the default 30s.
  val classpath =
    (examples / Runtime / fullClasspath).value.files.mkString(java.io.File.pathSeparator)
  val javaBin = javaHome.value.map(h => (h / "bin" / "java").getAbsolutePath).getOrElse("java")
  val client  =
    s"$javaBin -XX:TieredStopAtLevel=1 -XX:+UseSerialGC -cp $classpath mcp4s.examples.ConformanceClient"
  val clientTimeout = Seq("--timeout", "120000")

  val service = bgJobService.value
  val handle  = (examples / Compile / bgRunMain).toTask(" mcp4s.examples.ConformanceServer").value
  try
    if (sides("server")) {
      val url = "http://localhost:3000/mcp"
      waitForHealth("http://localhost:3000/health", log, timeoutSeconds = 60)
      run(Seq("server", "--url", url, "--requirements", "2026-07-28") ++ baseline)
      run(Seq("server", "--url", url, "--spec-version", "2025-11-25") ++ baseline)
    }
  finally {
    log.info("Stopping ConformanceServer...")
    service.stop(handle)
  }
  if (sides("client")) {
    run(
      Seq(
        "client",
        "--command",
        client,
        "--requirements",
        "2026-07-28"
      ) ++ clientTimeout ++ baseline
    )
    run(
      Seq(
        "client",
        "--command",
        client,
        "--suite",
        "all",
        "--spec-version",
        "2025-11-25"
      ) ++ clientTimeout ++ baseline
    )
  }
  log.info("Conformance (2026-07-28 suite) passed.")
}
