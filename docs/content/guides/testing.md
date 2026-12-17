# Testing

You can test a server at three levels, from fastest to most realistic.

## In process, without a transport

`mcp4s.server.testing` drives a `Server[F]` or a `Tools[F]` directly. Use it to test the logic
of individual tools.

```scala
import io.circe.Encoder
import mcp4s.server.*
import mcp4s.server.dsl.*
import mcp4s.server.testing.*
import mcp4s.server.testing.ToolsTest.*

case class AddArgs(a: Double, b: Double) derives Schema, Encoder.AsObject

val tools = Tool("add")
  .withDescription("Add")
  .input[AddArgs]
  .handle[IO](a => IO.pure(ok(s"${a.a + a.b}")))

val calcServer = Server.fromTools[IO](ServerInfo("test", "1.0.0"), tools)

// Call the tools directly: IO[ToolResult]
val viaTools = tools.testCall("add", AddArgs(2, 3))

// Call through the whole server
val viaServer = ServerTest(calcServer).use(_.callTool("add", AddArgs(2, 3)))
```

When you have no case class, `args("a" -> 2.0, "b" -> 3.0)` builds the JSON arguments.
`hasTool`, `getTool` and `assertTool` inspect the registered definitions.

## Over a real transport

`StdioTransport.runWith` runs the stdio server over in-memory streams, and the HTTP and WebSocket
servers can bind to port 0 to get a free port. The integration specs in the `examples` module
show the pattern. The testkit provides `TestServers`, servers with configurable failures, call
counting and jitter, and `DeterministicClients`, clients with fixed sampling and elicitation
answers.

## Compliance and performance

`mcp4s-testkit` (JVM only) publishes two [weaver](https://github.com/typelevel/weaver-test)
suites that run *your* server over live HTTP and WebSocket connections.

```scala
import io.circe.Json, io.circe.syntax.*
import mcp4s.testkit.*

object MyServer:
  def build: Server[IO] = ???

val addArgs = Json.obj("a" -> 2.asJson, "b" -> 3.asJson)

object MyServerComplianceSpec extends McpComplianceSuite:
  def serverUnderTest = MyServer.build

  def profile = ComplianceProfile(
    sampleTool       = Some(ToolProbe("add", addArgs, _.textContent == "5.0")),
    cancellationTool = Some(ToolProbe("slow_add", addArgs)),
    sampleResource   = Some(ResourceProbe("file:///readme")),
    samplePrompt     = Some(PromptProbe("greet", Map("name" -> "Ada")))
  )

object MyServerPerfSpec extends McpPerformanceSuite:
  def serverUnderTest = MyServer.build

  // No throughput or latency targets: they are unreliable on shared CI.
  def perfProfile = PerfProfile(
    ToolProbe("add", addArgs),
    calls = 5000,
    concurrency = 8,
    maxFailureRate = Some(0.0)
  )
```

The compliance suite reads the server's capabilities and checks only what the server declares,
so one profile fits any server. The probes supply valid inputs. Outside a test framework,
`McpBenchmark.run` returns the same `PerfReport`, with throughput and p50, p95 and p99 latency.

## Official conformance suites

`sbt conformance` runs the official MCP conformance suite against the example conformance
server. It is the authority on wire-level behaviour, and it runs in CI.

`sbt conformanceNext` runs the pre-release suite for protocol 2026-07-28, against the same server
and against the example `ConformanceClient`. Its expected failures, for the tasks extension and
OAuth, are listed in `conformance-next/baseline.yml`. The run fails if one of them starts
passing, so the list cannot go stale.
