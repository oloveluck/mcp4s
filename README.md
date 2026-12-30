# MCP4S

Build [Model Context Protocol](https://modelcontextprotocol.io/) (MCP) servers and clients in
Scala 3. MCP is how AI applications such as Claude call your functions and read your data.

[![Docs](https://img.shields.io/badge/docs-oloveluck.github.io%2Fmcp4s-blue)](https://oloveluck.github.io/mcp4s/) [![Maven Central](https://img.shields.io/maven-central/v/io.github.oloveluck/mcp4s-core_3)](https://central.sonatype.com/search?q=io.github.oloveluck)

You describe a tool's arguments as a case class, and mcp4s works out the JSON Schema, decoding and
validation. It is built on cats-effect, fs2, http4s and circe.

## Installation

Add to your `build.sbt`:

```scala
libraryDependencies ++= Seq(
  "io.github.oloveluck" %%% "mcp4s-core" % "0.5.0",
  "io.github.oloveluck" %%% "mcp4s-server" % "0.5.0", // for servers
  "io.github.oloveluck" %%% "mcp4s-client" % "0.5.0"  // for clients
)
```

`%%%` cross-resolves the artifact for your platform — mcp4s is published for
the JVM, Scala.js (Node), and Scala Native. (Use `%%` for a JVM-only project.)

## Quick start

A server with one tool, `add`, on `http://localhost:3000/mcp`:

```scala
import cats.effect.*
import mcp4s.protocol.ServerInfo
import mcp4s.server.*
import mcp4s.server.dsl.*

@description("Add two numbers")
case class AddArgs(a: Double, b: Double) derives Schema

object Calculator extends IOApp.Simple:
  val add = Tool.from[AddArgs].handle[IO](args => IO.pure(ok(s"${args.a + args.b}")))

  def run = McpServer[IO](ServerInfo("calculator", "1.0.0")).withTools(add).http().run
```

And a client that calls it:

```scala
import cats.effect.*
import io.circe.Json, io.circe.syntax.*
import mcp4s.client.*
import mcp4s.client.syntax.*
import mcp4s.protocol.*

object Client extends IOApp.Simple:
  def run =
    McpClientBuilder[IO](ClientInfo("my-client", "1.0.0")).http("http://localhost:3000/mcp").use: conn =>
      conn
        .callTool("add", Json.obj("a" -> 5.asJson, "b" -> 3.asJson))
        .flatMap(sum => IO.println(sum.textContent))
```

[Getting started](https://oloveluck.github.io/mcp4s/getting-started.html) adds resources and
prompts, and shows how to use stdio (for Claude Desktop) or WebSocket instead of HTTP.

## Modules

| Module | Description |
|--------|-------------|
| **core** | The protocol's types and their JSON encoding |
| **server** | Servers over HTTP, WebSocket or stdio |
| **client** | Clients that connect to MCP servers |
| **testkit** | Fixtures and ready-made suites for testing your own server |

## Development

```bash
sbt compile              # Compile all modules (JVM + JS + Native)
sbt test                 # Run all tests
sbt conformance          # Run MCP conformance tests (requires Node.js 18+)
sbt conformanceNext      # Conformance for protocol 2026-07-28, server and client
sbt publishLocal         # Publish locally

# Target a single platform with the rootJVM / rootJS / rootNative aggregates:
sbt rootJVM/test
```

The [documentation site](https://oloveluck.github.io/mcp4s/) has guides for servers, clients, transports and testing.

## License

Apache 2.0 - see [LICENSE](LICENSE) for details.

## Links

- [MCP Specification](https://spec.modelcontextprotocol.io/)
- [MCP Documentation](https://modelcontextprotocol.io/)
