# mcp4s

mcp4s is a Scala 3 implementation of the [Model Context Protocol](https://modelcontextprotocol.io/)
(MCP), built on cats-effect, fs2, http4s and circe. It runs on the JVM, Scala.js and Scala Native.

MCP is how AI applications reach the outside world. A **server** offers *tools* the model can
call, *resources* it can read and *prompts* it can reuse. A **client**, such as Claude Desktop,
an IDE agent or your own app, connects to servers and uses what they offer. With mcp4s you can
write either side, or both.

## Thirty seconds

```scala
import cats.effect.*
import mcp4s.protocol.ServerInfo
import mcp4s.server.*
import mcp4s.server.dsl.*

@description("Add two numbers")
case class AddArgs(a: Double, b: Double) derives Schema

object Calculator extends IOApp.Simple:
  val add =
    Tool.from[AddArgs].handle[IO](args => IO.pure(ok(s"${args.a + args.b}")))

  val server = McpServer[IO](ServerInfo("calculator", "1.0.0")).withTools(add)

  def run = server.http().run // Streamable HTTP on :3000/mcp
```

This example shows the three ideas the library is built on:

- **Describe a type once.** `derives Schema` is the only description of `AddArgs`. The JSON
  Schema the model sees, the decoder that validates its arguments and the prompt-argument
  metadata are all derived from it, so they cannot disagree.
- **An endpoint is a value.** `Tool.from[AddArgs]` is a definition with no behaviour. Attach a
  handler and it becomes a route. Share the same value with a client and its calls are typed.
- **Everything composes.** Routes combine with `|+|`, and so do servers. A server advertises
  exactly the capabilities of what you registered.

## Where to go next

| If you want to… | Read |
|---|---|
| Build a server and a client, and run them | [Getting started](getting-started.md) |
| See how the pieces fit before writing much code | [Architecture](concepts/architecture.md) |
| Know what `derives Schema` handles | [Schema](concepts/schema.md) |
| Choose a transport, or see how one works | [Transports](concepts/transports.md) |
| Let a tool talk back to the client | [Server-to-client traffic](concepts/server-to-client.md) |
| Secure, test or benchmark a server | [Guides](guides/README.md) |
| Find out why something fails | [Troubleshooting](guides/troubleshooting.md) |

These pages explain the design and the decisions behind it. For exact signatures, use the
Scaladoc and the source. Every Scala snippet on this site is compiled against the real API on
each build.

## Installation

<!-- doc-snippet: skip -->
```scala
libraryDependencies ++= Seq(
  "io.github.oloveluck" %%% "mcp4s-core"   % "0.5.0",
  "io.github.oloveluck" %%% "mcp4s-server" % "0.5.0", // servers
  "io.github.oloveluck" %%% "mcp4s-client" % "0.5.0"  // clients
)
```

`%%%` picks the JVM, Scala.js or Scala Native artifact. Use `%%` in a JVM-only build.
`mcp4s-testkit` adds compliance and performance suites for any MCP server; see
[Testing](guides/testing.md).
