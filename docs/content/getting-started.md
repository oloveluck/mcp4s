# Getting started

This page builds a small server that uses all three MCP primitives, connects a client to it, and
runs both. The rest of the site explains *why* things are shaped the way they are.

## A server

A server holds **tools** (functions the model may call), **resources** (data it may read) and
**prompts** (message templates it may reuse), and is reached over a transport.

```scala
import cats.effect.*
import mcp4s.protocol.ServerInfo
import mcp4s.server.*
import mcp4s.server.dsl.{Resource, *} // the DSL's Resource, not cats.effect's

@description("Add two numbers")
case class AddArgs(a: Double, b: Double) derives Schema

@description("Greet someone")
case class GreetArgs(name: String) derives Schema

object Calculator extends IOApp.Simple:
  val add =
    Tool.from[AddArgs].handle[IO](args => IO.pure(ok(s"${args.a + args.b}")))

  val version =
    Tool("version")
      .withDescription("Server version")
      .handle[IO](_ => IO.pure(ok("1.0.0")))

  val readme = Resource.text[IO]("file:///readme", "README")("A calculator.")

  val userRecord =
    Resource.template[IO]("user://{id}", "User", "Look up a user") { uri =>
      IO.pure(text(uri, s"""{"id":"${uri.split("/").last}"}"""))
    }

  val greet =
    Prompt.from[GreetArgs].handle[IO] { args =>
      IO.pure(messages(user(s"Hello, ${args.name}!")))
    }

  val server = McpServer[IO](ServerInfo("calculator", "1.0.0"))
    .withTools(add |+| version)
    .withResources(readme |+| userRecord)
    .withPrompts(greet)

  def run = server.http().run
```

What to notice:

- `Tool.from[AddArgs]` takes the tool's name from the class (`AddArgs` becomes `add`) and its
  description from the class's `@description`. `Tool("version")` spells both out. Either way, a
  tool is only a *definition* until you attach one handler with `handle`.
- The description matters more than anything else you write: the model reads it to decide
  whether to call the tool.
- `|+|` combines routes of the same kind. When two routes share a name, the first one wins.
- You never declare capabilities. A server with tools and prompts but no resources advertises
  tools and prompts.

To speak over stdin and stdout, which is what Claude Desktop expects, replace the last line with
`server.stdio.run`. For WebSocket, use `server.webSocket().run`. See
[Transports](concepts/transports.md).

## A client

A client connection is a `Resource`. Acquiring it opens the connection and performs the MCP
handshake; releasing it ends the session.

```scala
import cats.effect.*
import io.circe.Json, io.circe.syntax.*
import mcp4s.client.*
import mcp4s.client.syntax.* // JVM: http(url) builds an Ember client for you
import mcp4s.protocol.*

object Client extends IOApp.Simple:
  val client = McpClientBuilder[IO](ClientInfo("my-client", "1.0.0"))

  def run = client.http("http://localhost:3000/mcp").use: conn =>
    for
      tools  <- conn.listAllTools
      sum    <- conn.callTool("add", Json.obj("a" -> 5.asJson, "b" -> 3.asJson))
      readme <- conn.readResource("file:///readme")
      hello  <- conn.getPrompt("greet", Map("name" -> "Ada"))
      names   = tools.map(_.name)
      _      <- IO.println(s"$names / ${sum.textContent} / ${readme.text}")
    yield ()
```

The URL is the full MCP endpoint, including the path. After the handshake, `conn.serverInfo`,
`conn.serverCapabilities` and `conn.instructions` hold what the server sent.

To avoid writing JSON by hand, declare the endpoints once in an `McpService` and call them with
types from the client: `conn.call(Calculator.add)(AddArgs(5, 3))` returns the decoded result.
See [Services](guides/server.md#services).

## Run it

Start the server, then run the client, or explore the server with the MCP Inspector:

```bash
npx @modelcontextprotocol/inspector --transport http \
  --server-url http://localhost:3000/mcp
```

## Next steps

- [Architecture](concepts/architecture.md): how a request travels from the wire to your handler
  and back, and why the pieces are split the way they are.
- [Server guide](guides/server.md) and [Client guide](guides/client.md): everything each side
  can do.
