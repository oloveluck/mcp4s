# Server guide

A server is built from three kinds of routes and bound to a transport. This page covers each
kind, how routes combine, and services: endpoints shared with clients so that their calls are
typed.

## Tools

A tool is an endpoint definition plus exactly one handler. The definition holds the name, the
description, the typed input and, optionally, a typed output. The handler comes in one of four
shapes: `handle`, `handleWith`, `stream` and `streamWith`.

```scala
import mcp4s.server.dsl.*

@description("Search the index")
case class SearchArgs(
  @description("Free-text query") query: String,
  @description("Maximum number of hits") limit: Int = 10
) derives Schema

case class Hits(items: List[String]) derives Schema

object index:
  def search(q: String, n: Int): IO[List[String]] = ???
  def stream(q: String): fs2.Stream[IO, String]   = ???

// handle: arguments in, result out
val search = Tool.from[SearchArgs].handle[IO] { a =>
  index.search(a.query, a.limit).map(hits => ok(hits.mkString("\n")))
}

// .output[B]: the handler returns a B, advertised as outputSchema and sent
// as structuredContent. handleWith also receives the ToolContext.
val searchTyped = Tool("search_typed")
  .withDescription("Search, structured")
  .input[SearchArgs]
  .output[Hits]
  .handleWith[IO] { (a, ctx) =>
    ctx.log(LogLevel.Debug, "searching") *>
      index.search(a.query, a.limit).map(Hits(_))
  }

// stream: emit results as you go; on a plain call, the last value is the result
val searchStream = Tool("search_stream")
  .input[SearchArgs]
  .stream[IO](a => index.stream(a.query).map(ok(_)))
```

Points that are easy to miss:

- The description is the model's only guide to *when* to call the tool, and the field
  descriptions are its guide to *what* to pass. Write both.
- For failures the model should see and may be able to correct, such as bad input or a missing
  record, return `error("…")`, a result with `isError` set. Throw for failures that are the
  server's problem; they become JSON-RPC errors.
- `withAnnotations(ToolAnnotations(...))` tells hosts whether a tool is read-only, destructive or
  idempotent. `withTaskSupport` lets a long-running tool run as a
  [task](../concepts/server-to-client.md#tasks), on both protocol revisions.
- Use `handleWith` only when you need the context. With `handle`, the handler stays a plain
  function.

For tools that depend on a `Resource`, such as a connection pool or an HTTP client, use
`McpLifecycleTool`. It gives you a `Resource[F, Tools[F]]` that acquires the resource when the
server starts and releases it when the server stops.

## Resources

Resources are data addressed by URI. A static resource has a fixed URI. A template matches a URI
pattern and reads whatever URI the client asks for.

```scala
import mcp4s.server.dsl.{Resource, *} // the DSL's Resource, not cats.effect's

def loadUser(id: String): IO[String]    = ???
def configChanges: fs2.Stream[IO, Unit] = ???

val readme = Resource.text[IO]("file:///readme", "README")("Usage notes.")

val users = Resource.template[IO]("user://{id}", "User", "A user record") { uri =>
  loadUser(uri.split("/").last).map(text(uri, _))
}

val config =
  Resource.subscribable[IO]("config://app", "Configuration", configChanges) { uri =>
    IO.pure(text(uri, "{}"))
  }

val logs = Resource.collection[IO]("logs://today", "Today's logs")(
  IO.pure(List(text("logs://today/app", "started"), text("logs://today/db", "ready")))
)

val resources = readme |+| users |+| config |+| logs
```

The pattern is an [RFC 6570](https://www.rfc-editor.org/rfc/rfc6570) template. `{id}` stands for one
path segment, `{+path}` for a path with slashes, and `{?q,limit}` for an optional query. If you
read files for a `{+path}`, check that the result is still inside your directory: a client can ask
for `../`.

A collection answers one read with several contents, each with a URI of its own.

A subscribable resource makes the server advertise `resources.subscribe`. Clients that subscribe
to its URI receive `notifications/resources/updated` whenever the change stream emits. The stream
is subscribed to once per session, so derive it from an fs2 `Topic` or `SignallingRef`, not from
a single-consumer queue.

## Prompts

Prompts are message templates. A static prompt is a fixed list of messages. A prompt with
parameters takes a typed input, just like a tool, except that its arguments arrive as strings and
the schema parses them. Arguments with an enum type get completion for free.

```scala
enum Tone derives Schema:
  case Formal, Casual

case class GreetArgs(name: String, tone: Tone = Tone.Casual) derives Schema

val help = Prompt("help")
  .withDescription("How to use this server")
  .messages[IO](user("How do I use this?"))

val greet = Prompt.from[GreetArgs]
  .withDescription("Greet someone")
  .handle[IO](a => IO.pure(messages(user(s"Hello, ${a.name} (${a.tone})"))))

val prompts = help |+| greet
```

## Assembling and running

```scala
import mcp4s.protocol.ServerInfo
import mcp4s.server.*

val server = McpServer[IO](ServerInfo("search", "1.0.0"))
  .withTools(search |+| searchTyped |+| searchStream)
  .withResources(resources)
  .withPrompts(prompts)
  .withInstructions("Call search before answering questions about the index.")

// server.stdio.run            stdin and stdout, for hosts that start the server
// server.http().run           Streamable HTTP on :3000/mcp
// server.http(config).routes  plain http4s routes, to add your own middleware
// server.webSocket().run      WebSocket on :3000/ws
```

`withInstructions` sets the text the server returns from `initialize`, which hosts add to the
model's system prompt. Capabilities are derived from what you registered. `McpServer(...).toServer`
returns the plain `Server[F]`, which you can also implement directly if the DSL does not fit.

Servers combine too: `searchServer |+| adminServer` serves the routes of both. On a name clash
the left server's route wins, and the combined server keeps the left server's identity. Tools
behind a combined server keep their context, so sampling and progress still work.

## Services

A service declares a set of endpoints once. The server can then be checked for completeness, and
clients can call the endpoints with types. It is the mcp4s counterpart of a smithy4s service.

```scala
import mcp4s.schema.{McpService, Tool as Endpoint}
import mcp4s.protocol.description

case class AddArgs(a: Double, b: Double) derives Schema
case class AddResult(sum: Double) derives Schema

object Calculator extends McpService("calculator", "1.0.0"):
  val add = Endpoint("add")
    .withDescription("Add two numbers")
    .input[AddArgs]
    .output[AddResult]

  def endpoints = List(add)

val calculatorRoutes = ServiceRoutes(Calculator)(
  Calculator.add.handle[IO](a => IO.pure(AddResult(a.a + a.b)))
)
```

On the server, `ServiceRoutes` binds the handlers and throws at construction if an endpoint is
missing, duplicated or not declared by the service.

On the client, `conn.call(Calculator.add)(AddArgs(1, 2))` returns an `IO[AddResult]`. A result
with `isError` set is raised as `McpError.ToolExecutionError`, so a typed call never returns a
failure as a value. The wire format is still plain MCP, and any other client can call `add` with
JSON.
