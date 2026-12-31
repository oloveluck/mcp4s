# Client guide

A client connects to one server at a time, performs the handshake, and then calls tools, reads
resources and gets prompts. It can also respond to the server: provide roots, run sampling, ask
the user questions (elicitation) and receive notifications. You configure all of this by adding
handlers to a builder, and the client advertises exactly what you added.

## Building and connecting

```scala
import mcp4s.client.mcp.*
import mcp4s.client.syntax.* // JVM: http(url) and webSocket(url) without a Client[F]
import mcp4s.client.transport.*
import mcp4s.protocol.*

def myLlm(p: CreateMessageParams): IO[CreateMessageResult] = ???

val client = McpClientBuilder[IO](ClientInfo("my-client", "1.0.0"))
  .withRoots(Roots[IO]("file:///workspace", "Workspace"))
  .withSampling(Sampling[IO](myLlm))

// Each transport method returns a Resource[IO, McpConnection[IO]].
val overStdio = client.stdio("node", "server.js")
val overHttp  = client.http("http://localhost:3000/mcp")
val overWs    = client.webSocket("ws://localhost:3000/ws")

// On every platform: pass your own http4s Client, and set auth and timeouts
// in the config.
val configured = client.http(
  HttpTransportConfig[IO](
    "https://api.example.com/mcp",
    auth = Some(McpAuth.Bearer("token"))
  ),
  httpClient
)
```

The connection is a `Resource`: acquiring it connects, and releasing it ends the session (over
HTTP, with a `DELETE`). URLs are the full endpoint, including the path.

By default, the client first sends `server/discover` to find out whether the server speaks the
stateless revision, 2026-07-28. If it does not, the client runs `initialize`. To pin one kind of
revision, set `protocol` on the transport config; see
[Protocol versions](../concepts/protocol-versions.md).

`http(url)` without a `Client`, and `webSocket`, are JVM-only. On Scala.js and Scala Native, pass
a `Client[F]` for the platform. Tracing is off unless a `given Tracer[IO]` is in scope.

## Calling the server

```scala
import io.circe.Json, io.circe.syntax.*

val args = Json.obj("a" -> 1.asJson, "b" -> 2.asJson)

overHttp.use: conn =>
  for
    tools   <- conn.listAllTools // all pages; listTools(cursor) reads one
    result  <- conn.callTool("add", args)
    tracked <- conn.callTool(
                 "index",
                 Json.obj(),
                 p => IO.println(s"${p.progress}/${p.total}")
               )
    readme  <- conn.readResource("file:///readme")
    prompt  <- conn.getPrompt("greet", Map("name" -> "Ada"))
    _       <- conn.subscribeResource("config://app")
    _       <- conn.setLogLevel(LogLevel.Warning)
  yield ()
```

After the handshake, `conn.serverInfo`, `conn.serverCapabilities`, `conn.protocolVersion` and
`conn.instructions` hold what the server sent. `conn.supportsTools` and similar methods check the
capabilities for you. Every call can be cancelled: cancelling its fiber sends
`notifications/cancelled` to the server.

A resource usually holds one content, which `readResource` returns. For a collection, such as a
directory of files, `conn.readResourceContents(uri)` returns all of them.

A result with `isError` set is a *tool* failure that the model may react to, so it is returned,
not raised. Protocol failures are raised as `McpError`. Connection failures are raised as
whatever the transport threw. See [Errors](../reference/errors.md).

## Typed calls

With a shared `McpService` (see [Services](server.md#services)), you can skip JSON entirely:

```scala
import mcp4s.client.TypedClient.*
import mcp4s.schema.{Schema, Tool as Endpoint}

case class AddArgs(a: Double, b: Double) derives Schema
case class AddResult(sum: Double) derives Schema

val add = Endpoint("add").input[AddArgs].output[AddResult]

overHttp.use(conn => conn.call(add)(AddArgs(1, 2))) // IO[AddResult]
```

## Receiving messages from the server

Progress goes to a callback per call, as shown above. Everything else the server sends outside a
request arrives at the notification handler as a `ServerNotification`: resource updates, list
changes, log messages and task status.

Notifications are handled one at a time, in the order they arrive. The handler may use the
connection, for example to list the tools again after a change. A call's result does not wait for
the handler, so a log message sent during a call can be handled just after the call returns. If
the handler fails, the error is printed to stderr and the connection carries on.

A stateless connection has no session for the server to push on. Instead, open
`conn.listen(filter)` for the changes you want; the stream delivers them for as long as you
consume it.

Sampling and elicitation are requests from the server that your handlers answer. See
[Server-to-client traffic](../concepts/server-to-client.md).

## Tasks

On a 2026-07-28 connection, `conn.tasks` speaks the tasks extension, and `conn.tasks.offered`
tells you whether the server offers it. `conn.tasks.callTool(name, args)` declares the extension
for that one call. It returns `ToolCallOutcome.Completed(result)` if the server answered at once,
or `ToolCallOutcome.Created(task)` if the call became a task:

```scala
val scene = Json.obj("scene" -> Json.fromString("intro"))

conn.tasks.callTool("render", scene).flatMap {
  case ToolCallOutcome.Completed(result) => IO.pure(result)
  case ToolCallOutcome.Created(task)     => conn.tasks.await(task.taskId)
}
```

`await` polls until the task ends, and answers its input requests with your elicitation, sampling
and roots handlers. `get`, `update` and `cancel` give you the individual steps. Plain
`conn.callTool` never declares the extension, so it always waits for the result.

On a session (`ProtocolPreference.Legacy`, or a server without 2026-07-28),
`conn.callToolTask(name, args)` starts a 2025-11-25 task-augmented call and returns the task.
`getTask`, `taskResult`, `cancelTask` and `listTasks` manage it, and `conn.supportsToolTasks`
tells you whether the server accepts tasks.
