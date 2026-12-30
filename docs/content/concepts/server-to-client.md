# Server-to-client traffic

Most of MCP is the client asking and the server answering. The other direction is where it gets
interesting. While a tool runs, the server can:

- report **progress**;
- write **log** lines;
- ask the client's model for a completion (**sampling**);
- ask the user a question (**elicitation**).

It can also push **resource updates** that a client subscribed to, and run **tasks** that outlive
the call that started them. mcp4s gives a handler all of this through one context object, and
delivers it the same way on every transport.

## The tool context

Attach a handler with `handleWith` (or `streamWith`) instead of `handle`, and it receives a
`ToolContext` along with the decoded arguments:

```scala
import mcp4s.server.dsl.*

case class ReviewArgs(path: String) derives Schema
case class Confirm(proceed: Boolean) derives Schema

def readFile(path: String): IO[String]            = ???
def rewrite(path: String, text: String): IO[Unit] = ???

def askModel(source: String) =
  val message = SamplingMessage(Role.User, SamplingTextContent(source))
  CreateMessageParams(List(message), maxTokens = 800)

val confirm =
  ElicitFormParams("Apply the suggestions?", Schema[Confirm].jsonSchema)

val review = Tool.from[ReviewArgs]
  .withDescription("Review a file and apply suggestions")
  .handleWith[IO] { (args, ctx) =>
    for
      _      <- ctx.log(LogLevel.Info, s"Reviewing ${args.path}")
      source <- readFile(args.path)
      _      <- ctx.progress(1, Some(3), Some("Asking the model"))
      reply  <- ctx.sampling.createMessage(askModel(source))
      _      <- ctx.progress(2, Some(3), Some("Waiting for you"))
      answer <- ctx.elicitation.elicit(confirm)
      result <- answer.action match
        case ElicitAction.Accept =>
          rewrite(args.path, reply.content.toString).as(ok("Applied"))
        case _ =>
          IO.pure(ok("Left unchanged"))
      _      <- ctx.progress(3, Some(3))
    yield result
  }
```

On a 2026-07-28 connection, the server never sends the client a request. Instead, each of these
calls ends the round with an `input_required` result, and the handler runs again once the client
has answered. See [Protocol versions](protocol-versions.md).

Each feature depends on what the *client* declared during the handshake. Calling `ctx.sampling`
when the client has no sampling handler fails with `McpError.SamplingNotSupported` instead of
hanging; check `ctx.sampling.supportsSampling` first if you need to. The server drops log lines
below the level the client set with `logging/setLevel`.

On the client, each of these features is a handler you add to the builder, and adding it is what
advertises the capability:

```scala
import mcp4s.client.{McpClientBuilder, Notifications}
import mcp4s.client.mcp.*
import mcp4s.protocol.*

def myLlm(p: CreateMessageParams): IO[CreateMessageResult] = ???
def askUser(p: ElicitParams): IO[ElicitResult]            = ???

val client = McpClientBuilder[IO](ClientInfo("my-client", "1.0.0"))
  .withSampling(Sampling[IO](myLlm))
  .withElicitation(Elicitation[IO](askUser))
  .withNotifications(Notifications[IO] {
    case ServerNotification.ResourceUpdated(uri) => IO.println(s"$uri changed")
    case ServerNotification.Log(m)               => IO.println(m.data.noSpaces)
  })
```

Progress is reported per request rather than through a global handler: pass a callback to
`callTool`, and only that call's notifications reach it.

## How it reaches the client

The spec separates messages that *relate to a request* (progress, logs, and sampling or
elicitation made while handling it) from messages that do not, such as a subscribed resource
changing. mcp4s keeps that distinction explicit in the server session, and each transport maps
it to a channel:

| Transport | Related to a request | Not related to a request |
|---|---|---|
| stdio, WebSocket | The connection | The connection |
| Streamable HTTP | The request's own SSE stream | The session's standalone GET stream |

Over HTTP, a sampling request is written to the tool call's stream. The client answers with a
POST, and the session matches the answer to the waiting handler by id. Nothing is ever broadcast
to more than one stream. A message sent after its request's stream has closed, for example by a
task that is still running, goes to the standalone stream instead.

## Resource subscriptions

A resource built with `Resource.subscribable` (or `Resource.polling`) carries a stream of
changes, and the server advertises `resources.subscribe`. Each session remembers the URIs its
client subscribed to with `conn.subscribeResource(uri)`. Matching changes become
`notifications/resources/updated` on that session's channel for unrelated messages.

The change stream is consumed once for each connected session, so build it from something that
supports several subscribers, such as an fs2 `Topic`.

## Tasks

A long-running tool can run as a task: the call returns at once, and the client collects the
result later. A tool opts in with `withTaskSupport(TaskSupport.Optional)` (or `Required`). The
handler is the same on both protocol revisions, but the client's side differs.

### 2026-07-28: the tasks extension

On the stateless protocol, tasks are the `io.modelcontextprotocol/tasks` extension (SEP-2663). A
server with task-supporting tools advertises it in `server/discover`, under
`capabilities.extensions`. A client opts in per request, by declaring the extension in the client
capabilities of that request's `_meta`.

Such a `tools/call` is answered at once with a task: `resultType: "task"`, plus the task's id,
status and timestamps. The handler runs in the background, and the client follows it with three
methods:

- `tasks/get` reports the task's status, and what goes with it:
    - `completed`: the tool result. A tool error is also `completed`, with `isError` set.
    - `failed`: the JSON-RPC error the handler raised.
    - `input_required`: the `inputRequests` the handler is waiting on.
- `tasks/update` answers input requests by key. Handlers ask with the usual `ctx.elicitation`,
  `ctx.sampling`, `ctx.listRoots` or `ctx.inputs`. Inside a task, the call waits for the answer
  instead of ending a round.
- `tasks/cancel` cancels the handler's fiber. Cancelling a finished task changes nothing.

If the client does not declare the extension, an `Optional` tool runs as an ordinary call and a
`Required` one fails with `-32021`.

Points to know when running tasks:

- A task id is 128 random bits and the only handle on the task. Treat it like a secret.
- Tasks are kept for `StatelessConfig.taskTtl`, one hour by default. A task still running then is
  cancelled. `taskPollInterval` and `maxTasks` set the other limits.
- Progress and log messages from inside a task are dropped, because the request that started it
  has already been answered.

A tool can also gather its input first and become a task only for the slow part. Wrap it in
`Tools.startTasksOnRequest`, and call `ctx.startTask` when the input is complete:

```scala
def askForTarget: ElicitParams              = ???
def runDeploy(target: Json): IO[ToolResult] = ???

Tools.startTasksOnRequest(
  mcp4s.schema
    .Tool("deploy")
    .withTaskSupport(TaskSupport.Optional)
    .handleWith[IO] { (_, ctx) =>
      for
        in <- ctx.inputs(Map("target" -> InputRequest.Elicit(askForTarget)))
        _  <- ctx.startTask // the call answers with a task here
        r  <- runDeploy(in("target"))
      yield r
    }
)
```

### 2025-11-25: task-augmented requests

A task-augmented `tools/call` (SEP-1686, experimental in 2025-11-25) returns at once with a task
id. The client polls `tasks/get` and fetches the outcome with `tasks/result`.

A server with task-supporting tools advertises the `tasks` capability. The dispatcher runs the
handler in a background fiber, tracks its status (`working`, then `completed`, `failed` or
`cancelled`), and keeps the result for the task's time to live. As the spec requires, a tool
error result is reported as a `failed` task whose result can still be fetched.

```scala
val path = Json.obj("path" -> Json.fromString("src/Main.scala"))

conn.callToolTask("review", path).flatMap { task =>
  conn.taskResult(task.taskId) // answered once the task has finished
}
```

Progress and logs that a task sends after its original call returned go to the standalone
channel. A client that keeps the GET stream open, as the mcp4s client does by default, still
sees them.
