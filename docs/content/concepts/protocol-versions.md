# Protocol versions

MCP comes in two shapes. Revisions up to **2025-11-25** are *session-based*: the client opens a
session with `initialize`, the server remembers what was negotiated, and either side may send the
other a request at any time. **2026-07-28** is *stateless*: there is no handshake and no session,
every request carries what the server needs to answer it, and the server never sends a request of
its own. mcp4s speaks both, on every transport, from the same server and client code.

## What changes on the wire

| | 2025-11-25 and earlier | 2026-07-28 |
|---|---|---|
| Opening | `initialize`, then `notifications/initialized` | None; `server/discover` is optional |
| Client identity | Negotiated once and kept by the session | `_meta` on every request: protocol version, client capabilities, client info |
| Server asks the client | A request: `sampling/createMessage`, `elicitation/create`, `roots/list` | An `input_required` result; the client answers and retries |
| Log level | `logging/setLevel` | `io.modelcontextprotocol/logLevel` in each request's `_meta` |
| Change notifications | The session stream; `resources/subscribe` | A `subscriptions/listen` request, held open |
| HTTP | `Mcp-Session-Id`, standalone GET stream | `Mcp-Method`, `Mcp-Name` and `Mcp-Param-*` headers; errors use 4xx statuses |
| Tasks | Built in (experimental) | The `io.modelcontextprotocol/tasks` extension, opted into per request |

Results also gain a `resultType`: `complete`, `input_required`, or `task` when the tasks extension
created a task. A result without one is `complete`. List results carry caching hints (`ttlMs`,
`cacheScope`).

## The server: one handler for both

You write tools, resources and prompts once. A transport inspects each incoming request. A
request that carries the stateless `_meta`, or is `server/discover` or `subscriptions/listen`, is
answered statelessly. Anything else goes to a session as before. A single HTTP endpoint, stdio
pipe or WebSocket can carry both kinds at once.

The tool context hides the biggest difference. On a session, `ctx.sampling.createMessage` sends a
request and waits for the answer. On 2026-07-28, the same call ends the round with an
`input_required` result. The client answers and retries, and the handler runs again from the
start with the answer available.

Two consequences for handlers:

- Perform side effects *after* gathering the inputs, because the code before that may run more
  than once.
- When a handler needs several answers, ask for them together so that the client can collect
  them in one round:

```scala
import mcp4s.server.dsl.*

val askName = InputRequest.Elicit(
  ElicitFormParams(
    "What is your name?",
    JsonSchema.obj("name" -> JsonSchema.string("Your name")).required("name")
  )
)

val greet = Tool("greet")
  .withDescription("Greets the user by name")
  .handleWith[IO] { (_, ctx) =>
    ctx.inputs(Map("name" -> askName)).map { answers =>
      val content = answers("name").hcursor.downField("content")
      val name    = content.get[String]("name").getOrElse("there")
      ok(s"Hello, $name!")
    }
  }
```

Prompts get the same context through `Prompt(...).handleWith`.

The answers collected so far travel with the client in a `requestState` token. The token is
signed with HMAC-SHA-256 and bound to the call's method, target and arguments, and the server
rejects a tampered, expired or replayed token with `-32602`. A request for a capability the
client did not declare fails at once with `-32021` instead of waiting.

By default, each server instance signs with a random key. Behind a load balancer, give every
instance the same key, so that whichever instance receives the retry can verify it:

```scala
import mcp4s.server.StatelessConfig
import scodec.bits.ByteVector

def sharedKey: ByteVector = ??? // e.g. 32 bytes from your secret store

val config =
  HttpConfig(stateless = StatelessConfig(requestStateKey = Some(sharedKey)))
```

Change notifications come from `Server.listChanges` (changes to the tool, prompt and resource
lists) and `Server.resourceChanges`. Session clients receive them as before. Stateless clients
receive them through any open `subscriptions/listen` stream whose filter asks for them.

## The client: discovered or chosen

Each client transport config takes a `protocol: ProtocolPreference`:

- `Auto`, the default, sends `server/discover` and uses 2026-07-28 when the server offers it. If
  the server rejects the request, the client opens an `initialize` session instead. It does the
  same, on a new connection, if the server hangs up, and if there is no answer within half of
  `Timeouts.init` (15 seconds by default). Choose `Legacy` for a server that ignores the request,
  so that connecting does not have to wait.
- `Legacy` always opens a session. Use it if you rely on `resources/subscribe`,
  `logging/setLevel` or the 2025-11-25 form of tasks.
- `Stateless(version)` speaks only 2026-07-28, and fails to connect otherwise.

A stateless connection supports the same `McpConnection` methods. The connection fills in
`_meta`, answers `input_required` rounds with your sampling, elicitation and roots handlers, and
retries on its own. If the server answers `-32022`, it retries once with a version both sides
support. `setLogLevel` sets the level sent with later requests. Notifications arrive through
`listen`:

```scala
import mcp4s.client.ProtocolPreference
import mcp4s.client.transport.HttpClientTransport

def connect(http: org.http4s.client.Client[IO])(using Tracer[IO]) =
  val client = McpClientBuilder[IO](ClientInfo("my-client", "1.0.0")).toClient
  val config = HttpTransportConfig[IO](
    "http://localhost:3000/mcp",
    protocol = ProtocolPreference.Auto
  )
  HttpClientTransport.connect[IO](client, config, http)

def toolChanges(conn: McpConnection[IO]): Stream[IO, ServerNotification] =
  conn.listen(SubscriptionFilter(toolsListChanged = Some(true)))
```

`conn.isStateless` and `conn.protocolVersion` tell you which kind of revision a connection
settled on.

Over HTTP, the client copies tool arguments annotated with `x-mcp-header` into `Mcp-Param-*`
headers, so gateways can route on them without parsing the body. As the spec requires, tools
whose annotations are invalid are left out of `listTools`.

## What is not supported

The client does not run OAuth flows: it sends the bearer token or headers you configure with
`McpAuth`. The conformance baseline in `conformance-next/baseline.yml` lists exactly those
scenarios.

The server does not send task status notifications (`notifications/tasks`), which are optional in
the tasks extension. Clients poll `tasks/get` instead.
