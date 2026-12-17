# Protocol versions

MCP has two shapes. Revisions up to **2025-11-25** are *session based*: the client opens a session
with `initialize`, the server remembers what was negotiated, and either side may send the other a
request at any time. **2026-07-28** is *stateless*: there is no handshake and no session, every
request carries what the server needs to answer it, and the server never sends a request of its
own. mcp4s speaks both, on every transport, from the same server and client code.

## What changes on the wire

| | 2025-11-25 and earlier | 2026-07-28 |
|---|---|---|
| Opening | `initialize` then `notifications/initialized` | none; `server/discover` is optional |
| Who the client is | negotiated once, held by the session | `_meta` on every request: protocol version, client capabilities, client info |
| Server asks the client something | a request (`sampling/createMessage`, `elicitation/create`, `roots/list`) | an `input_required` result; the client answers and retries |
| Log level | `logging/setLevel` | `io.modelcontextprotocol/logLevel` in each request's `_meta` |
| Change notifications | session stream; `resources/subscribe` | a `subscriptions/listen` request, held open |
| HTTP | `Mcp-Session-Id`, standalone GET stream | `Mcp-Method`, `Mcp-Name`, `Mcp-Param-*` headers; errors carry 4xx statuses |
| Tasks | built in (experimental) | the `io.modelcontextprotocol/tasks` extension, opted into per request |

Results also gain a `resultType` (`complete`, `input_required`, or `task` when the tasks
extension created a task; a missing one means `complete`)
and list results carry caching hints (`ttlMs`, `cacheScope`).

## The server: one handler, both eras

You write tools, resources and prompts once. A transport looks at each incoming request: one
carrying the stateless `_meta` (or `server/discover`, or `subscriptions/listen`) is answered
statelessly, and anything else goes to a session as before. A single HTTP endpoint, stdio pipe or
WebSocket can carry both at once.

The tool context hides the biggest difference. On a session, `ctx.sampling.createMessage` sends a
request and waits for the answer. On 2026-07-28 the same call ends the round with an
`input_required` result. The client answers it and retries, and the handler runs again from the
top with the answer available. That means a handler should do its side effects *after* it has
gathered its inputs. When a handler needs several answers at once, ask for them together, so the
client can collect them in one round:

```scala
import mcp4s.server.dsl.*

val greet = Tool("greet").withDescription("Greets the user by name")
  .handleWith[IO] { (_, ctx) =>
    val askName = InputRequest.Elicit(
      ElicitFormParams(
        "What is your name?",
        JsonSchema.obj("name" -> JsonSchema.string("Your name")).required("name")
      )
    )
    ctx.inputs(Map("name" -> askName)).map { answers =>
      val name = answers("name").hcursor.downField("content").get[String]("name")
      ok(s"Hello, ${name.getOrElse("there")}!")
    }
  }
```

Prompts get the same context through `Prompt(...).handleWith`. The answers collected so far
travel with the client in a `requestState` token, signed with HMAC-SHA-256 and bound to the
call's method, target and arguments. A tampered, expired or replayed token is rejected with
`-32602`. Requests for a capability the client did not declare fail with `-32021` instead of
waiting.

Each server instance signs with a random key by default. Behind a load balancer, give every
instance the same key, so whichever instance receives the retry can verify it:

```scala
import mcp4s.server.StatelessConfig
import scodec.bits.ByteVector

def sharedKey: ByteVector = ??? // e.g. 32 bytes from your secret store

val config = HttpConfig(stateless = StatelessConfig(requestStateKey = Some(sharedKey)))
```

Change notifications come from `Server.listChanges` (tool, prompt and resource list changes) and
`Server.resourceChanges`. They reach session clients as before, and reach stateless clients
through any open `subscriptions/listen` stream whose filter asks for them.

## The client: discovered, or chosen

Each client transport config takes a `protocol: ProtocolPreference`:

- `Auto`, the default, sends `server/discover` and uses 2026-07-28 when the server offers it. A
  server that rejects discover gets an `initialize` session instead.
- `Legacy` always opens a session. Use it when you rely on `resources/subscribe` or
  `logging/setLevel`, or on the 2025-11-25 form of tasks.
- `Stateless(version)` speaks only 2026-07-28, and fails to connect otherwise.

On a stateless connection the same `McpConnection` methods work. The connection fills in `_meta`,
answers `input_required` rounds with your sampling, elicitation and roots handlers, and retries
on its own. It also retries once with a mutually supported version if the server answers
`-32022`. `setLogLevel` sets the level sent with later requests. Notifications arrive through
`listen`:

```scala
import mcp4s.client.ProtocolPreference
import mcp4s.client.transport.HttpClientTransport

def connect(http: org.http4s.client.Client[IO])(using Tracer[IO]) =
  val client = McpClientBuilder[IO](ClientInfo("my-client", "1.0.0")).toClient
  val config = HttpTransportConfig[IO]("http://localhost:3000/mcp", protocol = ProtocolPreference.Auto)
  HttpClientTransport.connect[IO](client, config, http)

def toolChanges(conn: McpConnection[IO]): Stream[IO, ServerNotification] =
  conn.listen(SubscriptionFilter(toolsListChanged = Some(true)))
```

`conn.isStateless` and `conn.protocolVersion` tell you which era a connection settled on.

Over HTTP, the client mirrors tool arguments annotated with `x-mcp-header` into `Mcp-Param-*`
headers, so gateways can route on them without parsing the body. Tools whose annotations are
invalid are left out of `listTools`, as the spec requires.

## What is not covered

The client does not run OAuth flows: it sends the bearer token or headers you configure with
`McpAuth`. The conformance baseline in `conformance-next/baseline.yml` lists exactly those
scenarios. Task status notifications (`notifications/tasks` on a listen stream, optional in the
tasks extension) are not sent; clients poll `tasks/get`.
