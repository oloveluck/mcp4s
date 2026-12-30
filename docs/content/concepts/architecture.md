# Architecture

MCP is JSON-RPC 2.0 with a fixed vocabulary: `initialize`, `tools/call`, `resources/read`, a
handful of notifications, and a few requests that flow the *other* way, from server to client.
mcp4s is a stack of small layers. The vocabulary is implemented once, in one place, and every
transport and every handler sits on top of it.

## The layers

```
             ┌──────────────────────────────────────────────────────────┐
  your code  │  handlers (tools / resources / prompts)                  │
             ├──────────────────────────────────────────────────────────┤
  mcp4s-core │  Schema[A]  →  ToolEndpoint / PromptEndpoint             │  describe
             ├──────────────────────────────────────────────────────────┤
  mcp4s-     │  Tools[F] |+| Resources[F] |+| Prompts[F]  →  Server[F]  │  route
  server     ├──────────────────────────────────────────────────────────┤
             │  Dispatcher  (one per session: state, tasks, subs)       │  speak MCP
             ├──────────────────────────────────────────────────────────┤
             │  ServerSession  (correlation, tool context, outbound)    │  talk back
             ├──────────────────────────────────────────────────────────┤
             │  stdio  ·  Streamable HTTP  ·  WebSocket                 │  carry
             └──────────────────────────────────────────────────────────┘
```

Each layer knows only the one below it:

- **Schema** turns a Scala type into everything the protocol needs to know about it. It lives in
  `mcp4s-core` because both sides use it.
- **Endpoints** (`ToolEndpoint[I, O]`, `PromptEndpoint[I]`) are *definitions*: a name, a
  description, and typed input and output. They have no behaviour, so a client and a server can
  share them.
- **Routes** (`Tools`, `Resources`, `Prompts`) are endpoints with handlers attached. They form a
  `Semigroup`: they combine with `|+|`, and the first match wins.
- **`Server[F]`** is the plain interface the protocol layer calls: list tools, call a tool, read a
  resource, get a prompt. `McpServer` builds one from routes and derives its capabilities from
  what was registered. You can also implement the trait by hand.
- **`Dispatcher`** is the protocol state machine for *one session*. It performs the `initialize`
  handshake and version negotiation, and tracks in-flight requests so that
  `notifications/cancelled` can interrupt them. It remembers the client's log level and resource
  subscriptions, runs task-augmented calls, maps method names to `Server` calls, and turns
  failures into JSON-RPC errors.
- **`ServerSession`** handles the messages that go *from* the server. It matches
  server-initiated requests (sampling, elicitation) with the client's answers, builds the
  `ToolContext` a handler sees, and forwards changes to subscribed resources. All three
  transports share it.
- **Transports** only frame and carry bytes. Stdio reads lines, Streamable HTTP maps messages
  onto POSTs and SSE streams, and WebSocket uses frames. None of them knows what a tool is.

## A request, end to end

A `tools/call` over Streamable HTTP goes through these steps:

1. The client POSTs one JSON-RPC request with `Accept: text/event-stream`.
2. The transport finds the session from the `Mcp-Session-Id` header, opens an SSE stream for this
   request, and hands the message to the session.
3. `ServerSession` passes it to the `Dispatcher`. The dispatcher checks that the session is
   initialized, builds a `ToolContext` bound to *this request's* stream, and calls
   `Server.callToolWithContext`.
4. `Server` finds the route by name. The route decodes the arguments with the endpoint's schema
   and runs your handler.
5. Anything the handler sends through the context (progress, log lines, a sampling request) is
   written to the request's stream as it happens. A sampling request waits on a `Deferred` until
   the client POSTs the answer, which the session matches by id.
6. The handler's result is encoded and wrapped in a JSON-RPC response. The response is written
   as the last event, and the stream ends.

Over WebSocket and stdio, steps 2 and 5 use the single two-way connection instead of a stream
per request. Everything in between is the same code.

## The client side

```
  McpClientBuilder  →  McpClient
                         handlers: roots, sampling, elicitation, notifications
                              │
                       ConnectionRunner   handshake · correlation · timeouts
                              │
                          McpChannel      stdio · HTTP · WebSocket
                              │
                       McpConnection      what your code holds
```

Every client transport implements `McpChannel`, a two-method contract: send a message, and
expose the stream of incoming messages. A single `ConnectionRunner` adds MCP on top. It performs
the handshake, matches responses to requests with one timeout policy, and routes progress to the
callback of the request it belongs to. It also answers server-initiated requests with your
handlers, and fails everything in flight when the connection closes. This is why sampling works
the same way over HTTP, WebSocket and stdio, and why a new transport only has to handle framing.

## Design decisions

**Capabilities are derived, never declared.** The `tools` capability appears when you register a
tool, `resources.subscribe` when a resource is subscribable, and `tasks` when a tool declares
task support. A client advertises `sampling` when it has a sampling handler. There is no way to
claim something you cannot do.

**One session, one dispatcher.** All protocol state belongs to a session, so concurrent clients
never share initialization state, subscriptions or tasks. A stateless HTTP deployment is the
same code with a single shared session.

**Server-to-client messages belong to a request.** The spec says that messages a server sends
while handling a request should relate to that request, and must never be broadcast across
streams. The HTTP transport gives every streamed request its own queue. Messages that relate to
no request, such as a subscribed resource changing, go to the session's standalone stream. The
shared queue this design replaced lost notifications under concurrency.

**Composition over configuration.** Routes and servers are semigroups. A server for a new domain
is a value you `|+|` onto an existing one. Middleware is ordinary http4s middleware applied to
`server.http(config).routes`. There are no plugin hooks.

**Effect-polymorphic and resource-safe.** Everything is written in `F[_]` with cats-effect
constraints. Connections, subprocesses, sessions and SSE streams are `Resource`s or fibers scoped
to one. A client that disconnects cancels the handler serving it, and nothing leaks.

**The spec, and only the spec.** mcp4s implements MCP 2026-07-28 and 2025-11-25 (see
[Protocol versions](protocol-versions.md)) and negotiates down to 2024-11-05 with older peers.
Methods that are not in the spec are not offered, and the draft revision in progress is not
implemented until it is released.

## Modules

| Module | Contains | Platforms |
|---|---|---|
| `mcp4s-core` | Protocol types and codecs, `Schema`, endpoints, `McpChannel` | JVM, JS, Native |
| `mcp4s-server` | The DSL, `McpServer`, `Dispatcher`, sessions, server transports | JVM, JS, Native |
| `mcp4s-client` | `McpClientBuilder`, `ConnectionRunner`, `McpConnection`, client transports | JVM, JS, Native (WebSocket client: JVM only) |
| `mcp4s-testkit` | Test servers and clients, compliance and performance suites | JVM, JS, Native (suites: JVM only) |
