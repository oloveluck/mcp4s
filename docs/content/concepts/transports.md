# Transports

A transport carries JSON-RPC messages between a client and a server. mcp4s ships the three
transports the spec defines. Each one is a thin framing layer over the same session engine, so
your server and client code stays the same when you change transport.

| Transport | Messages travel as | Typical use | Server-initiated messages |
|---|---|---|---|
| **stdio** | Newline-delimited JSON on stdin and stdout | Hosts such as Claude Desktop that start the server as a subprocess | The same pipe |
| **Streamable HTTP** | One POST per client message, SSE streams for server messages | Services behind load balancers and proxies | The request's SSE stream, or a standalone GET stream |
| **WebSocket** | Text frames on one socket | Clients that exchange many small messages | The same socket |

Use stdio when a host starts your server, HTTP when you deploy a service, and WebSocket when you
control both ends and want the lowest latency. They offer the same features: sampling,
elicitation, progress, subscriptions and tasks work on all three. Each also carries both kinds of
protocol revision and routes every message by its shape; see
[Protocol versions](protocol-versions.md).

To bind a transport, call a method on the server (`server.stdio.run`, `server.http().resource`,
`server.webSocket().resource`) or on the client (`client.stdio(...)`, `client.http(...)`,
`client.webSocket(...)`). The configuration classes live in `mcp4s.server.transport` and
`mcp4s.client.transport`, and the Scaladoc documents their fields.

## stdio

This is the simplest mapping. The client writes one JSON-RPC message per line to the server's
stdin and reads one message per line from its stdout. Anything else the server prints must go to
stderr.

Requests are handled concurrently, and responses are written as they complete. Order does not
matter, because JSON-RPC matches responses to requests by id. This is what makes
`notifications/cancelled` useful: the server reads it while the call it cancels is still
running. Requests from the server to the client use the same pipe, and the client's answers are
matched back to the waiting tool.

Closing stdin ends the server. It first finishes the requests that are still running, for up to
`StdioConfig.shutdownTimeout`, and answers them. The mcp4s client ends a server this way too, and
terminates it only if it is still running after `StdioTransportConfig.shutdownTimeout`.

`StdioTransport.runWith(server, input, output)` runs the same protocol over any byte streams.
The transport's own tests use it to run without a subprocess.

## Streamable HTTP

Most of the spec's transport section is about this one. The server exposes one endpoint, `/mcp`
by default, and three HTTP methods on it.

**POST** carries one client message. When the client accepts `text/event-stream`, the server
answers a *request* with an SSE stream: it carries everything the handler emits for that request
and ends with the response. Otherwise the answer is a single JSON object. *Notifications* and
*responses* from the client get `202 Accepted` with no body.

**GET** opens the session's *standalone* stream. It carries server messages that relate to no
request, such as a subscribed resource changing, or a task finishing after its original call
returned. A session has at most one. The mcp4s client opens it automatically after the
handshake.

**DELETE** ends the session.

State belongs to sessions. The server issues an `Mcp-Session-Id` in response to `initialize`, and
the client sends it back on every later request. A request with an unknown id gets `404`. The
mcp4s client then starts a new session, repeats its subscriptions and log level there, and sends the
request again, so calls go on after a server restart. The negotiated protocol version travels in the
`MCP-Protocol-Version` header, and an unsupported version is refused with `400`. For a stateless
deployment, set `enableSessions = false`: there is one shared session, no session header, and
`initialize` is accepted more than once.

Without sessions the server cannot tell clients apart, so it leaves out what one client could use
to affect or observe another:

- There is no GET stream (`405`), and so no resource subscriptions or change notifications.
- `logging/setLevel` is accepted but changes nothing: clients receive every log message.
- `tasks/list` is not offered. A client follows its own tasks by id, and ids are random.

One thing is still shared: the client capabilities a tool sees are those of the last client that
initialized. Clients on 2026-07-28 have none of these limits, because each request says what its
client supports.

Two details shape behaviour you can observe:

- **Every streamed request has its own queue.** Progress, log lines and sampling requests sent
  while a request is handled appear on that request's stream and nowhere else, because the spec
  forbids broadcasting. A client that drops the connection cancels the handler.
- **Streams are primed and kept alive.** The first SSE event carries an id and empty data, so
  the client learns the id scheme. Idle streams receive a comment every `keepAliveInterval`, so
  proxies do not close them. The client sends `Last-Event-ID` when it reopens a stream, but the
  server does not replay missed events yet.

A 2026-07-28 request needs no session. The server checks the standard headers against the body:

- `Mcp-Method`;
- `Mcp-Name`, for calls that name a target;
- `MCP-Protocol-Version`, against the version in `_meta`;
- `Mcp-Param-*`, for tool arguments annotated with `x-mcp-header`.

A mismatch gets `400` with error `-32020`, an unsupported version gets `400` with `-32022`, and an
unknown or removed method gets `404`. The reply is plain JSON, unless the handler sends
notifications first or takes longer than `keepAliveInterval` (30 seconds); then it is an SSE stream
that ends with the reply. A
`subscriptions/listen` stream stays open until the client closes it.

**Security.** A server bound to localhost or `0.0.0.0` rejects requests whose `Host` or `Origin`
is not local (`403`), which blocks DNS rebinding attacks. A deployed server adds authentication and CORS as
ordinary http4s middleware on `server.http(config).routes`; see
[Security](../guides/security.md).

## WebSocket

WebSocket uses one socket with text frames in both directions, and no sessions to manage. Each
connection gets its own dispatcher, so state belongs to the connection. Incoming frames are
handled under a supervisor scoped to the connection. A handler still running when the socket
closes is cancelled rather than leaked, and a handler waiting for a sampling answer does not
block the frame that carries it.

The server pings each client every 30 seconds (`WebSocketConfig.keepAliveInterval`). That keeps
proxies and the server itself from closing a quiet connection, for example during a slow tool
call, and disconnects clients that no longer answer. If you mount `WebSocketTransport.routes` in a
server of your own, its idle timeout must be longer than this interval.

Browsers let any web page open a WebSocket to any host. The server therefore checks the `Origin`
of an upgrade by the same rule as HTTP, and refuses a foreign one with `403`. List the origins of
your own pages in `WebSocketConfig.allowedOrigins`.

The WebSocket *client* transport is JVM-only, because it is built on the JDK's HTTP client.

## Timeouts and retries

Every client transport takes the same `Timeouts`: how long to wait for a response, and how long
connecting plus the handshake may take. The server has its own timeout for requests it sends to
the client. It is generous by default, because a person or a model may be answering.

An http4s `Client` that you pass in has limits of its own. Ember's defaults give up when a response
takes 45 seconds to start or is silent for 60. An mcp4s server sends a sign of life every 30 seconds,
but other servers may not: raise the limits with `withTimeout` and `withIdleConnectionTime` if their
tools are slow. `http(url)` without a `Client` follows `Timeouts`.

Retries are deliberately not built in. For HTTP, wrap the http4s `Client` you pass to the
transport in `Retry` middleware. For WebSocket and stdio, acquire the connection `Resource`
again.

## Stopping a server

Clients stay connected for as long as they run, so a server cannot wait for them to leave. When
`HttpTransport.serve` or `WebSocketTransport.serve` is released, it lets running requests finish,
then closes every connection. `shutdownTimeout` in `HttpConfig` and `WebSocketConfig` limits the
wait (30 seconds by default); a handler that is still running after that is cancelled.

If you mount `routes` in an Ember server of your own, Ember waits for idle connections too. Set
its `withShutdownTimeout` to the longest delay you accept.
