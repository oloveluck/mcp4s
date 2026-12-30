# Troubleshooting

Look up what you see. Each entry says what it means and what to change.

## The server answers `403`

The error message names the header that was refused.

- **`Host '…' is not in HttpConfig.allowedHosts`.** A server bound to localhost or `0.0.0.0`
  answers only to `localhost` until you name its other host names. This is common in containers:

```scala
import mcp4s.server.transport.HttpConfig

val config = HttpConfig(allowedHosts = Set("mcp.example.com"))
```

- **The `Origin` header is not allowed.** A web page from another host is calling the server. If
  the page is yours, add its origin, such as `https://app.example.com`, to
  `HttpConfig.allowedOrigins` or `WebSocketConfig.allowedOrigins`.

[Security](security.md) explains why these checks exist.

## The server answers `400` or `404`

- **`Missing Mcp-Session-Id header`** (`400`). On the session-based revisions, a client must send
  `initialize` first and repeat the session id it gets back. If you are testing with `curl`, do
  that by hand.
- **`404` for a session that used to work.** The session ended: it expired, or the server
  restarted. Sessions live in memory, so behind a load balancer each client must also keep
  reaching the same instance. The mcp4s client starts a new session by itself; other clients may
  have to connect again. The stateless 2026-07-28 revision has no sessions.
- **`Unsupported MCP-Protocol-Version`** (`400`). The client asked for a revision that mcp4s does
  not speak. [Version support](../project/version-support.md) lists those it does.

## The server answers `413`

The request is larger than `HttpConfig.maxRequestSize`, 4 MB by default. Raise it if your tools take
large files as arguments, and count on Base64 making them a third larger.

## The server answers `503`

The server has as many sessions as `SessionConfig.maxSessions` allows, 1,000 by default. A session
that is not ended by its client counts until it has been idle for `SessionConfig.timeout`, 30
minutes by default. Raise the first or lower the second.

## A stdio server does not connect

- **Something else is written to stdout.** Stdout carries the protocol, so one `println` breaks
  it. Send logs to stderr.
- **The host cannot start it.** Run the exact command from the host's configuration in a terminal.
  The server should start and wait without printing anything.

## A client call fails or hangs

- **`Request timed out after …`.** The server did not answer within `Timeouts.request`, 5 minutes
  by default. The client also tells the server to stop working on the call.
- **`The server closed the connection before it answered`.** The server or a proxy ended the HTTP
  response early, for example because it crashed. The call may have run, so repeat it only if that
  is safe.
- **`Connection closed`.** The connection is gone, and later calls on it fail at once. Acquire the
  connection `Resource` again.
- **A call made inside a progress callback never returns.** Progress callbacks run before anything
  else the server sends is read, so they must not wait for the connection. Notification handlers
  may.

## Messages do not reach the client

- **No log messages.** On 2026-07-28 the server sends logs only once the client asks for a level:
  call `conn.setLogLevel`.
- **No list changes or resource updates.** On 2026-07-28 open `conn.listen(filter)`. On older
  revisions they need a session, so not `enableSessions = false`.
- **Sampling or elicitation is not supported.** The client did not offer it. Give the client a
  handler with `withSampling` or `withElicitation`.
