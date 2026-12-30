# Security

mcp4s does not ship an authentication scheme. It exposes the MCP endpoint as ordinary http4s
routes, so you can use the standard http4s middleware. The transport itself implements the
protections the spec requires.

## What the transport does for you

- **DNS rebinding.** A server bound to localhost or `0.0.0.0` refuses requests whose `Host` or
  `Origin` is not local, with `403`. A web page in a browser on the same machine cannot be used to
  drive it. `HttpConfig.allowedOrigins` allows more origins.
- **Your own host name.** For the same reason, a server on `0.0.0.0` that is reached as
  `mcp.example.com` refuses every request until you name it:
  `HttpConfig(allowedHosts = Set("mcp.example.com"))`.
- **Web pages and WebSocket.** The WebSocket transport checks `Origin` by the same rule, because
  browsers let any page open a WebSocket to any host. `WebSocketConfig.allowedOrigins` allows more
  origins. It does not check `Host`.
- **Sessions.** Session ids are random UUIDs, and every request after `initialize` must carry
  one. Unknown ids get `404`. A session expires after `SessionConfig.timeout` without a
  request or an open stream, and the number of sessions is capped at `maxSessions`.
- **Large requests.** An HTTP request of more than `HttpConfig.maxRequestSize` bytes (4 MB by
  default) is refused with `413` before it fills the memory.
- **Protocol version.** A request with an unsupported `MCP-Protocol-Version` header is refused
  with `400`.

## Adding authentication and CORS

Take the plain routes and wrap them. This example adds a bearer-token check and a CORS policy:

```scala
import cats.data.{Kleisli, OptionT}
import org.http4s.{AuthScheme, AuthedRoutes, Credentials, Request}
import org.http4s.headers.Authorization
import org.http4s.server.{AuthMiddleware, Router}
import org.http4s.server.middleware.CORS
import org.http4s.ember.server.EmberServerBuilder
import mcp4s.server.transport.HttpConfig

def validToken(token: String): IO[Boolean] = ??? // JWT validation, a lookup, …

def bearerToken(req: Request[IO]): Option[String] =
  req.headers.get[Authorization].collect {
    case Authorization(Credentials.Token(AuthScheme.Bearer, token)) => token
  }

val authUser: Kleisli[OptionT[IO, *], Request[IO], String] = Kleisli { req =>
  OptionT(bearerToken(req) match
    case Some(token) => validToken(token).map(ok => Option.when(ok)(token))
    case None        => IO.pure(None))
}

val bearerAuth: AuthMiddleware[IO, String] = AuthMiddleware(authUser)

val cors = CORS.policy.withAllowOriginAll.withAllowCredentials(false)

server.http(HttpConfig()).routes.flatMap: mcpRoutes =>
  val authed = bearerAuth(AuthedRoutes(ctx => mcpRoutes.run(ctx.req)))
  val app    = Router("/" -> cors(authed)).orNotFound
  EmberServerBuilder.default[IO].withHttpApp(app).build
```

On the client, `HttpTransportConfig(auth = Some(McpAuth.Bearer("…")))` sends the matching
header, and `McpAuth.TokenProvider(io)` fetches a fresh token before each request. The same
`McpAuth` setting also authenticates WebSocket upgrade requests.

Rate limiting, request logging and metrics are further http4s middleware, applied the same way.
