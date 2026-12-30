/*
 * Copyright 2025 MCP4S Contributors
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package mcp4s.server.transport

import cats.data.EitherT
import cats.effect.{Async, Deferred, Ref, Resource as CatsResource}
import cats.effect.std.Queue
import cats.effect.syntax.spawn.*
import cats.syntax.all.*
import fs2.{Pull, Stream}
import fs2.io.net.Network
import com.comcast.ip4s.{host, port, Host, Port}
import io.circe.*
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.*
import org.http4s.dsl.Http4sDsl
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.headers.{`Content-Type`, Allow}
import org.http4s.server.{Router, Server as Http4sServer}
import org.typelevel.ci.CIString
import org.typelevel.otel4s.Attribute
import org.typelevel.otel4s.context.propagation.TextMapGetter
import org.typelevel.otel4s.trace.{Span, Tracer}
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given
import mcp4s.server.*

import scala.concurrent.duration.*
import scala.util.control.NoStackTrace

/** Streamable HTTP transport configuration.
  *
  * @param enableSessions
  *   issue an `Mcp-Session-Id` per client and keep per-client protocol state. When false the
  *   transport is stateless: one dispatcher serves every client and no session header is used. What
  *   needs a session of the client's own is then not offered: resource subscriptions, change
  *   notifications, the GET stream, `tasks/list`, and an effect of `logging/setLevel`.
  * @param allowedOrigins
  *   `Origin` values accepted in addition to the localhost origins that are always accepted on a
  *   localhost binding. Requests with any other `Origin` are refused with 403.
  * @param allowedHosts
  *   host names the server answers to in addition to localhost, such as `mcp.example.com`. Needed
  *   when it is bound to `0.0.0.0` (the default) and reached by another name, as in a container:
  *   other `Host` headers are refused with 403. `*` accepts any; use it only where a proxy or
  *   authentication keeps web pages out.
  * @param keepAliveInterval
  *   how often an SSE comment is written to idle streams so that clients and proxies keep them
  *   open. A 2026-07-28 request that takes longer than this is answered with such a stream.
  * @param maxRequestSize
  *   the most bytes a request's body may have. Larger ones are refused with 413 before they fill
  *   the memory. Raise it for tools that take large files inline.
  */
final case class HttpConfig(
    host: Host = host"0.0.0.0",
    port: Port = port"3000",
    path: String = "mcp",
    enableSessions: Boolean = true,
    /** Session configuration for timeout, queue sizes, etc. */
    sessionConfig: SessionConfig = SessionConfig.default,
    allowedOrigins: Set[String] = Set.empty,
    keepAliveInterval: FiniteDuration = 30.seconds,
    /** How requests of the stateless revision (2026-07-28) are served. */
    stateless: StatelessConfig = StatelessConfig.default,
    /** How long [[HttpTransport.serve]] lets running requests finish when it stops. */
    shutdownTimeout: FiniteDuration = 30.seconds,
    allowedHosts: Set[String] = Set.empty,
    maxRequestSize: Long = 4L * 1024 * 1024
)

object HttpConfig:
  val default: HttpConfig = HttpConfig()

/** Streamable HTTP transport for MCP servers, serving both protocol eras on one endpoint.
  *
  * Requests of the stateless revision (2026-07-28: they carry `io.modelcontextprotocol/...` request
  * metadata, or use a method only it defines) are served without a session by a
  * [[mcp4s.server.StatelessHandler]], after validating the `MCP-Protocol-Version`, `Mcp-Method`,
  * `Mcp-Name` and `Mcp-Param-*` headers against the body. Each is answered with a single JSON
  * object, or with an SSE stream when it emits progress or log notifications first;
  * `subscriptions/listen` is answered with a long-lived SSE stream. Malformed metadata and the
  * revision's own errors are `400`, unknown methods `404`.
  *
  * Everything else follows the handshake-based revisions (2025-11-25 and earlier):
  *
  *   - `POST /{path}`: one JSON-RPC message per request. Requests are answered with an SSE stream
  *     when the client accepts `text/event-stream` (carrying related notifications and
  *     server-initiated requests before the response) and with a single JSON object otherwise.
  *     Notifications and responses are acknowledged with `202 Accepted`.
  *   - `GET /{path}`: opens the session's standalone SSE stream for server-to-client messages
  *     unrelated to any request (subscribed resource updates, task-related messages after their
  *     request completed). One per session; a second concurrent GET is refused with 409.
  *   - `DELETE /{path}`: terminates the session.
  *   - `GET /health`: health check.
  *
  * Requests with an unknown `Mcp-Session-Id` get 404 (clients then re-initialize); requests other
  * than `initialize` without a session id get 400. An unsupported `MCP-Protocol-Version` header is
  * refused with 400, and `Origin`/`Host` headers are validated against the binding to defeat DNS
  * rebinding (403).
  */
object HttpTransport:

  /** TextMapGetter for extracting trace context from HTTP headers */
  private given TextMapGetter[Headers] with
    def get(carrier: Headers, key: String): Option[String] =
      carrier.get(CIString(key)).map(_.head.value)
    def keys(carrier: Headers): Iterable[String] =
      carrier.headers.map(_.name.toString)

  private val SessionHeaderName         = CIString("Mcp-Session-Id")
  private val ProtocolVersionHeaderName = CIString("MCP-Protocol-Version")

  private object RequestTooLarge extends NoStackTrace

  /** JSON-RPC error code for invalid session */
  private val InvalidSessionErrorCode = -32000

  private val SseMediaType = MediaType.`text/event-stream`

  /** Check if request accepts SSE responses */
  private def acceptsSSE[F[_]](req: Request[F]): Boolean =
    req.headers.get(CIString("Accept")).exists { nel =>
      nel.toList.exists(_.value.contains("text/event-stream"))
    }

  /** Return the raw MCP `HttpRoutes` without CORS or auth wrapping.
    *
    * Use this to embed MCP routes in an existing http4s application and compose standard http4s
    * middleware (CORS, auth, etc.) yourself. On shutdown Ember waits for every connected client,
    * for its own `shutdownTimeout` (30 seconds by default); [[serve]] waits for running requests
    * only.
    *
    * @param server
    *   The MCP server to serve
    * @param config
    *   HTTP configuration
    */
  def routes[F[_]: Async](
      server: Server[F],
      config: HttpConfig = HttpConfig.default
  )(using Tracer[F]): CatsResource[F, HttpRoutes[F]] =
    routes(server, config, Async[F].never)

  /** The routes, whose long-lived SSE streams end when `closed` completes. */
  private def routes[F[_]: Async](
      server: Server[F],
      config: HttpConfig,
      closed: F[Unit]
  )(using Tracer[F]): CatsResource[F, HttpRoutes[F]] =
    val sessions: CatsResource[F, Sessions[F]] =
      if config.enableSessions then
        SessionManager.withCleanup[F](server, config.sessionConfig).map(Sessions.stateful(_))
      else
        CatsResource
          .make(
            HttpSession.create[F](
              server,
              config.sessionConfig,
              Dispatcher.Config(allowReinitialize = true)
            )
          )(_.shutdown)
          .map(Sessions.stateless(_))
    for
      s         <- sessions
      stateless <- StatelessHandler[F](server, config.stateless)
      requests  <- CatsResource.eval(Ref.of[F, Long](0L))
    yield new Routes[F](s, stateless, server, config, requests, closed, summon[Tracer[F]]).routes

  /** Start an HTTP server for the given MCP server.
    *
    * When released it ends long-lived SSE streams, lets running requests finish for up to
    * `config.shutdownTimeout`, and closes all connections.
    *
    * @param server
    *   The MCP server to serve
    * @param config
    *   HTTP configuration
    */
  def serve[F[_]: Async: Network](
      server: Server[F],
      config: HttpConfig = HttpConfig.default
  )(using Tracer[F]): CatsResource[F, Http4sServer] =
    for
      shutdown   <- CatsResource.eval(GracefulShutdown[F])
      mcpRoutes  <- routes(server, config, shutdown.closed)
      httpServer <- EmberServerBuilder
        .default[F]
        .withHost(config.host)
        .withPort(config.port)
        .withHttpApp(shutdown.trackRequests(Router("/" -> mcpRoutes).orNotFound))
        .withShutdownTimeout(GracefulShutdown.FlushTimeout)
        .withIdleTimeout(10.minutes) // SSE streams need long idle timeout
        .build
      _ <- CatsResource.onFinalize(shutdown.close *> shutdown.awaitIdle(config.shutdownTimeout))
    yield httpServer

  /** How requests map onto sessions: per-client sessions keyed by `Mcp-Session-Id`, or one shared
    * session for a stateless deployment.
    */
  private trait Sessions[F[_]]:
    def stateful: Boolean
    def create: F[HttpSession[F]]
    def get(id: SessionId): F[Option[HttpSession[F]]]
    def remove(id: SessionId): F[Unit]

  private object Sessions:
    def stateful[F[_]](manager: SessionManager[F]): Sessions[F] =
      new Sessions[F]:
        val stateful: Boolean                             = true
        def create: F[HttpSession[F]]                     = manager.create
        def get(id: SessionId): F[Option[HttpSession[F]]] = manager.get(id)
        def remove(id: SessionId): F[Unit]                = manager.remove(id)

    def stateless[F[_]: Async](single: HttpSession[F]): Sessions[F] =
      new Sessions[F]:
        val stateful: Boolean                             = false
        def create: F[HttpSession[F]]                     = Async[F].pure(single)
        def get(id: SessionId): F[Option[HttpSession[F]]] = Async[F].pure(Some(single))
        def remove(id: SessionId): F[Unit]                = Async[F].unit

  private class Routes[F[_]](
      sessions: Sessions[F],
      stateless: StatelessHandler[F],
      server: Server[F],
      config: HttpConfig,
      requestCounter: Ref[F, Long],
      closed: F[Unit],
      tracer: Tracer[F]
  )(using F: Async[F]):
    private val dsl = new Http4sDsl[F] {}
    import dsl.*

    private val path = config.path

    def routes: HttpRoutes[F] =
      HttpRoutes.of[F] {
        case req @ POST -> Root / `path` =>
          guarded(req, "POST")(span => handlePost(req, span))

        case req @ GET -> Root / `path` =>
          guarded(req, "GET")(_ => handleGet(req))

        case req @ DELETE -> Root / `path` =>
          guarded(req, "DELETE")(_ => handleDelete(req))

        case GET -> Root / "health" =>
          Ok(Json.obj("status" -> Json.fromString("ok")))
      }

    /** Shared per-request checks: DNS rebinding (Host/Origin), the protocol version header, and a
      * traced span joined to any incoming trace context.
      */
    private def guarded(req: Request[F], method: String)(
        handle: Span[F] => F[Response[F]]
    ): F[Response[F]] =
      def refused(reason: String): F[Response[F]] =
        Forbidden(
          errorBody(
            RequestId.NullId,
            JsonRpcError.invalidRequest(s"DNS rebinding protection: $reason")
          )
        )
      val refusedHost = LocalBinding.refusedHost(req, config.host, config.allowedHosts)
      if refusedHost.isDefined then
        refused(s"Host '${refusedHost.mkString}' is not in HttpConfig.allowedHosts")
      else if !LocalBinding.isValidOrigin(req, config.host, config.allowedOrigins) then
        refused("the Origin header is not in HttpConfig.allowedOrigins")
      else
        req.headers.get(ProtocolVersionHeaderName).map(_.head.value.trim) match
          // A POST is checked once its era is known: a modern request answers an unsupported
          // version with UnsupportedProtocolVersionError carrying its id.
          case Some(version) if method != "POST" && !McpVersion.isSupported(version) =>
            BadRequest(
              JsonRpcErrorResponse(
                RequestId.NullId,
                JsonRpcError.invalidRequest(
                  s"Unsupported MCP-Protocol-Version: $version (supported: " +
                    s"${McpVersion.Supported.mkString(", ")})"
                )
              ).asJson
            )
          case _ =>
            tracer.joinOrRoot(req.headers) {
              tracer
                .span(
                  "http.server.request",
                  Attribute("http.method", method),
                  Attribute("http.route", s"/$path")
                )
                .use(handle)
            }

    // === POST ===

    private def handlePost(req: Request[F], span: Span[F]): F[Response[F]] =
      limited(req).as[Json].attempt.flatMap {
        case Left(RequestTooLarge) =>
          PayloadTooLarge(
            errorBody(
              RequestId.NullId,
              JsonRpcError.invalidRequest(
                s"Request larger than HttpConfig.maxRequestSize (${config.maxRequestSize} bytes)"
              )
            )
          )
        case Left(err) =>
          BadRequest(errorBody(RequestId.NullId, JsonRpcError.parseError(err.getMessage)))
        case Right(json) =>
          json.as[JsonRpcMessage] match
            case Left(err) =>
              BadRequest(errorBody(RequestId.NullId, JsonRpcError.invalidRequest(err.getMessage)))
            case Right(request: JsonRpcRequest) if isModern(req, request) =>
              handleModern(req, request, span)
            case Right(message) =>
              unsupportedVersion(req) match
                case Some(response) => response
                case None           =>
                  resolveSession(req, message).flatMap {
                    case Left(response) => response.pure[F]
                    case Right(session) =>
                      dispatch(req, session, message, span).map(withSessionHeader(session))
                  }
      }

    /** `req`, whose body fails with [[RequestTooLarge]] instead of exceeding the limit.
      *
      * Many clients read the answer only once they have sent everything, and would see a broken
      * connection instead. So some of what is over the limit is still read, but not kept.
      */
    private def limited(req: Request[F]): Request[F] =
      val tooLarge = Stream.raiseError[F](RequestTooLarge)
      val max      = config.maxRequestSize
      val discard  = max * 10
      if req.contentLength.exists(_ > max + discard) then req.withBodyStream(tooLarge)
      else
        // A chunked body does not say how large it is.
        def go(body: Stream[F, Byte], left: Long): Pull[F, Byte, Unit] =
          body.pull.uncons.flatMap {
            case Some((chunk, rest)) =>
              if chunk.size > left then (rest.take(discard).drain ++ tooLarge).pull.echo
              else Pull.output(chunk) >> go(rest, left - chunk.size)
            case None => Pull.done
          }
        req.withBodyStream(go(req.body, max).stream)

    /** Find (or, for `initialize`, create) the session a POST belongs to. */
    private def resolveSession(
        req: Request[F],
        message: JsonRpcMessage
    ): F[Either[Response[F], HttpSession[F]]] =
      val isInitialize = message match
        case r: JsonRpcRequest => r.method == McpMethod.Initialize
        case _                 => false
      if !sessions.stateful then sessions.create.map(Right(_))
      else
        (sessionId(req), isInitialize) match
          case (None, true)  => createSession(message)
          case (Some(id), _) => lookupSession(id)
          case (None, false) =>
            BadRequest(
              errorBody(requestIdOf(message), invalidSession("Missing Mcp-Session-Id header"))
            ).map(Left(_))

    /** The server may have as many sessions as it allows; one of them has to end first. */
    private def createSession(message: JsonRpcMessage): F[Either[Response[F], HttpSession[F]]] =
      sessions.create.map(_.asRight[Response[F]]).recoverWith { case err: McpError =>
        ServiceUnavailable(errorBody(requestIdOf(message), McpError.toJsonRpcError(err)))
          .map(Left(_))
      }

    private def dispatch(
        req: Request[F],
        session: HttpSession[F],
        message: JsonRpcMessage,
        span: Span[F]
    ): F[Response[F]] =
      message match
        case request: JsonRpcRequest if acceptsSSE(req) =>
          span.addAttribute(Attribute("http.status_code", 200L)) *>
            uniquelyIdentified(request).flatMap(streamingResponse(session, request, _))
        case request: JsonRpcRequest =>
          uniquelyIdentified(request).flatMap(session.handle).flatMap {
            case Some(reply) =>
              val response = withId(reply, request.id)
              span.addAttribute(Attribute("http.status_code", 200L)) *>
                Ok(response.asJson, `Content-Type`(MediaType.application.json))
            case None =>
              span.addAttribute(Attribute("http.status_code", 202L)) *> Accepted()
          }
        case n: JsonRpcNotification if !sessions.stateful && n.method == McpMethod.Cancelled =>
          // Nothing says which client's request this id belongs to. Disconnecting still cancels.
          span.addAttribute(Attribute("http.status_code", 202L)) *> Accepted()
        case other =>
          // Notifications and client responses carry no reply: 202 Accepted, no body.
          session.handle(other) *>
            span.addAttribute(Attribute("http.status_code", 202L)) *> Accepted()

    /** Clients number their requests independently, so in a session they all share, two requests
      * may carry the same id at once. There each request runs under an id of its own; the client's
      * id goes back on the reply, and stays the progress token when the client named none.
      */
    private def uniquelyIdentified(request: JsonRpcRequest): F[JsonRpcRequest] =
      if sessions.stateful then F.pure(request)
      else
        requestCounter.updateAndGet(_ + 1).map { n =>
          val token  = Json.obj("_meta" -> Json.obj("progressToken" -> request.id.asJson))
          val params =
            if request.method == McpMethod.ToolsCall then
              request.params.map(token.deepMerge(_)).orElse(Some(token))
            else request.params
          request.copy(id = RequestId.StringId(s"shared-$n"), params = params)
        }

    private def withId(reply: JsonRpcMessage, id: RequestId): JsonRpcMessage =
      reply match
        case r: JsonRpcResponse      => r.copy(id = id)
        case e: JsonRpcErrorResponse => e.copy(id = id)
        case other                   => other

    /** Answer a request with an SSE stream: a priming event, then every message the handler emits
      * for this request, then the response, after which the stream ends. Dispatch runs in a fiber
      * tied to the stream, so a client that disconnects cancels the handler.
      */
    private def streamingResponse(
        session: HttpSession[F],
        request: JsonRpcRequest,
        identified: JsonRpcRequest
    ): F[Response[F]] =
      val body: Stream[F, ServerSentEvent] =
        Stream.resource(session.requestStream(identified.id)).flatMap { stream =>
          val run =
            session
              .handle(identified)
              .attempt
              .flatMap {
                case Right(Some(response)) => stream.send(withId(response, request.id))
                case Right(None)           => F.unit
                case Left(err)             =>
                  stream.send(
                    JsonRpcErrorResponse(request.id, McpError.answerFor(err))
                  )
              } *> stream.close
          Stream.bracket(run.start)(_.cancel) >> events(stream)
        }
      Ok(body, `Content-Type`(SseMediaType))

    // === Stateless revision (2026-07-28) ===

    private def headerValue(req: Request[F], name: String): Option[String] =
      req.headers.get(CIString(name)).map(_.head.value.trim)

    private def isModern(req: Request[F], request: JsonRpcRequest): Boolean =
      StatelessHandler.isModern(request) ||
        headerValue(req, McpHeaders.ProtocolVersion).exists(McpVersion.isModern)

    private def unsupportedVersion(req: Request[F]): Option[F[Response[F]]] =
      headerValue(req, McpHeaders.ProtocolVersion).filterNot(McpVersion.isSupported).map { v =>
        BadRequest(
          errorBody(
            RequestId.NullId,
            JsonRpcError.invalidRequest(
              s"Unsupported MCP-Protocol-Version: $v (supported: ${McpVersion.Supported.mkString(", ")})"
            )
          )
        )
      }

    private def handleModern(
        req: Request[F],
        request: JsonRpcRequest,
        span: Span[F]
    ): F[Response[F]] =
      validateHeaders(req, request).flatMap {
        case Some(mismatch) =>
          respond(
            JsonRpcErrorResponse(request.id, McpError.toJsonRpcError(mismatch)),
            StatelessHandler.HttpStatus.BadRequest,
            span
          )
        case None => runModern(req, request, span)
      }

    /** Run a modern request. Its response is a single JSON object unless the handler emits a
      * notification (progress, log) or takes longer than `keepAliveInterval` before finishing: then
      * it becomes an SSE stream carrying the notifications and the response, because clients and
      * proxies give up on a response that does not start. The handler runs in a fiber that a client
      * disconnect cancels.
      */
    private def runModern(req: Request[F], request: JsonRpcRequest, span: Span[F]): F[Response[F]] =
      val sse = acceptsSSE(req)
      for
        queue     <- Queue.unbounded[F, Option[JsonRpcMessage]]
        streaming <- Deferred[F, Unit]
        outcome   <- Deferred[F, StatelessHandler.Outcome[F]]
        emit = (m: JsonRpcMessage) =>
          if sse then streaming.complete(()) *> queue.offer(Some(m)) else F.unit
        handler = stateless
          .handle(request, emit)
          .flatTap(outcome.complete)
          .flatMap {
            case StatelessHandler.Outcome.Reply(msg, _) =>
              queue.offer(Some(msg)) *> queue.offer(None)
            case StatelessHandler.Outcome.Listen(_, _) => F.unit
          }
        // A listen stream starts at once, so only its own outcome may start it.
        begun =
          if sse && request.method != McpMethod.SubscriptionsListen then
            F.race(streaming.get, F.sleep(config.keepAliveInterval) *> streaming.complete(())).void
          else streaming.get
        // Until there is a response whose end can stop the handler, cancelling the request does.
        (fiber, raced) <- F.uncancelable { poll =>
          handler.start.flatMap { fiber =>
            F.onCancel(poll(F.race(begun, outcome.get)), fiber.cancel).tupleLeft(fiber)
          }
        }
        // Both can finish together: once any notification is queued, the reply must follow it on
        // the stream rather than replace it with a bare JSON body.
        started <- streaming.tryGet
        first = raced match
          case Right(StatelessHandler.Outcome.Reply(_, _)) if started.isDefined => Left(())
          case other                                                            => other
        response <- first match
          case Right(StatelessHandler.Outcome.Reply(msg, status)) => respond(msg, status, span)
          case Right(StatelessHandler.Outcome.Listen(_, notifications)) =>
            span.addAttribute(Attribute("http.status_code", 200L)) *>
              Ok(
                untilClosed(sseOf(notifications)).onFinalize(fiber.cancel),
                `Content-Type`(SseMediaType),
                Header.Raw(CIString("X-Accel-Buffering"), "no")
              )
          case Left(_) =>
            span.addAttribute(Attribute("http.status_code", 200L)) *>
              Ok(
                (Stream.emit(keepAliveComment) ++ sseOf(Stream.fromQueueNoneTerminated(queue)))
                  .onFinalize(fiber.cancel),
                `Content-Type`(SseMediaType),
                Header.Raw(CIString("X-Accel-Buffering"), "no")
              )
      yield response

    private def respond(
        message: JsonRpcMessage,
        status: StatelessHandler.HttpStatus,
        span: Span[F]
    ): F[Response[F]] =
      val body = message.asJson
      status match
        case StatelessHandler.HttpStatus.Ok =>
          span.addAttribute(Attribute("http.status_code", 200L)) *>
            Ok(body, `Content-Type`(MediaType.application.json))
        case StatelessHandler.HttpStatus.BadRequest =>
          span.addAttribute(Attribute("http.status_code", 400L)) *> BadRequest(body)
        case StatelessHandler.HttpStatus.NotFound =>
          span.addAttribute(Attribute("http.status_code", 404L)) *> NotFound(body)

    /** A stream that lasts as long as the client wants it to must not outlast the server. */
    private def untilClosed[A](stream: Stream[F, A]): Stream[F, A] =
      stream.interruptWhen(closed.attempt)

    private val keepAliveComment: ServerSentEvent = ServerSentEvent(comment = Some("keep-alive"))

    private val keepAlive: Stream[F, ServerSentEvent] =
      Stream.awakeEvery[F](config.keepAliveInterval).as(keepAliveComment)

    private def sseOf(messages: Stream[F, JsonRpcMessage]): Stream[F, ServerSentEvent] =
      messages
        .map(m => ServerSentEvent(data = Some(m.asJson.noSpaces), eventType = Some("message")))
        .mergeHaltL(keepAlive)

    /** Check the request metadata headers against the body (SEP-2243). */
    private def validateHeaders(req: Request[F], request: JsonRpcRequest): F[Option[McpError]] =
      def mismatch(detail: String): Option[McpError] = Some(McpError.HeaderMismatch(detail))
      val version                                    = headerValue(req, McpHeaders.ProtocolVersion)
      val metaVersion = RequestMeta.parse(request.params).toOption.map(_.protocolVersion)
      val basic: Option[McpError] =
        version match
          case None => mismatch(s"missing ${McpHeaders.ProtocolVersion} header")
          case Some(v) if metaVersion.exists(_ != v) =>
            mismatch(
              s"${McpHeaders.ProtocolVersion} header '$v' does not match _meta protocol version '${metaVersion.get}'"
            )
          case _ =>
            headerValue(req, McpHeaders.Method) match
              case None => mismatch(s"missing ${McpHeaders.Method} header")
              case Some(m) if m != request.method =>
                mismatch(
                  s"${McpHeaders.Method} header '$m' does not match body method '${request.method}'"
                )
              case _ => checkName(req, request)
      basic match
        case Some(err)                                     => F.pure(Some(err))
        case None if request.method == McpMethod.ToolsCall => checkParams(req, request)
        case None                                          => F.pure(None)

    private def checkName(req: Request[F], request: JsonRpcRequest): Option[McpError] =
      if !McpHeaders.NamedMethods(request.method) then None
      else
        val body = McpHeaders.nameOf(request.method, request.params)
        (headerValue(req, McpHeaders.Name), body) match
          case (None, Some(_)) =>
            Some(McpError.HeaderMismatch(s"missing ${McpHeaders.Name} header"))
          case (Some(raw), _) =>
            McpHeaders.decodeValue(raw) match
              case Left(err)                           => Some(McpError.HeaderMismatch(err))
              case Right(name) if !body.contains(name) =>
                Some(
                  McpError.HeaderMismatch(
                    s"${McpHeaders.Name} header '$name' does not match body value '${body.getOrElse("")}'"
                  )
                )
              case _ => None
          case (None, None) => None

    /** `Mcp-Param-*` headers of a tool whose schema designates arguments with `x-mcp-header`. */
    private def checkParams(req: Request[F], request: JsonRpcRequest): F[Option[McpError]] =
      val c    = request.params.getOrElse(Json.obj()).hcursor
      val name = c.get[String]("name").toOption
      val args = c.downField("arguments").focus.getOrElse(Json.obj())
      server.listTools.map { tools =>
        val params = tools
          .find(t => name.contains(t.name))
          .flatMap(t => McpHeaders.params(t.inputSchema).toOption)
          .getOrElse(Nil)
        params.iterator
          .flatMap { p =>
            val argument = p.path
              .foldLeft(Option(args))((j, k) => j.flatMap(_.hcursor.downField(k).focus))
              .filterNot(_.isNull)
            (headerValue(req, p.headerName), argument) match
              case (None, Some(_)) =>
                Some(McpError.HeaderMismatch(s"missing ${p.headerName} header"))
              case (Some(raw), arg) =>
                McpHeaders.decodeValue(raw) match
                  case Left(err) => Some(McpError.HeaderMismatch(s"${p.headerName}: $err"))
                  case Right(v) if arg.exists(a => !p.matches(v, a)) =>
                    Some(
                      McpError.HeaderMismatch(s"${p.headerName} header does not match the argument")
                    )
                  case _ => None
              case (None, None) => None
          }
          .nextOption()
      }

    // === GET (standalone stream) ===

    private def handleGet(req: Request[F]): F[Response[F]] =
      // The one stream of a shared session would carry every client's messages to whoever opened it.
      if !sessions.stateful then MethodNotAllowed(Allow(Method.POST))
      else if !acceptsSSE(req) then
        NotAcceptable(
          errorBody(
            RequestId.NullId,
            JsonRpcError.invalidRequest("GET requires Accept: text/event-stream")
          )
        )
      else
        withSession(req) { session =>
          // Resumption via Last-Event-ID is not supported: the stream always starts fresh.
          session.standaloneStream.allocated.flatMap {
            case (None, release) =>
              release *> Conflict(
                errorBody(
                  RequestId.NullId,
                  JsonRpcError.invalidRequest("Only one standalone SSE stream per session")
                )
              )
            case (Some(stream), release) =>
              val body = Stream.bracket(F.unit)(_ => release) >> untilClosed(events(stream))
              Ok(body, `Content-Type`(SseMediaType)).map(withSessionHeader(session))
          }
        }

    // === DELETE (session termination) ===

    private def handleDelete(req: Request[F]): F[Response[F]] =
      if !sessions.stateful then MethodNotAllowed(Allow(Method.POST))
      else withSession(req)(session => sessions.remove(session.id) *> Ok())

    // === Helpers ===

    /** Render one stream as SSE: a priming event (empty data, carrying the stream's first event id
      * so clients can learn the id scheme), then one `message` event per JSON-RPC message, with
      * periodic keep-alive comments while idle.
      */
    private def events(stream: HttpSession.Stream[F]): Stream[F, ServerSentEvent] =
      val eventId  = (n: Long) => ServerSentEvent.EventId(s"${stream.id}-$n")
      val priming  = ServerSentEvent(data = Some(""), id = Some(eventId(0)))
      val messages = stream.messages.zipWithIndex
        .map { (msg, i) =>
          ServerSentEvent(
            data = Some(msg.asJson.noSpaces),
            eventType = Some("message"),
            id = Some(eventId(i + 1))
          )
        }
      Stream.emit(priming) ++ messages.mergeHaltL(keepAlive)

    private def sessionId(req: Request[F]): Option[SessionId] =
      req.headers.get(SessionHeaderName).map(h => SessionId(h.head.value))

    private def lookupSession(id: SessionId): F[Either[Response[F], HttpSession[F]]] =
      sessions.get(id).flatMap {
        case Some(session) => session.asRight[Response[F]].pure[F]
        case None          =>
          NotFound(errorBody(RequestId.NullId, invalidSession("Session not found")))
            .map(Left(_))
      }

    /** Run `f` with the request's session; in stateless mode that is the shared session. */
    private def withSession(req: Request[F])(f: HttpSession[F] => F[Response[F]]): F[Response[F]] =
      EitherT(
        if !sessions.stateful then sessions.create.map(_.asRight[Response[F]])
        else
          sessionId(req) match
            case Some(id) => lookupSession(id)
            case None     =>
              BadRequest(
                errorBody(RequestId.NullId, invalidSession("Missing Mcp-Session-Id header"))
              )
                .map(Left(_))
      ).semiflatMap(f).merge

    private def withSessionHeader(session: HttpSession[F])(response: Response[F]): Response[F] =
      if sessions.stateful then response.putHeaders(Header.Raw(SessionHeaderName, session.id.value))
      else response

    private def requestIdOf(message: JsonRpcMessage): RequestId =
      message match
        case r: JsonRpcRequest => r.id
        case _                 => RequestId.NullId

    private def invalidSession(detail: String): JsonRpcError =
      JsonRpcError(InvalidSessionErrorCode, detail, None)

    private def errorBody(id: RequestId, error: JsonRpcError): Json =
      JsonRpcErrorResponse(id, error).asJson
