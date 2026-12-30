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

import cats.effect.{Async, Resource as CatsResource}
import cats.effect.std.{Queue, Supervisor}
import cats.syntax.all.*
import com.comcast.ip4s.{host, port, Host, Port}
import fs2.{Pipe, Stream}
import fs2.io.net.{Network, SocketOption}
import io.circe.*
import io.circe.parser.*
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.*
import org.http4s.dsl.Http4sDsl
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.server.{Router, Server as Http4sServer}
import org.http4s.server.websocket.WebSocketBuilder2
import org.http4s.websocket.WebSocketFrame
import org.typelevel.otel4s.trace.Tracer
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given
import mcp4s.server.*

import scala.concurrent.duration.*

/** WebSocket transport configuration */
final case class WebSocketConfig(
    host: Host = host"0.0.0.0",
    port: Port = port"3000",
    path: String = "ws",
    /** Maximum queue size for outgoing messages (bounded queue with backpressure) */
    maxQueueSize: Int = 1000,
    /** Request timeout for pending server-to-client operations (e.g. sampling) */
    requestTimeout: FiniteDuration = 5.minutes,
    stateless: StatelessConfig = StatelessConfig.default,
    /** Origins whose web pages may connect, besides localhost ones on a localhost binding. */
    allowedOrigins: Set[String] = Set.empty,
    /** How long [[WebSocketTransport.serve]] lets running requests finish when it stops. */
    shutdownTimeout: FiniteDuration = 30.seconds,
    /** How often clients are pinged, so that quiet connections are not closed as idle. A client
      * that no longer answers is disconnected.
      */
    keepAliveInterval: FiniteDuration = 30.seconds
)

object WebSocketConfig:
  val default: WebSocketConfig = WebSocketConfig()

/** WebSocket transport for MCP servers.
  *
  * Provides bidirectional JSON-RPC communication over a single WebSocket connection. This is an
  * alternative to HTTP/SSE transport, offering lower latency and simpler connection management for
  * scenarios where both client and server need to send messages asynchronously.
  *
  * Supports server-to-client sampling requests when the client advertises sampling capability.
  *
  * Endpoints:
  *   - GET /ws: WebSocket upgrade endpoint for bidirectional JSON-RPC. Browsers let any web page
  *     open a WebSocket to any host, so an upgrade with a foreign `Origin` is refused with 403, by
  *     the same rule as [[HttpTransport]].
  *   - GET /health: Health check endpoint
  */
object WebSocketTransport:

  /** Return the raw MCP WebSocket `HttpRoutes` without any middleware wrapping.
    *
    * Use this to embed MCP WebSocket routes in an existing http4s application and compose standard
    * http4s middleware (CORS, auth, etc.) yourself. On shutdown Ember waits for every open socket,
    * for its own `shutdownTimeout` (30 seconds by default); [[serve]] waits for running requests
    * only.
    *
    * @param server
    *   The MCP server to serve
    * @param wsb
    *   WebSocket builder from http4s
    * @param config
    *   WebSocket configuration
    */
  def routes[F[_]: Async](
      server: Server[F],
      wsb: WebSocketBuilder2[F],
      config: WebSocketConfig = WebSocketConfig.default
  )(using Tracer[F]): HttpRoutes[F] =
    routes(server, wsb, config, None)

  private def routes[F[_]: Async](
      server: Server[F],
      wsb: WebSocketBuilder2[F],
      config: WebSocketConfig,
      shutdown: Option[GracefulShutdown[F]]
  )(using Tracer[F]): HttpRoutes[F] =
    val dsl = new Http4sDsl[F] {}
    import dsl.*

    HttpRoutes.of[F] {
      case req @ GET -> Root / config.path
          if !LocalBinding.isValidOrigin(req, config.host, config.allowedOrigins) =>
        Forbidden("Invalid Origin header")

      case GET -> Root / config.path =>
        createWebSocket(server, wsb, summon[Tracer[F]], config, shutdown)

      case GET -> Root / "health" =>
        Ok(Json.obj("status" -> Json.fromString("ok")))
    }

  /** Start a WebSocket server for the given MCP server.
    *
    * When released it lets running requests finish for up to `config.shutdownTimeout`, and closes
    * all sockets.
    *
    * @param server
    *   The MCP server to serve
    * @param config
    *   WebSocket configuration
    */
  def serve[F[_]: Async: Network](
      server: Server[F],
      config: WebSocketConfig = WebSocketConfig.default
  )(using Tracer[F]): CatsResource[F, Http4sServer] =
    for
      shutdown   <- CatsResource.eval(GracefulShutdown[F])
      httpServer <- EmberServerBuilder
        .default[F]
        .withHost(config.host)
        .withPort(config.port)
        // Ember writes a frame's header and payload separately. Without this TCP holds the payload
        // back until the client acknowledges the header, which takes about 40 ms.
        .withAdditionalSocketOptions(List(SocketOption.noDelay(true)))
        .withHttpWebSocketApp(wsb =>
          Router("/" -> routes(server, wsb, config, Some(shutdown))).orNotFound
        )
        .withShutdownTimeout(GracefulShutdown.FlushTimeout)
        // Pongs count as traffic, so this only ends connections whose client is gone.
        .withIdleTimeout((config.keepAliveInterval * 2).max(1.minute))
        .build
      _ <- CatsResource.onFinalize(shutdown.awaitIdle(config.shutdownTimeout) *> shutdown.close)
    yield httpServer

  private def createWebSocket[F[_]: Async](
      server: Server[F],
      wsb: WebSocketBuilder2[F],
      tracer: Tracer[F],
      config: WebSocketConfig,
      shutdown: Option[GracefulShutdown[F]]
  ): F[Response[F]] =
    for
      // Outgoing frames (bounded, with backpressure). Every server-to-client message — responses,
      // notifications and server-initiated requests — is framed onto this one queue.
      outQueue <- Queue.bounded[F, WebSocketFrame](config.maxQueueSize)
      send = (message: JsonRpcMessage) =>
        outQueue.offer(WebSocketFrame.Text(message.asJson.noSpaces))
      response <-
        // Opened by the first read of an established socket: a request that never completes the
        // upgrade must not leave a session behind.
        // Incoming frames are handled under a connection-scoped Supervisor: dispatch runs in its
        // own fiber so the receive pipe stays free (a tool may await a sampling/elicitation round
        // trip whose answer is a later frame), and a handler still running when the socket closes
        // is cancelled rather than leaked.
        val connection = for
          session <- CatsResource.make(
            ServerSession
              .create[F](server, Outbound.uniform(send), config.requestTimeout, tracer)
          )(_.close)
          supervisor <- Supervisor[F]
          handler    <- StatelessHandler[F](server, config.stateless)(using Async[F], tracer)
          modern     <- CatsResource.make(ModernRouter[F](handler))(_.close)
        yield (session, supervisor, modern)
        val receive: Pipe[F, WebSocketFrame, Unit] = in =>
          Stream
            .resource(connection)
            .flatMap { (session, supervisor, modern) =>
              in.evalMap {
                case WebSocketFrame.Text(text, _) =>
                  tracer
                    .span("ws.message.receive")
                    .surround(handleText(session, modern, text, send, supervisor, shutdown))
                case WebSocketFrame.Ping(data) => outQueue.offer(WebSocketFrame.Pong(data))
                case _                         => Async[F].unit
              }
            }

        // The end of the server goes through the queue, behind the replies already in it.
        val closing = WebSocketFrame.Close(1001).liftTo[F].flatMap(outQueue.offer)
        // A full queue means that there is traffic already.
        val pings = Stream
          .awakeEvery[F](config.keepAliveInterval)
          .evalMap(_ => outQueue.tryOffer(WebSocketFrame.Ping()))
        val outgoing = Stream
          .fromQueueUnterminated(outQueue)
          .takeWhile {
            case WebSocketFrame.Close(_) => false
            case _                       => true
          }
          .concurrently(Stream.exec(shutdown.traverse_(_.closed *> closing)))
          .concurrently(pings)
        wsb.build(outgoing, receive)
    yield response

  private def handleText[F[_]: Async](
      session: ServerSession[F],
      modern: ModernRouter[F],
      text: String,
      send: JsonRpcMessage => F[Unit],
      supervisor: Supervisor[F],
      shutdown: Option[GracefulShutdown[F]]
  ): F[Unit] =
    decode[JsonRpcMessage](text) match
      case Right(message) =>
        val legacy = session.handle(message).flatMap(_.traverse_(send))
        val run    = modern.route(message, send).flatMap(_.fold(legacy)(Async[F].pure))
        // A subscription runs until the socket closes, so a shutdown cannot wait for it.
        val tracked = message match
          case JsonRpcRequest(_, McpMethod.SubscriptionsListen, _) => run
          case _ => shutdown.fold(run)(_.track.surround(run))
        supervisor.supervise(tracked).void
      case Left(err) =>
        send(JsonRpcErrorResponse(RequestId.NullId, JsonRpcError.parseError(err.getMessage)))
