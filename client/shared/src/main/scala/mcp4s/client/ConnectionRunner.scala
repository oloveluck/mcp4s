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

package mcp4s.client

import cats.effect.{Async, Deferred, Fiber, Poll, Ref, Resource}
import cats.effect.std.{Queue, Supervisor}
import cats.effect.syntax.all.*
import cats.syntax.all.*
import fs2.Stream
import io.circe.Json
import io.circe.syntax.*
import org.typelevel.otel4s.trace.Tracer
import mcp4s.RequestCorrelator
import mcp4s.client.transport.ClientTransport
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given
import mcp4s.transport.{McpChannel, Timeouts}

import scala.concurrent.duration.FiniteDuration
import scala.util.control.NoStackTrace

/** The single shared engine behind every client transport.
  *
  * Given an open [[McpChannel]], this:
  *   - routes responses to the [[RequestCorrelator]] (with a uniform request timeout),
  *   - dispatches server-initiated requests (sampling, elicitation, roots list, ping) to the
  *     [[ClientDispatcher]] and sends the answers back — on every transport, not just WebSocket,
  *   - routes progress notifications to per-request progress handlers, notifications tagged with a
  *     subscription id to that `subscriptions/listen` stream, and every notification to the
  *     client's [[McpClient.onNotification]],
  *   - opens the connection in the era the [[ProtocolPreference]] asks for: `server/discover` for
  *     the stateless protocol (2026-07-28), or the `initialize` handshake. A server that ends the
  *     connection over the unknown `server/discover` is connected to again, with the handshake, and
  *   - fails all in-flight and later requests once the connection closes.
  *
  * The client's handlers never hold up or end the receive loop: server-initiated requests run
  * concurrently, notifications are handled one at a time in arrival order beside the loop, and an
  * error in either is reported on stderr. A request the server cancels stops its handler. Progress
  * callbacks run in the loop, so that all of a request's progress is seen before its result.
  */
private[client] object ConnectionRunner:

  private type Listeners[F[_]] = Ref[F, Map[RequestId, Queue[F, Option[JsonRpcMessage]]]]

  def run[F[_]: Async](
      client: McpClient[F],
      transport: ClientTransport[F],
      timeouts: Timeouts,
      tracer: Tracer[F],
      preference: ProtocolPreference = ProtocolPreference.default
  ): Resource[F, McpConnection[F]] =
    def attempt(poll: Poll[F], preference: ProtocolPreference) =
      poll(connect(client, transport, timeouts, tracer, preference).allocatedCase)
    // The failed attempt is released before the next one starts.
    Resource.applyFull { poll =>
      attempt(poll, preference).recoverWith { case ProbeRefused(_) =>
        attempt(poll, ProtocolPreference.Legacy)
      }
    }

  /** The server closed the connection while it was asked which protocol it speaks. */
  final private case class ProbeRefused(cause: Throwable) extends Exception(cause) with NoStackTrace

  private def connect[F[_]: Async](
      client: McpClient[F],
      transport: ClientTransport[F],
      timeouts: Timeouts,
      tracer: Tracer[F],
      preference: ProtocolPreference
  ): Resource[F, McpConnection[F]] =
    for
      channel          <- transport.open
      correlator       <- Resource.eval(RequestCorrelator[F])
      dispatcher       <- Resource.eval(ClientDispatcher[F](client))
      progressHandlers <- Resource.eval(
        Ref.of[F, Map[RequestId, ProgressParams => F[Unit]]](Map.empty)
      )
      listeners <- Resource.eval(
        Ref.of[F, Map[RequestId, Queue[F, Option[JsonRpcMessage]]]](Map.empty)
      )

      closed <- Resource.eval(Deferred[F, Unit])
      cleanup = correlator.close(JsonRpcError(-32000, "Connection closed", None))

      requests <- Supervisor[F]
      // Unbounded, so a handler that itself waits for a response cannot block the receive loop.
      notifications <- Resource.eval(Queue.unbounded[F, JsonRpcNotification])
      _             <- Stream
        .fromQueueUnterminated(notifications)
        .evalMap(n => reportErrors(s"handling ${n.method}")(dispatcher.dispatch(n).void))
        .compile
        .drain
        .background
      answering <- Resource.eval(
        Ref.of[F, Map[RequestId, Fiber[F, Throwable, Unit]]](Map.empty)
      )
      onRequest = (req: JsonRpcRequest) =>
        val answer = reportErrors(s"answering ${req.method}")(
          dispatcher.dispatch(req).flatMap(_.traverse_(channel.send))
        )
        Async[F].uncancelable { _ =>
          for
            // The handler waits until it is registered, or a cancellation could miss it.
            registered <- Deferred[F, Unit]
            fiber      <- requests.supervise(
              (registered.get *> answer).guarantee(answering.update(_ - req.id))
            )
            _ <- answering.update(_ + (req.id -> fiber))
            _ <- registered.complete(())
          yield ()
        }
      // Does not wait for the handler to clean up: that must not hold up the receive loop.
      onCancelled = (id: RequestId) =>
        answering
          .modify(m => (m - id, m.get(id)))
          .flatMap(_.traverse_(fiber => requests.supervise(fiber.cancel)))
      onMessage = (notification: JsonRpcNotification) =>
        notification.method match
          case McpMethod.Cancelled =>
            notification.params
              .flatMap(_.as[CancelledParams].toOption)
              .traverse_(cancelled => onCancelled(cancelled.requestId))
          case _ => notifications.offer(notification)

      // Drain the channel for the lifetime of the connection.
      _ <- channel.incoming
        .evalMap(route(_, correlator, onRequest, onMessage, progressHandlers, listeners))
        .compile
        .drain
        .guarantee(closed.complete(()) *> cleanup)
        .background

      sendRequest = (req: JsonRpcRequest) =>
        // Spec: `initialize` MUST NOT be cancelled. A server that ignores `server/discover` knows
        // no notification before `initialize` either.
        val giveUp =
          if req.method == McpMethod.Initialize || req.method == McpMethod.ServerDiscover then
            Async[F].unit
          else
            val cancelled = CancelledParams(req.id, Some("Request timed out"))
            // In the background: a server that does not answer may not take this either.
            requests
              .supervise(
                channel
                  .send(JsonRpcNotification(McpMethod.Cancelled, Some(cancelled.asJson)))
                  .attempt
              )
              .void
        correlator.request(req.id, timeouts.request, giveUp)(channel.send(req))
      sendNotification = (notif: JsonRpcNotification) => channel.send(notif)
      links            = Links(
        client,
        channel,
        correlator.nextId,
        sendRequest,
        sendNotification,
        progressHandlers,
        listeners,
        tracer
      )

      connection <- Resource.eval(
        Async[F]
          .timeoutTo(
            open(links, preference, timeouts.init / 2, closed.tryGet.map(_.isDefined)),
            timeouts.init,
            cleanup *> Async[F].raiseError(
              McpError.InternalError(s"MCP initialization timed out after ${timeouts.init}")
            )
          )
          .onError(_ => cleanup)
      )
    yield connection

  /** Everything a handshake needs to build a connection. */
  final private case class Links[F[_]](
      client: McpClient[F],
      channel: McpChannel[F],
      nextId: F[RequestId],
      sendRequest: JsonRpcRequest => F[Json],
      sendNotification: JsonRpcNotification => F[Unit],
      progressHandlers: Ref[F, Map[RequestId, ProgressParams => F[Unit]]],
      listeners: Listeners[F],
      tracer: Tracer[F]
  )

  private def route[F[_]: Async](
      message: JsonRpcMessage,
      correlator: RequestCorrelator[F],
      onRequest: JsonRpcRequest => F[Unit],
      onNotification: JsonRpcNotification => F[Unit],
      progressHandlers: Ref[F, Map[RequestId, ProgressParams => F[Unit]]],
      listeners: Listeners[F]
  ): F[Unit] =
    // A response to a subscriptions/listen request ends that stream.
    def endListen(id: RequestId): F[Boolean] =
      listeners.get.map(_.get(id)).flatMap {
        case Some(q) => q.offer(Some(message)) *> q.offer(None).as(true)
        case None    => Async[F].pure(false)
      }

    message match
      case JsonRpcResponse(id, result) =>
        endListen(id).ifM(Async[F].unit, correlator.complete(id, result))

      case JsonRpcErrorResponse(id, error) =>
        endListen(id).ifM(Async[F].unit, correlator.fail(id, error))

      case JsonRpcNotification(McpMethod.Progress, params) =>
        params.flatMap(_.as[ProgressParams].toOption).traverse_ { p =>
          progressHandlers.get.flatMap(
            _.get(p.progressToken).traverse_(cb => reportErrors("handling progress")(cb(p)))
          )
        }

      case notif: JsonRpcNotification =>
        val subscription = notif.params.flatMap(
          _.hcursor.downField("_meta").get[RequestId](McpMeta.SubscriptionId).toOption
        )
        val toListener = subscription.traverse_ { id =>
          listeners.get.flatMap(_.get(id).traverse_(_.offer(Some(notif))))
        }
        val toClient =
          if notif.method == McpMethod.SubscriptionsAcknowledged then Async[F].unit
          else onNotification(notif)
        toListener *> toClient

      case req: JsonRpcRequest => onRequest(req)

  /** Run client code whose failure must not end the connection. */
  private def reportErrors[F[_]](doing: String)(fa: F[Unit])(using F: Async[F]): F[Unit] =
    fa.handleErrorWith { err =>
      F.delay(System.err.println(s"[MCP Client] error while $doing: ${McpError.describe(err)}"))
    }

  /** Open the connection in the era `preference` asks for.
    *
    * @param probeTimeout
    *   how long an unknown server may take to answer `server/discover`
    * @param closed
    *   whether the server has ended the connection
    */
  private def open[F[_]: Async](
      links: Links[F],
      preference: ProtocolPreference,
      probeTimeout: FiniteDuration,
      closed: F[Boolean]
  ): F[McpConnection[F]] =
    preference match
      case ProtocolPreference.Legacy             => initialize(links)
      case ProtocolPreference.Stateless(version) =>
        discover(links, version).flatMap {
          case Some(connection) => Async[F].pure(connection)
          case None             =>
            Async[F].raiseError(
              McpError.ProtocolVersionMismatch(version, McpVersion.Modern.mkString(", "))
            )
        }
      case ProtocolPreference.Auto =>
        // A server that does not speak 2026-07-28 rejects server/discover (no session, unknown
        // method, or no mutual version) or ignores it: open an initialize session instead.
        discover(links, McpVersion.Latest)
          .timeout(probeTimeout)
          .attempt
          .flatMap {
            case Right(Some(connection)) => Async[F].pure(connection)
            case _                       => initialize(links)
          }
          .handleErrorWith(err =>
            closed.flatMap(gone => Async[F].raiseError(if gone then ProbeRefused(err) else err))
          )

  /** `server/discover` with `version`, renegotiating once on -32022. `None` when the server offers
    * no stateless version this client supports.
    */
  private def discover[F[_]: Async](links: Links[F], version: String): F[Option[McpConnection[F]]] =
    import links.*
    def ask(v: String, renegotiated: Boolean): F[Option[(String, DiscoverResult)]] =
      nextId.flatMap { id =>
        val meta = RequestMeta(v, client.capabilities, Some(client.info)).asJson
        sendRequest(JsonRpcRequest(id, McpMethod.ServerDiscover, Some(Json.obj("_meta" -> meta))))
          .flatMap(_.as[DiscoverResult].liftTo[F])
          .map { result =>
            val chosen =
              if result.supportedVersions.contains(v) then Some(v)
              else McpVersion.Modern.find(result.supportedVersions.contains)
            chosen.map(_ -> result)
          }
          .recoverWith {
            case McpError.UnsupportedProtocolVersion(_, supported) if !renegotiated =>
              McpVersion.Modern.find(supported.contains) match
                case Some(other) => ask(other, renegotiated = true)
                case None        => Async[F].pure(None)
          }
      }

    ask(version, renegotiated = false).flatMap(_.traverse { (chosen, result) =>
      for
        versionRef <- Ref.of[F, String](chosen)
        logLevel   <- Ref.of[F, Option[LogLevel]](None)
        _          <- channel.negotiated(chosen)
        context = McpConnection.StatelessContext[F](
          versionRef,
          client.capabilities,
          client.info,
          logLevel,
          fulfil(client),
          openListen(links)
        )
        connection <- McpConnection[F](
          InitializeResult(
            chosen,
            result.capabilities,
            result.serverInfo.getOrElse(ServerInfo("unknown", "")),
            result.instructions
          ),
          nextId,
          sendRequest,
          sendNotification,
          progressHandlers,
          tracer,
          Some(context),
          Some(channel.toolsListed)
        )
      yield connection
    })

  /** Answer one input request of an input-required result with the client's handlers. */
  private def fulfil[F[_]: Async](client: McpClient[F])(request: InputRequest): F[Json] =
    request match
      case InputRequest.Elicit(params) => client.elicit(params).map(_.asJson)
      case InputRequest.Sample(params) => client.createMessage(params).map(_.asJson)
      case InputRequest.ListRoots      => client.listRoots.map(_.asJson)

  /** Send a `subscriptions/listen` request and stream every message addressed to it. Releasing the
    * stream cancels the request.
    */
  private def openListen[F[_]: Async](links: Links[F])(
      req: JsonRpcRequest
  ): Stream[F, JsonRpcMessage] =
    import links.*
    val opened = for
      queue <- Resource.eval(Queue.unbounded[F, Option[JsonRpcMessage]])
      _     <- Resource.make(listeners.update(_ + (req.id -> queue))) { _ =>
        listeners.update(_ - req.id) *>
          sendNotification(
            JsonRpcNotification(
              McpMethod.Cancelled,
              Some(CancelledParams(req.id, Some("Listen stream closed")).asJson)
            )
          ).attempt.void
      }
      // Over HTTP this send is the open response stream itself; elsewhere it returns at once.
      _ <- channel
        .send(req)
        .handleErrorWith { err =>
          val message = McpError.describe(err)
          queue.offer(Some(JsonRpcErrorResponse(req.id, JsonRpcError.internalError(message)))) *>
            queue.offer(None)
        }
        .background
    yield queue
    Stream.resource(opened).flatMap(Stream.fromQueueNoneTerminated(_))

  private def initialize[F[_]: Async](links: Links[F]): F[McpConnection[F]] =
    import links.*
    for
      initId <- nextId
      initRequest = JsonRpcRequest(
        initId,
        McpMethod.Initialize,
        Some(
          InitializeParams(
            protocolVersion = McpVersion.LatestLegacy,
            capabilities = client.capabilities,
            clientInfo = client.info
          ).asJson
        )
      )
      initJson   <- sendRequest(initRequest)
      initResult <- initJson.as[InitializeResult].liftTo[F]
      // Spec: a client that does not support the server's chosen version SHOULD disconnect.
      _ <-
        if McpVersion.isSupported(initResult.protocolVersion) then Async[F].unit
        else
          Async[F].raiseError(
            McpError.ProtocolVersionMismatch(
              initResult.protocolVersion,
              McpVersion.Supported.mkString(", ")
            )
          )
      _          <- channel.negotiated(initResult.protocolVersion)
      _          <- sendNotification(JsonRpcNotification(McpMethod.Initialized, None))
      connection <- McpConnection[F](
        initResult,
        nextId,
        sendRequest,
        sendNotification,
        progressHandlers,
        tracer,
        None,
        Some(channel.toolsListed)
      )
    yield connection
