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

package mcp4s.client.transport

import cats.effect.{Async, Ref, Resource as CatsResource}
import cats.effect.std.{Queue, Supervisor}
import cats.syntax.all.*
import fs2.Stream
import io.circe.*
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.*
import org.http4s.client.Client
import org.http4s.headers.`Content-Type`
import org.typelevel.ci.CIString
import org.typelevel.otel4s.context.propagation.TextMapUpdater
import org.typelevel.otel4s.trace.Tracer
import mcp4s.client.{ConnectionRunner, McpClient, McpConnection, ProtocolPreference}
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given
import mcp4s.transport.{McpChannel, Timeouts}

import scala.concurrent.duration.*

/** Streamable HTTP transport configuration for MCP clients.
  *
  * @param listen
  *   open the server's standalone SSE stream (HTTP GET) once initialized, so server-pushed
  *   notifications such as subscribed resource updates arrive between requests. The stream is
  *   reopened if it drops; servers that answer 405 are left alone.
  */
final case class HttpTransportConfig[F[_]](
    uri: String,
    /** Authentication method. `None` means no auth header is sent. */
    auth: Option[McpAuth[F]] = None,
    /** Maximum queue size for incoming messages (bounded queue with backpressure) */
    maxQueueSize: Int = 1024,
    timeouts: Timeouts = Timeouts.default,
    listen: Boolean = true,
    protocol: ProtocolPreference = ProtocolPreference.default
)

/** Streamable HTTP transport for MCP clients (spec 2025-11-25).
  *
  * Each outbound request is a POST to the MCP endpoint. When the server responds with an SSE
  * stream, every event on it — progress notifications, server-initiated requests such as
  * sampling/elicitation, and the final response — is surfaced through the channel, so bidirectional
  * flows work exactly as they do over WebSocket. After initialization the client sends the
  * negotiated `MCP-Protocol-Version` on every request, listens on the standalone GET stream, and
  * terminates the session with DELETE when the connection is released.
  */
object HttpClientTransport:

  /** TextMapUpdater for injecting trace context into HTTP headers */
  private given TextMapUpdater[Headers] with
    def updated(carrier: Headers, key: String, value: String): Headers =
      carrier.put(Header.Raw(CIString(key), value))

  private val SessionHeaderName         = CIString("Mcp-Session-Id")
  private val ProtocolVersionHeaderName = CIString("MCP-Protocol-Version")
  private val AcceptHeaderName          = CIString("Accept")

  /** Build a [[ClientTransport]] over a caller-supplied http4s `Client[F]`. */
  def apply[F[_]](
      httpClient: Client[F],
      config: HttpTransportConfig[F]
  )(using Async[F])(using tracer: Tracer[F] = Tracer.noop[F]): ClientTransport[F] =
    new ClientTransport[F]:
      def open: CatsResource[F, McpChannel[F]] =
        for
          supervisor <- Supervisor[F]
          channel    <- CatsResource.make(
            for
              sessionIdRef <- Ref.of[F, Option[String]](None)
              versionRef   <- Ref.of[F, Option[String]](None)
              paramsRef    <- Ref.of[F, Map[String, List[McpHeaders.Param]]](Map.empty)
              lastEventRef <- Ref.of[F, Option[String]](None)
              inbox        <- Queue.bounded[F, JsonRpcMessage](config.maxQueueSize)
            yield new HttpChannel[F](
              httpClient,
              config,
              sessionIdRef,
              versionRef,
              paramsRef,
              lastEventRef,
              inbox,
              supervisor,
              tracer
            )
          )(_.terminateSession)
        yield channel

  /** Connect to an HTTP MCP server using a caller-supplied http4s `Client[F]`. */
  def connect[F[_]: Async](
      client: McpClient[F],
      config: HttpTransportConfig[F],
      httpClient: Client[F]
  )(using Tracer[F]): CatsResource[F, McpConnection[F]] =
    ConnectionRunner.run(
      client,
      apply(httpClient, config),
      config.timeouts,
      summon[Tracer[F]],
      config.protocol
    )

  /** One MCP channel over Streamable HTTP.
    *
    * `send` POSTs the message. JSON responses are enqueued into the inbox; SSE responses are
    * drained event-by-event into the inbox until the terminal response for the posted request
    * arrives. The inbox is what [[incoming]] surfaces to the [[ConnectionRunner]].
    */
  final private class HttpChannel[F[_]](
      httpClient: Client[F],
      config: HttpTransportConfig[F],
      sessionIdRef: Ref[F, Option[String]],
      versionRef: Ref[F, Option[String]],
      paramsRef: Ref[F, Map[String, List[McpHeaders.Param]]],
      lastEventRef: Ref[F, Option[String]],
      inbox: Queue[F, JsonRpcMessage],
      supervisor: Supervisor[F],
      tracer: Tracer[F]
  )(using F: Async[F])
      extends McpChannel[F]:

    private val endpointUri = Uri.unsafeFromString(config.uri)

    def incoming: Stream[F, JsonRpcMessage] =
      Stream.fromQueueUnterminated(inbox)

    def send(message: JsonRpcMessage): F[Unit] =
      message match
        case req: JsonRpcRequest =>
          requestHeaders(req.method, req.params).flatMap { extra =>
            post(req.asJson, extra).flatMap(drainResponse(req.id, _))
          }
        case notif: JsonRpcNotification =>
          // Notifications expect no correlated reply; POST them and ignore the (202) body.
          post(notif.asJson, methodHeader(notif.method)).flatMap(_.use(checkStatus))
        case other =>
          post(other.asJson, Headers.empty).flatMap(_.use(checkStatus))

    def negotiated(protocolVersion: String): F[Unit] =
      // 2026-07-28 has no sessions and no standalone GET stream: notifications arrive on
      // subscriptions/listen instead.
      val standalone = config.listen && !McpVersion.isModern(protocolVersion)
      versionRef.set(Some(protocolVersion)) *>
        (if standalone then supervisor.supervise(listen).void else F.unit)

    def toolsListed(tools: List[Tool]): F[Unit] =
      paramsRef.update(
        _ ++ tools.flatMap(t => McpHeaders.params(t.inputSchema).toOption.map(t.name -> _))
      )

    private def methodHeader(method: String): Headers =
      Headers(Header.Raw(CIString(McpHeaders.Method), method))

    /** The standard request headers (SEP-2243): `Mcp-Method` always, `Mcp-Name` for the methods
      * that name a target, and `Mcp-Param-*` for tool arguments annotated with `x-mcp-header`.
      */
    private def requestHeaders(method: String, params: Option[Json]): F[Headers] =
      val name = McpHeaders
        .nameOf(method, params)
        .map(n => Header.Raw(CIString(McpHeaders.Name), McpHeaders.encodeValue(n)))
      val mirrored: F[List[Header.Raw]] =
        (method, McpHeaders.nameOf(method, params)) match
          case (McpMethod.ToolsCall, Some(tool)) =>
            paramsRef.get.map { known =>
              val arguments = params.flatMap(_.hcursor.downField("arguments").focus)
              known.getOrElse(tool, Nil).flatMap { p =>
                arguments
                  .flatMap(p.valueIn)
                  .map(v => Header.Raw(CIString(p.headerName), McpHeaders.encodeValue(v)))
              }
            }
          case _ => F.pure(Nil)
      // A stateless request names its version in _meta; the header MUST match it.
      val version = params
        .flatMap(_.hcursor.downField("_meta").get[String](McpMeta.ProtocolVersion).toOption)
        .map(v => Header.Raw(ProtocolVersionHeaderName, v))
      mirrored.map(ps => methodHeader(method) ++ Headers(name.toList ++ version.toList ++ ps))

    /** Explicitly end the session (HTTP DELETE); best effort, errors are ignored. */
    def terminateSession: F[Unit] =
      sessionIdRef.get.flatMap {
        case None    => F.unit
        case Some(_) =>
          headers
            .flatMap { hs =>
              httpClient
                .run(Request[F](method = Method.DELETE, uri = endpointUri, headers = hs))
                .use_
            }
            .attempt
            .void *> sessionIdRef.set(None)
      }

    private def headers: F[Headers] =
      for
        traceHeaders <- tracer.propagate(Headers.empty)
        authed       <- McpAuth.applyTo(
          config.auth,
          traceHeaders.put(Header.Raw(AcceptHeaderName, "application/json, text/event-stream"))
        )
        sessionIdOpt <- sessionIdRef.get
        versionOpt   <- versionRef.get
      yield
        val withSession =
          sessionIdOpt.fold(authed)(id => authed.put(Header.Raw(SessionHeaderName, id)))
        versionOpt.fold(withSession)(v => withSession.put(Header.Raw(ProtocolVersionHeaderName, v)))

    /** `base` with every header named in `extra` replaced by extra's value. */
    private def overriding(base: Headers, extra: Headers): Headers =
      Headers(base.headers.filterNot(h => extra.headers.exists(_.name == h.name)) ++ extra.headers)

    private def post(body: Json, extra: Headers): F[CatsResource[F, Response[F]]] =
      headers.map { hs =>
        httpClient.run(
          Request[F](method = Method.POST, uri = endpointUri, headers = overriding(hs, extra))
            .withEntity(body)
            .withContentType(`Content-Type`(MediaType.application.json))
        )
      }

    /** Fail on non-success statuses, surfacing the JSON-RPC error body when the server sent one. A
      * 404 means the server dropped the session: forget the id so a reconnect re-initializes.
      */
    private def checkStatus(resp: Response[F]): F[Unit] =
      if resp.status.isSuccess then F.unit
      else
        val forgetSession =
          if resp.status == Status.NotFound then sessionIdRef.set(None) else F.unit
        forgetSession *> resp.bodyText.compile.string.attempt.flatMap { body =>
          val detail = body.toOption
            .flatMap(b => io.circe.parser.parse(b).flatMap(_.as[JsonRpcErrorResponse]).toOption)
            .map(_.error.message)
            .getOrElse(resp.status.reason)
          F.raiseError(McpError.InternalError(s"HTTP ${resp.status.code}: $detail"))
        }

    /** Consume the response to a posted request: capture the session id, then enqueue every
      * JSON-RPC message it carries until the terminal response for `requestId` arrives. Fails if
      * the connection ends before that.
      */
    private def drainResponse(
        requestId: RequestId,
        response: CatsResource[F, Response[F]]
    ): F[Unit] =
      response
        .use { resp =>
          val captureSession =
            resp.headers.get(SessionHeaderName) match
              case Some(values) => sessionIdRef.update(_.orElse(Some(values.head.value)))
              case None         => F.unit

          val consume =
            if isSse(resp) then readUntilAnswered(requestId, resp)
            else
              resp.asJson.flatMap { json =>
                json.as[JsonRpcMessage] match
                  case Right(message) => inbox.offer(message).as(answered)
                  case Left(err)      =>
                    F.raiseError[Option[Cut]](
                      McpError.InternalError(s"Failed to parse response: ${err.getMessage}")
                    )
              }

          if resp.status.isSuccess then captureSession *> consume
          else
            // A 2026-07-28 server answers protocol errors with a 4xx status and a JSON-RPC error
            // body; hand that to the waiting request so its code (e.g. -32022) survives.
            resp.bodyText.compile.string.attempt
              .flatMap { body =>
                body.toOption.flatMap(b =>
                  io.circe.parser.parse(b).flatMap(_.as[JsonRpcErrorResponse]).toOption
                ) match
                  case Some(err) =>
                    val forgetSession =
                      if resp.status == Status.NotFound then sessionIdRef.set(None) else F.unit
                    forgetSession *> inbox.offer(
                      JsonRpcErrorResponse(
                        if err.id == RequestId.NullId then requestId else err.id,
                        err.error
                      )
                    )
                  case None => checkStatus(resp.withEntity(body.getOrElse("")))
              }
              .as(answered)
        }
        .flatMap(_.traverse_(cut => resume(requestId, cut, cut.retry.getOrElse(Duration.Zero))))

    /** Where a response stream ended that did not carry the response. */
    final private case class Cut(lastEvent: Option[String], retry: Option[FiniteDuration])

    private val answered: Option[Cut] = None

    /** Enqueue the messages of a stream up to the response to `requestId`. */
    private def readUntilAnswered(requestId: RequestId, resp: Response[F]): F[Option[Cut]] =
      Ref.of[F, Cut](Cut(None, None)).flatMap { position =>
        val note = (event: ServerSentEvent) =>
          position.update(p =>
            Cut(event.id.map(_.value).orElse(p.lastEvent), event.retry.orElse(p.retry))
          )
        sseMessages(resp, note)
          .evalTap(inbox.offer)
          .exists {
            case JsonRpcResponse(id, _)      => id == requestId
            case JsonRpcErrorResponse(id, _) => id == requestId
            case _                           => false
          }
          .compile
          .lastOrError
          .recover { case err if !err.isInstanceOf[McpError] => false }
          .flatMap(done => if done then F.pure(answered) else position.get.map(Some(_)))
      }

    /** Read on where a response stream was cut. On session-based revisions a server may close one
      * early, and deliver the rest to a GET that names the last event.
      */
    private def resume(requestId: RequestId, cut: Cut, wait: FiniteDuration): F[Unit] =
      val lost = F.raiseError[Unit](
        McpError.InternalError("The server closed the connection before it answered")
      )
      (cut.lastEvent, versionRef.get.map(_.exists(McpVersion.isModern))) match
        case (None, _)              => lost
        case (Some(last), isModern) =>
          val rest = F.sleep(wait) *> getStream(Some(last)).flatMap(_.use { resp =>
            if resp.status.isSuccess && isSse(resp) then
              readUntilAnswered(requestId, resp).map(_.asRight[Unit])
            else F.pure(Left(()))
          })
          isModern.ifM(
            lost,
            rest.recover { case err if !err.isInstanceOf[McpError] => Left(()) }.flatMap {
              case Left(_)           => lost
              case Right(None)       => F.unit
              case Right(Some(next)) =>
                val retry = next.retry.orElse(cut.retry)
                resume(
                  requestId,
                  Cut(next.lastEvent.orElse(cut.lastEvent), retry),
                  retry.getOrElse(1.second)
                )
            }
          )

    /** A GET stream, continued after `lastEvent` if there is one. */
    private def getStream(lastEvent: Option[String]): F[CatsResource[F, Response[F]]] =
      headers.map { hs =>
        val resume = lastEvent.map(id => Header.Raw(CIString("Last-Event-ID"), id)).toList
        httpClient.run(
          Request[F](method = Method.GET, uri = endpointUri, headers = hs ++ Headers(resume))
            .putHeaders(Header.Raw(AcceptHeaderName, "text/event-stream"))
        )
      }

    private def isSse(resp: Response[F]): Boolean =
      resp.headers
        .get(CIString("Content-Type"))
        .exists(_.exists(_.value.startsWith("text/event-stream")))

    /** The JSON-RPC messages on an SSE body. Priming events (empty data) and comments carry no
      * message and are skipped.
      */
    private def sseMessages(
        resp: Response[F],
        note: ServerSentEvent => F[Unit]
    ): Stream[F, JsonRpcMessage] =
      resp.body
        .through(ServerSentEvent.decoder[F])
        .evalTap(note)
        .evalMapFilter { event =>
          event.data.map(_.trim).filter(_.nonEmpty) match
            case None       => F.pure(Option.empty[JsonRpcMessage])
            case Some(data) =>
              io.circe.parser.parse(data).flatMap(_.as[JsonRpcMessage]) match
                case Right(message) => F.pure(Some(message))
                case Left(err)      =>
                  F.raiseError[Option[JsonRpcMessage]](
                    McpError.InternalError(s"Failed to parse SSE event: $err")
                  )
        }

    /** Keep the standalone GET stream open for the channel's lifetime, reconnecting with a short
      * backoff when it ends. Stops for good when the server declines (405, or any 4xx).
      */
    private def listen: F[Unit] =
      def once: F[Boolean] =
        val note = (event: ServerSentEvent) =>
          event.id.traverse_(id => lastEventRef.set(Some(id.value)))
        lastEventRef.get
          .flatMap(getStream)
          .flatMap(_.use { resp =>
            if resp.status.isSuccess && isSse(resp) then
              sseMessages(resp, note).evalMap(inbox.offer).compile.drain.as(true)
            else F.pure(resp.status.responseClass == Status.ServerError)
          })
          .handleError(_ => true)
      once.flatMap(retry => if retry then F.sleep(1.second) *> listen else F.unit)
