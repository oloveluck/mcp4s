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

import cats.effect.{Deferred, IO, Ref, Resource}
import cats.effect.std.Queue
import cats.syntax.all.*
import fs2.Stream
import io.circe.Json
import io.circe.syntax.*
import mcp4s.client.transport.ClientTransport
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given
import mcp4s.transport.{McpChannel, Timeouts}
import munit.CatsEffectSuite
import org.typelevel.otel4s.trace.Tracer

import scala.concurrent.duration.*

/** One connection carries everything, so neither a slow nor a failing client handler may stop the
  * messages behind it from being received.
  */
class ConnectionRunnerSpec extends CatsEffectSuite:

  /** The server's end of an in-memory connection. */
  final private case class Peer(
      toClient: Queue[IO, Option[JsonRpcMessage]],
      fromClient: Queue[IO, JsonRpcMessage]
  ):
    def push(message: JsonRpcMessage): IO[Unit] = toClient.offer(Some(message))
    def hangUp: IO[Unit]                        = toClient.offer(None)

    /** The next message from the client that is not a request answered automatically. */
    def next: IO[JsonRpcMessage] = fromClient.take

  /** Answers `initialize` and `ping`; hands everything else the client sends to the test. */
  private def connect(
      client: Deferred[IO, McpConnection[IO]] => McpClient[IO],
      failReplies: Boolean = false,
      requestTimeout: FiniteDuration = 1.minute
  ): Resource[IO, (McpConnection[IO], Peer)] =
    for
      in    <- Resource.eval(Queue.unbounded[IO, Option[JsonRpcMessage]])
      out   <- Resource.eval(Queue.unbounded[IO, JsonRpcMessage])
      ready <- Resource.eval(Deferred[IO, McpConnection[IO]])
      peer    = Peer(in, out)
      channel = new McpChannel[IO]:
        def send(message: JsonRpcMessage): IO[Unit] =
          message match
            case JsonRpcRequest(id, McpMethod.Initialize, _) =>
              val result = InitializeResult(
                McpVersion.LatestLegacy,
                ServerCapabilities(),
                ServerInfo("peer", "1.0.0")
              )
              peer.push(JsonRpcResponse(id, result.asJson))
            case JsonRpcRequest(id, McpMethod.Ping, _) =>
              peer.push(JsonRpcResponse(id, Json.obj()))
            case _: JsonRpcResponse if failReplies =>
              IO.raiseError(new RuntimeException("HTTP 500"))
            case other => out.offer(other)
        def incoming: Stream[IO, JsonRpcMessage]          = Stream.fromQueueNoneTerminated(in)
        def negotiated(protocolVersion: String): IO[Unit] = IO.unit
        def toolsListed(tools: List[Tool]): IO[Unit]      = IO.unit
      transport = new ClientTransport[IO]:
        def open: Resource[IO, McpChannel[IO]] = Resource.pure(channel)
      connection <- ConnectionRunner.run[IO](
        client(ready),
        transport,
        Timeouts(request = requestTimeout),
        Tracer.noop[IO],
        ProtocolPreference.Legacy
      )
      _ <- Resource.eval(ready.complete(connection) *> peer.next)
    yield (connection, peer)

  private val info = ClientInfo("test", "1.0.0")

  private def notified(handle: ServerNotification => IO[Unit]): McpClient[IO] =
    McpClient.from[IO](info, notifications = Some(Notifications[IO] { case n => handle(n) }))

  private val toolsChanged = JsonRpcNotification("notifications/tools/list_changed", None)

  private val sampling = JsonRpcRequest(
    RequestId.NumberId(1),
    McpMethod.SamplingCreateMessage,
    Some(
      CreateMessageParams(List(SamplingMessage(Role.User, SamplingTextContent("hi"))), 10).asJson
    )
  )

  private def sampler(answer: IO[Unit]): McpClient[IO] =
    McpClient
      .from[IO](info, sampling = Some(Samplings[IO](_ => answer.as(mcp.message("hi", "model")))))

  /** Answer each `tools/list` with the page that `pages` holds for its cursor. */
  private def servePages(peer: Peer)(pages: Map[Option[String], Option[String]]): IO[Nothing] =
    peer.next.flatMap {
      case JsonRpcRequest(id, McpMethod.ToolsList, params) =>
        val cursor = params.flatMap(_.hcursor.get[String]("cursor").toOption)
        val tool   = Tool(s"tool-${cursor.getOrElse("first")}", None, JsonSchema.empty)
        val page   = Json.obj("tools" -> List(tool).asJson, "nextCursor" -> pages(cursor).asJson)
        peer.push(JsonRpcResponse(id, page.dropNullValues))
      case _ => IO.unit
    }.foreverM

  test("listAllTools follows the cursors in order") {
    connect(_ => McpClient.from[IO](info)).use { (connection, peer) =>
      servePages(peer)(Map(None -> Some("a"), Some("a") -> Some("b"), Some("b") -> None)).background
        .surround(connection.listAllTools)
        .map(tools => assertEquals(tools.map(_.name), List("tool-first", "tool-a", "tool-b")))
    }
  }

  test("listAllTools fails when the server sends a cursor again, instead of never ending") {
    connect(_ => McpClient.from[IO](info)).use { (connection, peer) =>
      servePages(peer)(
        Map(None -> Some("a"), Some("a") -> Some("b"), Some("b") -> Some("a"))
      ).background
        .surround(connection.listAllTools.timeout(5.seconds))
        .intercept[McpError.InternalError]
    }
  }

  test("a notification handler that fails does not end the connection") {
    connect(_ => notified(_ => IO.raiseError(new RuntimeException("boom")))).use { (conn, peer) =>
      peer.push(toolsChanged) *> conn.ping.timeout(3.seconds)
    }
  }

  test("a progress callback that fails does not end the connection") {
    connect(_ => McpClient.from[IO](info)).use { (conn, peer) =>
      for
        call <- conn
          .callTool("t", Json.obj(), _ => IO.raiseError(new RuntimeException("boom")))
          .start
        id <- peer.next.map { case r: JsonRpcRequest => r.id; case m => fail(s"got $m") }
        _  <- peer.push(
          JsonRpcNotification(McpMethod.Progress, Some(ProgressParams(id, 1, None).asJson))
        )
        _      <- peer.push(JsonRpcResponse(id, ToolResult.text("done").asJson))
        result <- call.joinWithNever.timeout(3.seconds)
      yield assertEquals(result.textContent, "done")
    }
  }

  test("an answer that cannot be delivered does not end the connection") {
    connect(_ => sampler(IO.unit), failReplies = true).use { (conn, peer) =>
      peer.push(sampling) *> conn.ping.timeout(3.seconds)
    }
  }

  test("a slow sampling handler does not hold up other messages") {
    connect(_ => sampler(IO.never)).use { (conn, peer) =>
      peer.push(sampling) *> conn.ping.timeout(3.seconds)
    }
  }

  test("a notification handler can use the connection") {
    Deferred[IO, Unit].flatMap { pinged =>
      connect(ready => notified(_ => ready.get.flatMap(_.ping) *> pinged.complete(()).void)).use {
        (_, peer) => peer.push(toolsChanged) *> pinged.get.timeout(3.seconds)
      }
    }
  }

  test("notifications are handled one at a time, in order") {
    Ref[IO].of(List.empty[String]).flatMap { seen =>
      val names = List("a", "b", "c")
      connect(_ =>
        notified {
          case ServerNotification.ResourceUpdated(uri) =>
            IO.sleep(if uri == "a" then 100.millis else 0.millis) *> seen.update(_ :+ uri)
          case _ => IO.unit
        }
      ).use { (_, peer) =>
        names.traverse_(uri =>
          peer.push(
            JsonRpcNotification(McpMethod.ResourcesUpdated, Some(Json.obj("uri" -> uri.asJson)))
          )
        ) *> seen.get.iterateUntil(_.sizeIs == 3).timeout(3.seconds).map(assertEquals(_, names))
      }
    }
  }

  test("a request that times out is cancelled on the server") {
    connect(_ => McpClient.from[IO](info), requestTimeout = 100.millis).use { (conn, peer) =>
      for
        failed    <- conn.callTool("t", Json.obj()).attempt
        call      <- peer.next
        cancelled <- peer.next.timeout(3.seconds)
      yield
        assert(failed.isLeft, failed)
        (call, cancelled) match
          case (JsonRpcRequest(id, _, _), JsonRpcNotification(method, Some(params))) =>
            assertEquals(method, McpMethod.Cancelled)
            assertEquals(params.as[CancelledParams].map(_.requestId), Right(id))
          case other => fail(s"unexpected messages: $other")
    }
  }

  test("a request the server cancels stops its handler and is not answered") {
    for
      started <- Deferred[IO, Unit]
      stopped <- Deferred[IO, Unit]
      waiting = (started.complete(()) *> IO.never[Unit]).onCancel(stopped.complete(()).void)
      cancel  = JsonRpcNotification(
        McpMethod.Cancelled,
        Some(CancelledParams(sampling.id).asJson)
      )
      _ <- connect(_ => sampler(waiting)).use { (_, peer) =>
        for
          _        <- peer.push(sampling) *> started.get.timeout(3.seconds)
          _        <- peer.push(cancel) *> stopped.get.timeout(3.seconds)
          answered <- peer.next.timeout(200.millis).attempt
        yield assert(answered.isLeft, answered)
      }
    yield ()
  }

  test("a request on a connection the server closed fails at once") {
    connect(_ => McpClient.from[IO](info)).use { (conn, peer) =>
      peer.hangUp *> IO.sleep(100.millis) *>
        conn.callTool("t", Json.obj()).attempt.timeout(3.seconds).map(r => assert(r.isLeft))
    }
  }
