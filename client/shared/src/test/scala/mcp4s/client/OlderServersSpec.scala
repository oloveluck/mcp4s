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

import cats.effect.{IO, Ref, Resource}
import cats.effect.std.Queue
import cats.syntax.all.*
import fs2.Stream
import io.circe.Json
import io.circe.syntax.*
import mcp4s.client.transport.*
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given
import mcp4s.transport.{McpChannel, Timeouts}
import munit.CatsEffectSuite
import org.http4s.{HttpApp, Response, Status}
import org.http4s.circe.*
import org.http4s.client.Client
import org.typelevel.otel4s.trace.Tracer

import scala.concurrent.duration.*

/** Servers from before 2026-07-28 do not know `server/discover`, and not all of them say so in a
  * well-formed reply. The default client connects to each of them.
  */
class OlderServersSpec extends CatsEffectSuite:

  private given Tracer[IO] = Tracer.noop[IO]

  private val client = McpClient.from[IO](ClientInfo("test", "1.0.0"))

  private val initialized = InitializeResult(
    McpVersion.LatestLegacy,
    ServerCapabilities(),
    ServerInfo("old", "1.0.0")
  ).asJson

  /** A server that takes `server/discover` as `onDiscover` says. `opened` and `released` count its
    * connections.
    */
  private def server(opened: Ref[IO, Int], released: Ref[IO, Int])(
      onDiscover: Queue[IO, Option[JsonRpcMessage]] => IO[Unit]
  ): ClientTransport[IO] = new ClientTransport[IO]:
    def open: Resource[IO, McpChannel[IO]] =
      Resource
        .make(opened.update(_ + 1) *> Queue.unbounded[IO, Option[JsonRpcMessage]])(_ =>
          released.update(_ + 1)
        )
        .map { queue =>
          new McpChannel[IO]:
            def send(message: JsonRpcMessage): IO[Unit] = message match
              case JsonRpcRequest(_, McpMethod.ServerDiscover, _) => onDiscover(queue)
              case JsonRpcRequest(id, McpMethod.Initialize, _)    =>
                queue.offer(Some(JsonRpcResponse(id, initialized)))
              case JsonRpcNotification(McpMethod.Initialized, _) => IO.unit
              case other => IO.raiseError(new Exception(s"unexpected: $other"))
            def incoming: Stream[IO, JsonRpcMessage] = Stream.fromQueueNoneTerminated(queue)
            def negotiated(protocolVersion: String): IO[Unit] = IO.unit
            def toolsListed(tools: List[Tool]): IO[Unit]      = IO.unit
        }

  /** The version of the connection, how many were opened, and how many released while it was open.
    */
  private def connect(
      onDiscover: Queue[IO, Option[JsonRpcMessage]] => IO[Unit],
      preference: ProtocolPreference = ProtocolPreference.Auto,
      timeouts: Timeouts = Timeouts.default
  ): IO[(String, Int, Int)] =
    for
      opened   <- Ref.of[IO, Int](0)
      released <- Ref.of[IO, Int](0)
      result   <- ConnectionRunner
        .run[IO](
          client,
          server(opened, released)(onDiscover),
          timeouts,
          Tracer.noop[IO],
          preference
        )
        .use(c => (c.protocolVersion.pure[IO], opened.get, released.get).tupled)
    yield result

  test("a server that hangs up on server/discover is connected to again") {
    connect(_.offer(None)).assertEquals((McpVersion.LatestLegacy, 2, 1))
  }

  test("a server that ignores server/discover gets a session on the same connection") {
    connect(_ => IO.unit, timeouts = Timeouts(init = 1.second))
      .assertEquals((McpVersion.LatestLegacy, 1, 0))
  }

  test("a client that only speaks the stateless protocol does not connect again") {
    connect(_.offer(None), ProtocolPreference.Stateless()).attempt
      .map(result => assert(result.isLeft, result))
  }

  /** Refuses `server/discover` with `status` and an error labelled `id`. */
  private def refusing(status: Status, id: Json): Client[IO] =
    val refusal = Json.obj(
      "jsonrpc" -> "2.0".asJson,
      "id"      -> id,
      "error"   -> Json.obj("code" -> (-32600).asJson, "message" -> "Missing session ID".asJson)
    )
    Client.fromHttpApp(HttpApp[IO] { request =>
      request.as[Json].map(_.as[JsonRpcMessage]).map {
        case Right(JsonRpcRequest(_, McpMethod.ServerDiscover, _)) =>
          Response[IO](status).withEntity(refusal)
        case Right(JsonRpcRequest(requestId, McpMethod.Initialize, _)) =>
          Response[IO]().withEntity(JsonRpcResponse(requestId, initialized).asJson)
        case _ => Response[IO](Status.Accepted)
      }
    })

  // The Python SDK 1.x answers 400 with the id "server-error".
  for
    status <- List(Status.BadRequest, Status.Ok)
    id     <- List("server-error".asJson, Json.Null)
  do
    test(s"HTTP ${status.code} with an error labelled ${id.noSpaces} refuses server/discover") {
      val config = HttpTransportConfig[IO]("http://test/mcp", listen = false)
      HttpClientTransport
        .connect[IO](client, config, refusing(status, id))
        .use(c => IO.pure(c.protocolVersion))
        .timeout(5.seconds)
        .assertEquals(McpVersion.LatestLegacy)
    }
