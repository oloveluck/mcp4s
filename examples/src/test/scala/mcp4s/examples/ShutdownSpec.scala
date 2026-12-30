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

package mcp4s.examples

import cats.effect.{Deferred, IO, Resource}
import com.comcast.ip4s.port
import io.circe.Json
import mcp4s.client.*
import mcp4s.client.transport.*
import mcp4s.protocol.*
import mcp4s.server.*
import mcp4s.server.dsl.{Tool as ToolDsl, *}
import mcp4s.server.transport.*
import munit.CatsEffectSuite
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.server.Server as Http4sServer
import org.typelevel.otel4s.trace.Tracer

import scala.concurrent.duration.*

/** Stopping a server while clients are still connected to it. */
class ShutdownSpec extends CatsEffectSuite:

  given Tracer[IO] = Tracer.noop[IO]

  private val client = McpClientBuilder[IO]("shutdown-client", "1.0.0").toClient

  private def server(slow: IO[Unit]): Server[IO] =
    McpServer[IO](ServerInfo("shutdown", "1.0.0"))
      .withTools(ToolDsl("slow").handle[IO](_ => slow.as(ok("finished"))))
      .toServer

  private def http(protocol: ProtocolPreference)(s: Http4sServer): Resource[IO, McpConnection[IO]] =
    EmberClientBuilder
      .default[IO]
      .build
      .flatMap(
        HttpClientTransport.connect[IO](
          client,
          HttpTransportConfig(
            s"http://localhost:${s.address.getPort}/mcp",
            protocol = protocol
          ),
          _
        )
      )

  private def webSocket(s: Http4sServer): Resource[IO, McpConnection[IO]] =
    WebSocketClientTransport.connect[IO](
      client,
      WebSocketTransportConfig(s"ws://localhost:${s.address.getPort}/ws")
    )

  private type Serve   = (Server[IO], FiniteDuration) => Resource[IO, Http4sServer]
  private type Connect = Http4sServer => Resource[IO, McpConnection[IO]]

  private val serveHttp: Serve =
    (s, timeout) =>
      HttpTransport.serve[IO](s, HttpConfig(port = port"0", shutdownTimeout = timeout))
  private val serveWebSocket: Serve = (s, timeout) =>
    WebSocketTransport.serve[IO](s, WebSocketConfig(port = port"0", shutdownTimeout = timeout))

  private val transports: List[(String, Serve, Connect)] = List(
    ("HTTP (2026-07-28)", serveHttp, http(ProtocolPreference.Auto)),
    ("HTTP (2025-11-25)", serveHttp, http(ProtocolPreference.Legacy)),
    ("WebSocket", serveWebSocket, webSocket)
  )

  for (name, serve, connect) <- transports do
    test(s"$name: idle clients do not hold up a shutdown") {
      serve(server(IO.unit), 20.seconds).allocated.flatMap { (s, stop) =>
        connect(s).use { conn =>
          conn.callTool("slow", Json.obj()) *>
            IO.sleep(200.millis) *> // the 2025-11-25 client opens its GET stream
            stop.timed.map((took, _) => assert(took < 5.seconds, s"took $took"))
        }
      }
    }

    test(s"$name: a running call may finish") {
      for
        started <- Deferred[IO, Unit]
        release <- Deferred[IO, Unit]
        slow = started.complete(()) *> release.get
        result <- serve(server(slow), 20.seconds).allocated.flatMap { (s, stop) =>
          connect(s).use { conn =>
            for
              call     <- conn.callTool("slow", Json.obj()).start
              _        <- started.get
              stopping <- stop.start
              _        <- IO.sleep(500.millis)
              _        <- release.complete(())
              result   <- call.joinWithNever
              _        <- stopping.joinWithNever
            yield result
          }
        }
      yield assertEquals(result.textContent, "finished")
    }

    test(s"$name: a call that does not finish is stopped after the timeout") {
      for
        started <- Deferred[IO, Unit]
        stopped <- Deferred[IO, Unit]
        slow = (started.complete(()) *> IO.never[Unit]).onCancel(stopped.complete(()).void)
        _ <- serve(server(slow), 500.millis).allocated.flatMap { (s, stop) =>
          connect(s).use { conn =>
            conn.callTool("slow", Json.obj()).attempt.start *> started.get *>
              stop.timed.map((took, _) => assert(took < 5.seconds, s"took $took"))
          }
        }
        _ <- stopped.get.timeout(5.seconds)
      yield ()
    }

  test("an open subscriptions/listen stream does not hold up a shutdown") {
    serveHttp(server(IO.unit), 20.seconds).allocated.flatMap { (s, stop) =>
      http(ProtocolPreference.Auto)(s).use { conn =>
        conn.listen(SubscriptionFilter(toolsListChanged = Some(true))).compile.drain.start *>
          IO.sleep(500.millis) *>
          stop.timed.map((took, _) => assert(took < 5.seconds, s"took $took"))
      }
    }
  }
