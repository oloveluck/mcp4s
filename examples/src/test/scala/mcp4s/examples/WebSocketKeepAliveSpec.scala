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

import cats.effect.{IO, Resource}
import com.comcast.ip4s.*
import fs2.io.net.SocketOption
import io.circe.Json
import mcp4s.client.*
import mcp4s.client.transport.*
import mcp4s.protocol.*
import mcp4s.server.McpServer
import mcp4s.server.dsl.{Tool as ToolDsl, *}
import mcp4s.server.transport.*
import munit.CatsEffectSuite
import org.http4s.ember.server.EmberServerBuilder
import org.typelevel.otel4s.trace.Tracer

import scala.concurrent.duration.*

/** Servers and proxies close connections that carry nothing. The server's pings prevent that. */
class WebSocketKeepAliveSpec extends CatsEffectSuite:

  given Tracer[IO] = Tracer.noop[IO]

  private val server = McpServer[IO](ServerInfo("idle", "1.0.0"))
    .withTools(ToolDsl("slow").handle[IO](_ => IO.sleep(3.seconds).as(ok("finished"))))
    .toServer

  /** A connection through an HTTP server that closes sockets after a second without traffic. */
  private val connection: Resource[IO, McpConnection[IO]] =
    val config = WebSocketConfig(keepAliveInterval = 300.millis)
    EmberServerBuilder
      .default[IO]
      .withHost(host"localhost")
      .withPort(port"0")
      .withAdditionalSocketOptions(List(SocketOption.noDelay(true)))
      .withIdleTimeout(1.second)
      .withShutdownTimeout(1.second)
      .withHttpWebSocketApp(WebSocketTransport.routes[IO](server, _, config).orNotFound)
      .build
      .flatMap { s =>
        WebSocketClientTransport.connect[IO](
          McpClient.from[IO](ClientInfo("idle-client", "1.0.0")),
          WebSocketTransportConfig[IO](s"ws://localhost:${s.address.getPort}/ws")
        )
      }

  test("a tool may take longer than connections may be idle") {
    connection.use(_.callTool("slow", Json.obj())).map(r => assertEquals(r.textContent, "finished"))
  }

  test("a connection survives a time without requests") {
    connection.use(c => IO.sleep(3.seconds) *> c.ping)
  }
