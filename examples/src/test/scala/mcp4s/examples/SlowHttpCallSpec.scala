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

import cats.effect.IO
import cats.syntax.all.*
import com.comcast.ip4s.port
import io.circe.Json
import mcp4s.client.*
import mcp4s.client.transport.*
import mcp4s.protocol.*
import mcp4s.server.McpServer
import mcp4s.server.dsl.{Tool as ToolDsl, *}
import mcp4s.server.transport.*
import munit.CatsEffectSuite
import org.http4s.ember.client.EmberClientBuilder
import org.typelevel.otel4s.trace.Tracer

import scala.concurrent.duration.*

/** HTTP clients and proxies give up on responses that carry nothing for a while. A slow tool must
  * keep its response alive.
  */
class SlowHttpCallSpec extends CatsEffectSuite:

  given Tracer[IO] = Tracer.noop[IO]

  private val server = McpServer[IO](ServerInfo("slow", "1.0.0"))
    .withTools(
      ToolDsl("silent").handle[IO](_ => IO.sleep(3.seconds).as(ok("finished"))) |+|
        ToolDsl("reporting").handleWith[IO]((_, ctx) =>
          ctx.progress(1, None) *> IO.sleep(3.seconds).as(ok("finished"))
        ) |+|
        ToolDsl("failing").handleWith[IO]((_, _) =>
          IO.sleep(1.second) *> IO.raiseError(McpError.InvalidParams("too late"))
        )
    )
    .toServer

  /** Calls `tool` with an HTTP client that waits a second for the next sign of life. */
  private def call(tool: String, protocol: ProtocolPreference): IO[ToolResult] =
    (for
      s <- HttpTransport.serve[IO](
        server,
        HttpConfig(port = port"0", keepAliveInterval = 300.millis, shutdownTimeout = 1.second)
      )
      http <- EmberClientBuilder
        .default[IO]
        .withTimeout(1.second)
        .withIdleConnectionTime(1500.millis)
        .build
      connection <- HttpClientTransport.connect[IO](
        McpClient.from[IO](ClientInfo("slow-client", "1.0.0")),
        HttpTransportConfig[IO](
          s"http://localhost:${s.address.getPort}/mcp",
          protocol = protocol
        ),
        http
      )
    yield connection).use(_.callTool(tool, Json.obj(), (_: ProgressParams) => IO.unit))

  for
    protocol <- List(ProtocolPreference.Legacy, ProtocolPreference.Stateless())
    tool     <- List("silent", "reporting")
  do
    test(s"$protocol: a $tool tool may take longer than the HTTP client waits") {
      call(tool, protocol).map(r => assertEquals(r.textContent, "finished"))
    }

  test("an error after the response has started still reaches the caller") {
    call("failing", ProtocolPreference.Stateless()).attempt.map {
      case Left(err) => assert(err.getMessage.contains("too late"), err)
      case Right(r)  => assert(r.textContent.contains("too late"), r)
    }
  }
