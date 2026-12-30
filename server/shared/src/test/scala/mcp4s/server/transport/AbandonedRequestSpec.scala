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

import cats.effect.{Deferred, IO}
import io.circe.Json
import io.circe.syntax.*
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given
import mcp4s.server.*
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.*
import org.http4s.implicits.*
import org.typelevel.otel4s.trace.Tracer

import scala.concurrent.duration.*

class AbandonedRequestSpec extends CatsEffectSuite:

  given Tracer[IO] = Tracer.noop[IO]

  test("a stateless request abandoned before it answers stops its handler") {
    for
      started <- Deferred[IO, Unit]
      stopped <- Deferred[IO, Unit]
      server = Server.fromTools[IO](
        ServerInfo("test", "1.0.0"),
        Tools.single[IO](Tool("hang", None, JsonSchema.obj(Map.empty, Nil))) { _ =>
          (started.complete(()) *> IO.never[ToolResult]).onCancel(stopped.complete(()).void)
        }
      )
      meta    = RequestMeta(McpVersion.Latest, ClientCapabilities(), None).asJson
      request = Request[IO](Method.POST, uri"http://localhost/mcp")
        .withEntity(
          JsonRpcRequest(
            RequestId.NumberId(1),
            McpMethod.ToolsCall,
            Some(Json.obj("name" -> "hang".asJson, "_meta" -> meta))
          ).asJson
        )
        .putHeaders(
          "Accept"                   -> "application/json, text/event-stream",
          McpHeaders.ProtocolVersion -> McpVersion.Latest,
          McpHeaders.Method          -> McpMethod.ToolsCall,
          McpHeaders.Name            -> "hang"
        )
      _ <- HttpTransport.routes[IO](server).use { routes =>
        for
          call <- routes.orNotFound.run(request).start
          _    <- started.get.timeout(3.seconds)
          _    <- call.cancel
          _    <- stopped.get.timeout(3.seconds)
        yield ()
      }
    yield ()
  }
