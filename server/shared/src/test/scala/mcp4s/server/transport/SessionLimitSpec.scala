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

import cats.effect.IO
import io.circe.Json
import io.circe.syntax.*
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given
import mcp4s.server.*
import munit.CatsEffectSuite
import org.http4s.{Method, Request, Response, Status, Uri}
import org.http4s.circe.*
import org.typelevel.otel4s.trace.Tracer

class SessionLimitSpec extends CatsEffectSuite:

  given Tracer[IO] = Tracer.noop[IO]

  private val server =
    Server.from[IO](ServerInfo("s", "1"), Tools.empty[IO], Resources.empty[IO], Prompts.empty[IO])

  private val initialize = JsonRpcRequest(
    RequestId.NumberId(7),
    McpMethod.Initialize,
    Some(
      InitializeParams(McpVersion.LatestLegacy, ClientCapabilities(), ClientInfo("c", "1")).asJson
    )
  ).asJson

  test("a client that gets no session because the server is full is told so") {
    val config = HttpConfig(sessionConfig = SessionConfig(maxSessions = 1))
    HttpTransport.routes[IO](server, config).use { routes =>
      val post: IO[Response[IO]] = routes.orNotFound.run(
        Request[IO](Method.POST, Uri.unsafeFromString("http://localhost/mcp"))
          .withEntity(initialize)
      )
      for
        _    <- post.map(r => assertEquals(r.status, Status.Ok))
        full <- post
        body <- full.as[Json]
      yield
        assertEquals(full.status, Status.ServiceUnavailable)
        assertEquals(body.hcursor.get[Int]("id"), Right(7))
        assert(clue(body.noSpaces).contains("Maximum session limit (1) reached"))
    }
  }
