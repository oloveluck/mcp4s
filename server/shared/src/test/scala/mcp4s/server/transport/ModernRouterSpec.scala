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

import cats.effect.{IO, Resource as CatsResource}
import cats.syntax.all.*
import io.circe.syntax.*
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given
import mcp4s.server.*
import munit.CatsEffectSuite
import org.typelevel.otel4s.trace.Tracer

class ModernRouterSpec extends CatsEffectSuite:

  given Tracer[IO] = Tracer.noop[IO]

  private val router: CatsResource[IO, ModernRouter[IO]] =
    StatelessHandler[IO](McpServer[IO](ServerInfo("quick", "1.0.0")).toServer)
      .evalMap(ModernRouter[IO](_))

  private def discover(id: Long): JsonRpcRequest =
    JsonRpcRequest(RequestId.NumberId(id), McpMethod.ServerDiscover, None)

  private def cancelled(id: Long): JsonRpcNotification =
    JsonRpcNotification(
      McpMethod.Cancelled,
      Some(CancelledParams(RequestId.NumberId(id)).asJson)
    )

  test("an answered request is forgotten") {
    router.use { r =>
      // `None` means the router does not know the request.
      def remembered(id: Long): IO[Boolean] =
        r.route(discover(id), _ => IO.unit) *>
          r.route(cancelled(id), _ => IO.unit).map(_.isDefined)
      (1L to 5000L).toList.traverse(remembered).map(all => assertEquals(all.count(identity), 0))
    }
  }
