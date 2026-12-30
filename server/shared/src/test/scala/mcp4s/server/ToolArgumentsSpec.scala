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

package mcp4s.server

import cats.effect.IO
import io.circe.Json
import io.circe.syntax.*
import mcp4s.protocol.*
import mcp4s.schema.Schema
import mcp4s.server.dsl.{Tool as ToolDsl, *}
import munit.CatsEffectSuite

/** Arguments that do not fit are answered with a result, which the model gets to see (SEP-1303). */
class ToolArgumentsSpec extends CatsEffectSuite:

  final case class Point(x: Int, y: Int)
  final case class Move(name: String, to: Point) derives Schema
  final case class Moved(name: String) derives Schema

  private val endpoint = ToolDsl("move").input[Move]
  private val handlers = List(
    "handle"     -> endpoint.handle[IO](_ => IO.pure(ok("moved"))),
    "handleWith" -> endpoint.handleWith[IO]((_, _) => IO.pure(ok("moved"))),
    "stream"     -> endpoint.stream[IO](_ => fs2.Stream.emit(ok("moved"))),
    "streamWith" -> endpoint.streamWith[IO]((_, _) => fs2.Stream.emit(ok("moved"))),
    "typed"      -> endpoint.output[Moved].handle[IO](m => IO.pure(Moved(m.name)))
  )

  private def call(tools: Tools[IO], arguments: Json): IO[ToolResult] =
    McpServer[IO](ServerInfo("test", "1.0.0"))
      .withTools(tools)
      .toServer
      .callTool("move", arguments)

  for (name, tools) <- handlers do
    test(s"$name: wrong arguments name the argument and the problem") {
      call(
        tools,
        Json.obj("name" -> "a".asJson, "to" -> Json.obj("x" -> 1.asJson))
      ).map { result =>
        assertEquals(result.isError, Some(true))
        assertEquals(
          result.textContent,
          "Invalid arguments for tool 'move': to.y: Missing required field"
        )
      }
    }

  test("an error that a handler raises stays a protocol error") {
    val tools = endpoint.handle[IO](_ => IO.raiseError(McpError.InvalidParams("no")))
    call(tools, Json.obj("name" -> "a".asJson, "to" -> Json.obj("x" -> 1.asJson, "y" -> 2.asJson)))
      .intercept[McpError.InvalidParams]
  }
