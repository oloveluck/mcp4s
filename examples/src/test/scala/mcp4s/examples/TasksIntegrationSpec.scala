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

import scala.concurrent.duration.*

import cats.effect.{Deferred, IO, Resource as CatsResource}
import cats.syntax.all.*
import com.comcast.ip4s.port
import io.circe.Json
import mcp4s.client.*
import mcp4s.client.transport.*
import mcp4s.protocol.*
import mcp4s.server.*
import mcp4s.server.transport.*
import munit.CatsEffectSuite
import org.http4s.ember.client.EmberClientBuilder
import org.typelevel.otel4s.trace.Tracer

/** The tasks extension end to end over Streamable HTTP: an mcp4s client calling task-supporting
  * tools of an mcp4s server.
  */
class TasksIntegrationSpec extends CatsEffectSuite:

  given Tracer[IO] = Tracer.noop[IO]

  override val munitIOTimeout: FiniteDuration = 60.seconds

  private def taskTool(name: String)(handler: (Json, ToolContext[IO]) => IO[ToolResult]) =
    Tools.singleWithContext[IO](
      mcp4s.protocol.Tool(
        name,
        None,
        JsonSchema.empty,
        execution = Some(ToolExecution(Some(TaskSupport.Optional)))
      )
    )(handler)

  private def server(gate: Deferred[IO, Unit]): Server[IO] =
    Server.fromTools[IO](
      ServerInfo("tasks-test", "1.0.0"),
      taskTool("wait")((_, _) => gate.get.as(ToolResult.text("waited"))) |+|
        taskTool("ask")((_, ctx) =>
          ctx.elicitation
            .elicit(
              ElicitFormParams("Name?", JsonSchema.obj("name" -> JsonSchema.string("Name")))
            )
            .map(r =>
              ToolResult.text(
                s"Hi ${r.content.flatMap(_.get("name")).flatMap(_.asString).getOrElse("?")}"
              )
            )
        )
    )

  private val client: McpClient[IO] =
    McpClientBuilder[IO]("tasks-client", "1.0.0")
      .withElicitation(
        Elicitations[IO](_ =>
          IO.pure(ElicitResult(ElicitAction.Accept, Some(Map("name" -> Json.fromString("Ada")))))
        )
      )
      .toClient

  private def connected(
      protocol: ProtocolPreference = ProtocolPreference.Auto
  ): CatsResource[IO, (McpConnection[IO], Deferred[IO, Unit])] =
    for
      gate <- CatsResource.eval(Deferred[IO, Unit])
      s    <- HttpTransport.serve[IO](server(gate), HttpConfig(port = port"0"))
      http <- EmberClientBuilder.default[IO].build
      conn <- HttpClientTransport.connect[IO](
        client,
        HttpTransportConfig(s"http://localhost:${s.address.getPort}/mcp", protocol = protocol),
        http
      )
    yield (conn, gate)

  private def created(outcome: ToolCallOutcome): IO[TaskInfo] = outcome match
    case ToolCallOutcome.Created(task) => IO.pure(task)
    case other                         => IO.raiseError(new Exception(s"expected a task: $other"))

  test("a task-supporting tool runs as a task the client awaits") {
    connected().use { (conn, gate) =>
      for
        task    <- conn.tasks.callTool("wait", Json.obj()).flatMap(created)
        working <- conn.tasks.get(task.taskId)
        _       <- gate.complete(())
        result  <- conn.tasks.await(task.taskId, Some(20.millis))
      yield
        assert(conn.tasks.offered)
        assertEquals(working.status, TaskStatus.Working)
        assertEquals(result.textContent, "waited")
    }
  }

  test("await answers the task's input requests with the client's handlers") {
    connected().use { (conn, _) =>
      conn.tasks
        .callTool("ask", Json.obj())
        .flatMap(created)
        .flatMap(t => conn.tasks.await(t.taskId, Some(20.millis)))
        .map(result => assertEquals(result.textContent, "Hi Ada"))
    }
  }

  test("an ordinary call of a task-supporting tool runs inline") {
    connected().use { (conn, _) =>
      conn.callTool("ask", Json.obj()).map(result => assertEquals(result.textContent, "Hi Ada"))
    }
  }

  test("a cancelled task stays cancelled") {
    connected().use { (conn, _) =>
      for
        task  <- conn.tasks.callTool("wait", Json.obj()).flatMap(created)
        _     <- conn.tasks.cancel(task.taskId)
        _     <- conn.tasks.cancel(task.taskId)
        after <- conn.tasks.get(task.taskId)
        await <- conn.tasks.await(task.taskId).attempt
      yield
        assertEquals(after.status, TaskStatus.Cancelled)
        assert(await.isLeft)
    }
  }

  test("a legacy session has no tasks extension") {
    connected(ProtocolPreference.Legacy).use { (conn, _) =>
      conn.tasks.callTool("wait", Json.obj()).attempt.map { result =>
        assert(!conn.tasks.offered)
        assert(result.isLeft)
      }
    }
  }
