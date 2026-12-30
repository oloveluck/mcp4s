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

import cats.effect.{Deferred, IO}
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given
import mcp4s.server.StatelessHandler.Outcome
import munit.CatsEffectSuite
import org.typelevel.otel4s.trace.Tracer

import scala.concurrent.duration.*

class StatelessTasksSpec extends CatsEffectSuite:

  private given Tracer[IO] = Tracer.noop[IO]

  private val withTasks = TasksExtension.declare(
    ClientCapabilities(elicitation = Some(ElicitationCapability()))
  )
  private val withoutTasks = ClientCapabilities(elicitation = Some(ElicitationCapability()))

  private def tool(name: String, support: TaskSupport)(
      handler: (Json, ToolContext[IO]) => IO[ToolResult]
  ): Tools[IO] =
    Tools.singleWithContext[IO](
      Tool(name, None, JsonSchema.empty, execution = Some(ToolExecution(Some(support))))
    )(handler)

  private val question = InputRequest.Elicit(
    ElicitFormParams("Name?", JsonSchema.obj("name" -> JsonSchema.string("Name")))
  )
  private val alice = Json.obj(
    "action"  -> Json.fromString("accept"),
    "content" -> Json.obj("name" -> Json.fromString("Alice"))
  )
  private def name(answer: Json) =
    answer.hcursor.downField("content").get[String]("name").getOrElse("?")

  /** Tools for the tests; `gate` holds `slow` until it completes. */
  private def server(gate: Deferred[IO, Unit]): Server[IO] =
    Server.fromTools[IO](
      ServerInfo("tasks", "1"),
      tool("slow", TaskSupport.Optional)((_, _) => gate.get.as(ToolResult.text("slow done"))) |+|
        tool("required", TaskSupport.Required)((_, _) => IO.pure(ToolResult.text("ran"))) |+|
        tool("broken", TaskSupport.Optional)((_, _) =>
          IO.raiseError(new RuntimeException("boom"))
        ) |+|
        tool("ask", TaskSupport.Optional)((_, ctx) =>
          ctx.inputs(Map("who" -> question)).map(in => ToolResult.text(s"Hi ${name(in("who"))}"))
        ) |+|
        Tools.startTasksOnRequest(
          tool("ask_first", TaskSupport.Optional)((_, ctx) =>
            for
              in <- ctx.inputs(Map("who" -> question))
              _  <- ctx.startTask
            yield ToolResult.text(s"Later, ${name(in("who"))}")
          )
        ) |+|
        Tools.singleWithContext[IO](Tool("plain", None, JsonSchema.empty))((_, _) =>
          IO.pure(ToolResult.text("plain"))
        )
    )

  private def fixture(body: (StatelessHandler[IO], Deferred[IO, Unit]) => IO[Unit]): IO[Unit] =
    Deferred[IO, Unit].flatMap(gate => StatelessHandler[IO](server(gate)).use(body(_, gate)))

  /** Send a request; the result object, or the JSON-RPC error. */
  private def send(
      handler: StatelessHandler[IO],
      method: String,
      params: Json,
      caps: ClientCapabilities = withTasks
  ): IO[Either[JsonRpcError, Json]] =
    val meta    = Json.obj("_meta" -> RequestMeta(McpVersion.Latest, caps).asJson)
    val request = JsonRpcRequest(RequestId.NumberId(1), method, Some(params.deepMerge(meta)))
    handler.handle(request, _ => IO.unit).flatMap {
      case Outcome.Reply(r: JsonRpcResponse, _)      => IO.pure(Right(r.result))
      case Outcome.Reply(e: JsonRpcErrorResponse, _) => IO.pure(Left(e.error))
      case other                                     => IO.raiseError(new Exception(s"$other"))
    }

  private def call(
      handler: StatelessHandler[IO],
      tool: String,
      caps: ClientCapabilities = withTasks
  ) =
    send(handler, McpMethod.ToolsCall, Json.obj("name" -> Json.fromString(tool)), caps)

  private def taskId(result: Either[JsonRpcError, Json]): IO[String] =
    IO.fromEither(result.leftMap(e => new Exception(e.message)))
      .flatMap(json => IO.fromEither(json.hcursor.get[String]("taskId")))

  private def get(handler: StatelessHandler[IO], id: String): IO[DetailedTask] =
    send(handler, McpMethod.TasksGet, Json.obj("taskId" -> Json.fromString(id))).flatMap(r =>
      IO.fromEither(r.leftMap(e => new Exception(e.message)).flatMap(_.as[DetailedTask]))
    )

  /** Poll until the task leaves `working`/`input_required`, or reaches `status`. */
  private def await(
      handler: StatelessHandler[IO],
      id: String,
      status: TaskStatus = TaskStatus.Completed
  ): IO[DetailedTask] =
    get(handler, id)
      .flatMap(t =>
        if t.status == status || t.task.isTerminal then IO.pure(t)
        else IO.sleep(10.millis) *> await(handler, id, status)
      )
      .timeout(5.seconds)

  test("discover offers the tasks extension instead of the tasks capability") {
    fixture { (handler, _) =>
      IO {
        val caps = handler.discover.capabilities
        assert(TasksExtension.offeredBy(caps))
        assertEquals(caps.tasks, None)
      }
    }
  }

  test("a task-supporting tool answers with a task that completes in the background") {
    fixture { (handler, gate) =>
      for
        created <- call(handler, "slow")
        json    <- IO.fromEither(created.leftMap(e => new Exception(e.message)))
        _ = assertEquals(json.hcursor.get[String](ResultType.Field), Right("task"))
        _ = assert(json.hcursor.downField("ttlMs").succeeded, "ttlMs is always present")
        id      <- taskId(created)
        working <- get(handler, id)
        _ = assertEquals(working.status, TaskStatus.Working)
        _    <- gate.complete(())
        done <- await(handler, id)
      yield
        assertEquals(done.status, TaskStatus.Completed)
        assertEquals(done.toolResult.flatMap(_.toOption), Some(ToolResult.text("slow done")))
    }
  }

  test("a refused call leaves no task behind") {
    val config = StatelessConfig(maxTasks = 1)
    Deferred[IO, Unit].flatMap(gate =>
      StatelessHandler[IO](server(gate), config).use { handler =>
        val bad = Json.obj("name" -> "slow".asJson, "requestState" -> "forged".asJson)
        for
          refused <- send(handler, McpMethod.ToolsCall, bad)
          _ = assertEquals(refused.leftMap(_.code), Left(JsonRpcErrorCode.InvalidParams))
          accepted <- call(handler, "slow")
        yield assert(accepted.isRight, s"$accepted")
      }
    )
  }

  test("a task asks for input through tasks/get and takes the answer from tasks/update") {
    fixture { (handler, _) =>
      for
        id      <- call(handler, "ask").flatMap(taskId)
        waiting <- await(handler, id, TaskStatus.InputRequired)
        keys = waiting.inputRequests.getOrElse(Map.empty).keySet
        _    = assertEquals(waiting.status, TaskStatus.InputRequired)
        _    = assertEquals(keys, Set("who"))
        // Unknown keys are ignored; the real answer completes the task.
        ack <- send(
          handler,
          McpMethod.TasksUpdate,
          Json.obj(
            "taskId"         -> Json.fromString(id),
            "inputResponses" -> Json.obj("who" -> alice, "nobody" -> alice)
          )
        )
        done <- await(handler, id)
      yield
        assertEquals(ack.map(_.hcursor.get[String](ResultType.Field)), Right(Right("complete")))
        assertEquals(done.toolResult.flatMap(_.toOption), Some(ToolResult.text("Hi Alice")))
    }
  }

  test("a handler that fails ends the task failed with the error") {
    fixture { (handler, _) =>
      call(handler, "broken").flatMap(taskId).flatMap(await(handler, _)).map { t =>
        assertEquals(t.status, TaskStatus.Failed)
        assertEquals(t.error.map(_.code), Some(JsonRpcErrorCode.InternalError))
        assertEquals(t.result, None)
      }
    }
  }

  test("cancel stops a running task and is idempotent; unknown tasks are invalid params") {
    fixture { (handler, _) =>
      for
        id <- call(handler, "slow").flatMap(taskId)
        params = Json.obj("taskId" -> Json.fromString(id))
        first   <- send(handler, McpMethod.TasksCancel, params)
        second  <- send(handler, McpMethod.TasksCancel, params)
        task    <- get(handler, id)
        unknown <- send(handler, McpMethod.TasksGet, Json.obj("taskId" -> Json.fromString("x")))
      yield
        assert(first.isRight && second.isRight)
        assertEquals(task.status, TaskStatus.Cancelled)
        assertEquals(unknown.leftMap(_.code), Left(JsonRpcErrorCode.InvalidParams))
    }
  }

  test("without the extension: optional tools run inline, required tools and tasks/* refuse") {
    fixture { (handler, gate) =>
      for
        _       <- gate.complete(())
        inline  <- call(handler, "slow", withoutTasks)
        refused <- call(handler, "required", withoutTasks)
        getTask <- send(
          handler,
          McpMethod.TasksGet,
          Json.obj("taskId" -> Json.fromString("x")),
          withoutTasks
        )
        plain <- call(handler, "plain")
      yield
        assertEquals(inline.map(_.hcursor.get[String](ResultType.Field)), Right(Right("complete")))
        assertEquals(
          refused.leftMap(_.code),
          Left(JsonRpcErrorCode.MissingRequiredClientCapability)
        )
        assert(
          refused.left.toOption
            .flatMap(_.data)
            .exists(
              _.hcursor
                .downField("requiredCapabilities")
                .downField("extensions")
                .downField(TasksExtension.Id)
                .succeeded
            ),
          refused.toString
        )
        assertEquals(
          getTask.leftMap(_.code),
          Left(JsonRpcErrorCode.MissingRequiredClientCapability)
        )
        assertEquals(plain.map(_.hcursor.get[String](ResultType.Field)), Right(Right("complete")))
    }
  }

  test("a tool whose task starts on request gathers input first, then becomes a task") {
    fixture { (handler, _) =>
      for
        round1 <- call(handler, "ask_first").flatMap(r =>
          IO.fromEither(r.leftMap(e => new Exception(e.message)))
        )
        _ = assertEquals(round1.hcursor.get[String](ResultType.Field), Right("input_required"))
        state  <- IO.fromEither(round1.hcursor.get[String]("requestState"))
        round2 <- send(
          handler,
          McpMethod.ToolsCall,
          Json.obj(
            "name"           -> Json.fromString("ask_first"),
            "inputResponses" -> Json.obj("who" -> alice),
            "requestState"   -> Json.fromString(state)
          )
        )
        json <- IO.fromEither(round2.leftMap(e => new Exception(e.message)))
        _ = assertEquals(json.hcursor.get[String](ResultType.Field), Right("task"))
        _ = assert(!json.hcursor.downField("requestState").succeeded)
        done <- taskId(round2).flatMap(await(handler, _))
      yield assertEquals(done.toolResult.flatMap(_.toOption), Some(ToolResult.text("Later, Alice")))
    }
  }
