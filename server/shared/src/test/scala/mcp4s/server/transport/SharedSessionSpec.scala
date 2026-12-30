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

import cats.effect.{Deferred, IO, Resource as CatsResource}
import io.circe.Json
import io.circe.syntax.*
import mcp4s.protocol.{Tool as ToolInfo, *}
import mcp4s.protocol.Codecs.given
import mcp4s.server.*
import mcp4s.server.dsl.{Resource, *}
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.*
import org.http4s.implicits.*
import org.typelevel.ci.CIString
import org.typelevel.otel4s.trace.Tracer

import scala.concurrent.duration.*

/** With `enableSessions = false` every client shares one session. Clients number their requests
  * independently, so two of them using the same id at once must not affect each other.
  */
class SharedSessionSpec extends CatsEffectSuite:

  given Tracer[IO] = Tracer.noop[IO]

  /** `wait` signals that it started, waits to be released, then reports progress as `who`. */
  private def server(started: Map[String, Deferred[IO, Unit]], release: IO[Unit]): Server[IO] =
    Server.fromTools[IO](
      ServerInfo("shared", "1.0.0"),
      Tools.singleWithContext[IO](ToolInfo("wait", None, JsonSchema.obj(Map.empty, Nil))) {
        (args, ctx) =>
          val who = args.hcursor.get[String]("who").getOrElse("")
          started(who).complete(()) *> release *>
            ctx.log(LogLevel.Info, s"log for $who") *>
            IO.pure(ToolResult.text(s"result for $who"))
      }
    )

  private def post(app: HttpApp[IO], message: JsonRpcMessage, sse: Boolean = true): IO[String] =
    val accept = if sse then "application/json, text/event-stream" else "application/json"
    app
      .run(
        Request[IO](Method.POST, uri"http://localhost/mcp")
          .withEntity(message.asJson)
          .putHeaders(Header.Raw(CIString("Accept"), accept))
      )
      .flatMap(_.bodyText.compile.string)

  private def call(who: String): JsonRpcRequest =
    JsonRpcRequest(
      RequestId.NumberId(1),
      McpMethod.ToolsCall,
      Some(Json.obj("name" -> "wait".asJson, "arguments" -> Json.obj("who" -> who.asJson)))
    )

  private def request(method: String, params: Json): JsonRpcRequest =
    JsonRpcRequest(RequestId.NumberId(2), method, Some(params))

  private val initialize: JsonRpcRequest =
    JsonRpcRequest(
      RequestId.NumberId(0),
      McpMethod.Initialize,
      Some(
        InitializeParams(
          McpVersion.LatestLegacy,
          ClientCapabilities(),
          ClientInfo("test", "1.0.0")
        ).asJson
      )
    )

  private def fixture: CatsResource[IO, (HttpApp[IO], String => IO[Unit], IO[Unit])] =
    for
      ada     <- CatsResource.eval(Deferred[IO, Unit])
      bob     <- CatsResource.eval(Deferred[IO, Unit])
      release <- CatsResource.eval(Deferred[IO, Unit])
      started = Map("ada" -> ada, "bob" -> bob)
      routes <- HttpTransport.routes[IO](
        server(started, release.get),
        HttpConfig(enableSessions = false)
      )
      app = routes.orNotFound
      _ <- CatsResource.eval(post(app, initialize))
    yield (app, who => started(who).get, release.complete(()).void)

  test("two clients using the same request id each get their own messages and result") {
    fixture
      .use { (app, started, release) =>
        for
          ada    <- post(app, call("ada")).start
          _      <- started("ada")
          bob    <- post(app, call("bob")).start
          _      <- started("bob")
          _      <- release
          forAda <- ada.joinWithNever
          forBob <- bob.joinWithNever
        yield
          List("ada" -> forAda, "bob" -> forBob).foreach { (who, body) =>
            assert(body.contains(s"log for $who"), s"$who got: $body")
            assert(body.contains(s"result for $who"), s"$who got: $body")
            assert(body.contains("\"id\":1"), s"$who got: $body")
          }
          assert(!forAda.contains("bob"), forAda)
          assert(!forBob.contains("ada"), forBob)
      }
      .timeout(20.seconds)
  }

  test("a client cannot cancel another client's request by reusing its id") {
    fixture
      .use { (app, started, release) =>
        for
          ada <- post(app, call("ada"), sse = false).start
          _   <- started("ada")
          _   <- post(
            app,
            JsonRpcNotification(
              McpMethod.Cancelled,
              Some(CancelledParams(RequestId.NumberId(1)).asJson)
            )
          )
          _      <- release
          forAda <- ada.joinWithNever
        yield assert(forAda.contains("result for ada"), forAda)
      }
      .timeout(20.seconds)
  }

  test("a client cannot silence another client's logs") {
    fixture
      .use { (app, started, release) =>
        for
          _    <- post(app, request("logging/setLevel", Json.obj("level" -> "emergency".asJson)))
          ada  <- post(app, call("ada")).start
          _    <- started("ada")
          _    <- release
          body <- ada.joinWithNever
        yield assert(body.contains("log for ada"), body)
      }
      .timeout(20.seconds)
  }

  test("what needs a session of one's own is neither offered nor served") {
    val watched = McpServer[IO](ServerInfo("watched", "1.0.0"))
      .withResources(
        Resource.subscribable[IO]("file:///a", "A", fs2.Stream.never[IO])(uri =>
          IO.pure(text(uri, "a"))
        )
      )
      .withTools(
        Tool("slow").withTaskSupport(TaskSupport.Optional).handle[IO](_ => IO.pure(ok("done")))
      )
      .toServer
    def isUnsupported(body: String): Boolean =
      body.contains(JsonRpcErrorCode.MethodNotFound.toString)
    HttpTransport
      .routes[IO](watched, HttpConfig(enableSessions = false))
      .use { routes =>
        val app = routes.orNotFound
        for
          init      <- post(app, initialize, sse = false)
          subscribe <- post(app, request("resources/subscribe", Json.obj("uri" -> "a".asJson)))
          tasks     <- post(app, request("tasks/list", Json.obj()))
          get       <- app.run(
            Request[IO](Method.GET, uri"http://localhost/mcp")
              .putHeaders(Header.Raw(CIString("Accept"), "text/event-stream"))
          )
          offered = io.circe.parser
            .parse(init)
            .flatMap(_.hcursor.downField("result").get[ServerCapabilities]("capabilities"))
            .fold(throw _, identity)
        yield
          assertEquals(offered.resources.map(_.subscribe), Some(None))
          assertEquals(offered.tasks.map(_.list), Some(None))
          assertEquals(offered.tasks.map(_.supportsToolCalls), Some(true))
          assert(isUnsupported(subscribe), subscribe)
          assert(isUnsupported(tasks), tasks)
          assertEquals(get.status, Status.MethodNotAllowed)
      }
  }

  test("task ids cannot be guessed") {
    val slow = McpServer[IO](ServerInfo("slow", "1.0.0"))
      .withTools(
        Tool("slow").withTaskSupport(TaskSupport.Optional).handle[IO](_ => IO.pure(ok("done")))
      )
      .toServer
    HttpTransport.routes[IO](slow, HttpConfig(enableSessions = false)).use { routes =>
      val app  = routes.orNotFound
      val call = request(
        McpMethod.ToolsCall,
        Json.obj("name" -> "slow".asJson, "task" -> Json.obj("ttl" -> 60000.asJson))
      )
      for
        _    <- post(app, initialize)
        body <- post(app, call, sse = false)
        id = io.circe.parser
          .parse(body)
          .flatMap(_.hcursor.downField("result").downField("task").get[String]("taskId"))
          .fold(throw _, identity)
      yield assert(java.util.UUID.fromString(id).version == 4, id)
    }
  }
