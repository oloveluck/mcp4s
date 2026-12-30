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
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given
import mcp4s.server.*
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
      Tools.singleWithContext[IO](Tool("wait", None, JsonSchema.obj(Map.empty, Nil))) {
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
