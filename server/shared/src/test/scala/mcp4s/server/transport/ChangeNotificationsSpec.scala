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

import cats.effect.{IO, Ref}
import cats.syntax.all.*
import fs2.Stream
import fs2.concurrent.Topic
import io.circe.Json
import mcp4s.protocol.*
import mcp4s.server.*
import mcp4s.server.dsl.{Resource, *}
import munit.CatsEffectSuite
import org.typelevel.otel4s.trace.Tracer

import scala.concurrent.duration.*

/** Change notifications of session-based revisions, in the presence of slow clients and failures.
  */
class ChangeNotificationsSpec extends CatsEffectSuite:

  given Tracer[IO] = Tracer.noop[IO]

  private val uri = "file:///watched"

  private def watched(changes: Stream[IO, Unit]): Server[IO] =
    McpServer[IO](ServerInfo("test", "1.0.0"))
      .withResources(
        Resource.subscribable[IO](uri, "Watched", changes)(u => IO.pure(text(u, "content")))
      )
      .toServer

  private def request(id: Long, method: String, params: Json) =
    JsonRpcRequest(RequestId.NumberId(id), method, Some(params))

  private def subscribed(server: Server[IO], config: SessionConfig = SessionConfig.default) =
    HttpSession.create[IO](server, config).flatTap { session =>
      session.handle(
        request(
          1,
          "initialize",
          Json.obj(
            "protocolVersion" -> Json.fromString("2025-11-25"),
            "capabilities"    -> Json.obj(),
            "clientInfo"      ->
              Json.obj("name" -> Json.fromString("c"), "version" -> Json.fromString("1"))
          )
        )
      ) *> session.handle(JsonRpcNotification("notifications/initialized", None)) *>
        session.handle(request(2, "resources/subscribe", Json.obj("uri" -> Json.fromString(uri))))
    }

  test("a client that stopped reading does not hold up the changes of others") {
    Topic[IO, Unit].flatMap { topic =>
      val server = watched(topic.subscribe(1))
      subscribed(server, SessionConfig(maxQueueSize = 1)).flatMap { stalled =>
        stalled.standaloneStream.surround {
          topic.subscribers.find(_ > 0).compile.drain *>
            topic.publish1(()).replicateA_(50).timeoutAndForget(5.seconds)
        }
      }
    }
  }

  test("changes go on after the stream of changes failed") {
    Ref
      .of[IO, Int](0)
      .flatMap { runs =>
        val failsOnce = Stream.eval(runs.getAndUpdate(_ + 1)).flatMap {
          case 0 => Stream.sleep_[IO](200.millis) ++ Stream.raiseError[IO](new Exception("lost"))
          case _ => Stream.awakeEvery[IO](100.millis).void
        }
        subscribed(watched(failsOnce)).flatMap { session =>
          session.standaloneStream.use(
            _.traverse(_.messages.head.compile.lastOrError.timeoutAndForget(10.seconds))
          )
        }
      }
      .map {
        case Some(n: JsonRpcNotification) =>
          assertEquals(n.method, "notifications/resources/updated")
        case other => fail(s"unexpected: $other")
      }
  }
