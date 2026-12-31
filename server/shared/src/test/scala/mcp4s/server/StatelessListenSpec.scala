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
import fs2.{Chunk, Pull, Stream}
import fs2.concurrent.Topic
import io.circe.Json
import io.circe.syntax.*
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given
import mcp4s.server.StatelessHandler.Outcome
import munit.CatsEffectSuite
import org.typelevel.otel4s.trace.Tracer

import scala.concurrent.duration.*

class StatelessListenSpec extends CatsEffectSuite:

  private given Tracer[IO] = Tracer.noop[IO]

  /** A server whose tool list changes whenever `changes` publishes. `live` completes once the
    * handler follows those changes.
    */
  private def server(changes: Topic[IO, ListChange], live: Deferred[IO, Unit]): Server[IO] =
    val base = Server.fromTools[IO](ServerInfo("listen", "1"), Tools.empty[IO])
    new Server[IO]:
      def info: ServerInfo                 = base.info
      def capabilities: ServerCapabilities =
        ServerCapabilities(tools = Some(ToolsCapability(listChanged = Some(true))))
      def listTools                                               = base.listTools
      def callTool(name: String, arguments: Json)                 = base.callTool(name, arguments)
      def listResources                                           = base.listResources
      def listResourceTemplates                                   = base.listResourceTemplates
      def readResource(uri: String)                               = base.readResource(uri)
      def listPrompts                                             = base.listPrompts
      def getPrompt(name: String, arguments: Map[String, String]) =
        base.getPrompt(name, arguments)
      override def listChanges: Stream[IO, ListChange] =
        Stream.resource(changes.subscribeAwait(16)).evalTap(_ => live.complete(())).flatten

  private val listen = JsonRpcRequest(
    RequestId.NumberId(1),
    McpMethod.SubscriptionsListen,
    Some(
      Json.obj(
        "_meta"         -> RequestMeta(McpVersion.Latest, ClientCapabilities()).asJson,
        "notifications" -> SubscriptionFilter(toolsListChanged = Some(true)).asJson
      )
    )
  )

  test("a change made as soon as the listen stream is acknowledged reaches that stream") {
    (Topic[IO, ListChange], Deferred[IO, Unit]).tupled.flatMap { (changes, live) =>
      StatelessHandler[IO](server(changes, live)).use { handler =>
        live.get *> handler.handle(listen, _ => IO.unit).flatMap {
          case Outcome.Listen(_, notifications) =>
            // Take the acknowledgement alone, change the list, and only then read on.
            notifications.pull.uncons1
              .flatMap {
                case Some((ack, rest)) =>
                  Pull.eval(changes.publish1(ListChange.Tools)) >>
                    rest.pull.uncons1.flatMap(next =>
                      Pull.output(Chunk(ack) ++ Chunk.fromOption(next.map(_._1)))
                    )
                case None => Pull.done
              }
              .stream
              .compile
              .toList
              .timeout(5.seconds)
              .map { messages =>
                assertEquals(
                  messages.collect { case n: JsonRpcNotification => n.method },
                  List(McpMethod.SubscriptionsAcknowledged, ListChange.Tools.notificationMethod)
                )
              }
          case other => IO(fail(s"expected a listen stream, got $other"))
        }
      }
    }
  }

  test("a client that stops reading does not hold up the others, and catches up later") {
    (Topic[IO, ListChange], Deferred[IO, Unit], Deferred[IO, Unit]).tupled.flatMap {
      (changes, live, resume) =>
        def subscribe(handler: StatelessHandler[IO]): IO[Stream[IO, String]] =
          handler.handle(listen, _ => IO.unit).flatMap {
            case Outcome.Listen(_, messages) =>
              IO.pure(messages.collect { case n: JsonRpcNotification => n.method })
            case other => IO.raiseError(new Exception(s"expected a listen stream, got $other"))
          }
        StatelessHandler[IO](server(changes, live)).use { handler =>
          for
            _       <- live.get
            stalled <- subscribe(handler)
            open    <- Deferred[IO, Unit]
            late    <- stalled
              .evalTap(_ => open.complete(()) *> resume.get)
              .take(2)
              .compile
              .toList
              .start
            _ <- open.get
            // More changes than are buffered on the way. The limit is only to fail on a hang: on JS all
            // suites share one thread, so each change can take a while.
            _ <- changes.publish1(ListChange.Tools).replicateA_(500).timeout(20.seconds)
            // A change made now still reaches a client that is reading.
            reading <- subscribe(handler)
            _       <- reading
              .evalTap(m =>
                IO.whenA(m == McpMethod.SubscriptionsAcknowledged)(
                  changes.publish1(ListChange.Tools).void
                )
              )
              .take(2)
              .compile
              .drain
              .timeout(20.seconds)
            _       <- resume.complete(())
            methods <- late.joinWithNever.timeout(20.seconds)
          yield assertEquals(
            methods,
            List(McpMethod.SubscriptionsAcknowledged, ListChange.Tools.notificationMethod)
          )
        }
    }
  }
