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

package mcp4s.client.transport

import scala.concurrent.duration.*

import cats.effect.{IO, Ref, Resource as CatsResource}
import cats.syntax.all.*
import fs2.Stream
import io.circe.Json
import io.circe.syntax.*
import mcp4s.client.*
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given
import mcp4s.transport.Timeouts
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.ServerSentEvent.EventId
import org.http4s.circe.*
import org.http4s.client.Client
import org.http4s.headers.`Content-Type`
import org.typelevel.ci.CIString
import org.typelevel.otel4s.trace.Tracer

/** What the client does when a response stream ends before the response. */
class LostReplySpec extends CatsEffectSuite:

  given Tracer[IO] = Tracer.noop[IO]

  override val munitIOTimeout: FiniteDuration = 10.seconds

  private def sse(events: Stream[IO, ServerSentEvent]): Response[IO] =
    Response[IO]().withEntity(events).withContentType(`Content-Type`(MediaType.`text/event-stream`))

  private def event(id: String, data: String = "", retry: Option[FiniteDuration] = None) =
    ServerSentEvent(data = Some(data), id = Some(EventId(id)), retry = retry)

  private def result(id: RequestId, text: String): Json =
    val message: JsonRpcMessage =
      JsonRpcResponse(id, ToolResult(List(TextContent(text))).asJson)
    message.asJson

  private val initialized = InitializeResult(
    McpVersion.LatestLegacy,
    ServerCapabilities(tools = Some(ToolsCapability())),
    ServerInfo("s", "1")
  ).asJson

  private val discovered = DiscoverResult(
    McpVersion.Modern,
    ServerCapabilities(tools = Some(ToolsCapability())),
    serverInfo = Some(ServerInfo("s", "1"))
  ).asJson

  /** A connection to a server that answers calls and subscriptions with `onRequest`, and GET
    * requests that resume after an event with `onResume`.
    */
  private def connect(protocol: ProtocolPreference)(
      onRequest: JsonRpcRequest => Response[IO],
      onResume: String => IO[Response[IO]] = _ => IO.pure(Response[IO](Status.Conflict))
  ): CatsResource[IO, McpConnection[IO]] =
    val app = HttpApp[IO] { req =>
      req.method match
        case Method.GET =>
          req.headers.get(CIString("Last-Event-ID")) match
            case Some(id) => onResume(id.head.value)
            case None     => IO.pure(Response[IO](Status.MethodNotAllowed))
        case _ =>
          req.as[Json].flatMap(_.as[JsonRpcMessage].liftTo[IO]).map {
            case JsonRpcRequest(id, McpMethod.Initialize, _) =>
              Response[IO]().withEntity((JsonRpcResponse(id, initialized): JsonRpcMessage).asJson)
            case JsonRpcRequest(id, McpMethod.ServerDiscover, _) =>
              Response[IO]().withEntity((JsonRpcResponse(id, discovered): JsonRpcMessage).asJson)
            case r: JsonRpcRequest => onRequest(r)
            case _                 => Response[IO](Status.Accepted)
          }
    }
    HttpClientTransport.connect[IO](
      McpClient.from[IO](ClientInfo("c", "1")),
      HttpTransportConfig("http://localhost/mcp", timeouts = Timeouts(1.hour), protocol = protocol),
      // Unlike `Client.fromHttpApp`, passes on the error of a body that breaks.
      Client[IO](req => CatsResource.eval(app(req)))
    )

  private def isLost(outcome: Either[Throwable, Any]): Unit =
    assert(clue(outcome).left.exists(_.getMessage.contains("before it answered")))

  for protocol <- List(ProtocolPreference.Legacy, ProtocolPreference.Auto) do
    test(s"a call whose response is cut off fails at once ($protocol)") {
      connect(protocol)(_ => sse(Stream.empty)).use(_.callTool("t", Json.obj()).attempt.map(isLost))
    }

    test(s"a call whose response stream breaks fails at once ($protocol)") {
      val broken =
        Stream.emit(event("1")) ++ Stream.raiseError[IO](new java.io.IOException("reset"))
      connect(protocol)(_ => sse(broken)).use(_.callTool("t", Json.obj()).attempt.map(isLost))
    }

  test("a subscription that is cut off ends with an error") {
    connect(ProtocolPreference.Auto)(_ => sse(Stream.empty))
      .use(_.listen(SubscriptionFilter()).compile.drain.attempt.map(isLost))
  }

  test("a response stream the server closes early is resumed after its last event") {
    for
      call    <- Ref.of[IO, Option[RequestId]](None)
      resumed <- Ref.of[IO, List[String]](Nil)
      onResume = (last: String) =>
        resumed.updateAndGet(_ :+ last).flatMap { all =>
          if all.size < 2 then IO.pure(sse(Stream.emit(event("b", retry = Some(1.milli)))))
          else call.get.map(id => sse(Stream.emit(event("c", result(id.get, "done").noSpaces))))
        }
      text <- connect(ProtocolPreference.Legacy)(
        r => sse(Stream.exec(call.set(Some(r.id))) ++ Stream.emit(event("a"))),
        onResume
      ).use(_.callTool("t", Json.obj()))
      seen <- resumed.get
    yield
      assertEquals(text.textContent, "done")
      assertEquals(seen, List("a", "b"))
  }
