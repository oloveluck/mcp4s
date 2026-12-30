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

import cats.effect.{IO, Ref, Resource as CatsResource}
import cats.syntax.all.*
import com.comcast.ip4s.port
import fs2.Stream
import fs2.concurrent.Topic
import io.circe.Json
import io.circe.parser.parse
import io.circe.syntax.*
import mcp4s.client.*
import mcp4s.client.transport.*
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given
import mcp4s.server.*
import mcp4s.server.transport.*
import munit.CatsEffectSuite
import org.http4s.{Header, Method, Request, Status, Uri}
import org.http4s.circe.*
import org.http4s.client.Client
import org.http4s.ember.client.EmberClientBuilder
import org.typelevel.ci.CIString
import org.typelevel.otel4s.trace.Tracer

/** MCP 2026-07-28 end to end: an mcp4s client and server speaking the stateless protocol, the
  * fallback to an initialize session, and the wire rules a stateless HTTP server enforces.
  */
class StatelessIntegrationSpec extends CatsEffectSuite:

  given Tracer[IO] = Tracer.noop[IO]

  import mcp4s.server.dsl.*

  override val munitIOTimeout: FiniteDuration = 60.seconds

  // === Fixtures ===

  private def form(message: String, field: String): ElicitFormParams =
    ElicitFormParams(message, JsonSchema.obj(field -> JsonSchema.string(field)).required(field))

  val tools: Tools[IO] =
    Tool("echo").handle[IO](_ => IO.pure(ok("echoed"))) |+|
      Tool("interview").handleWith[IO] { (_, ctx) =>
        // Two rounds: an elicitation, then a sampling request that uses its answer.
        for
          named <- ctx.elicitation.elicit(form("Name?", "name"))
          name = named.content.flatMap(_.get("name")).flatMap(_.asString).getOrElse("?")
          sampled <- ctx.sampling.createMessage(
            CreateMessageParams(List(SamplingMessage(Role.User, SamplingTextContent(name))), 10)
          )
          roots <- ctx.listRoots
        yield
          val reply = sampled.content match
            case SamplingTextContent(t) => t
            case _                      => "?"
          ok(s"$name/$reply/${roots.roots.map(_.uri).mkString(",")}")
      } |+|
      Tool("chatty").handleWith[IO] { (_, ctx) =>
        ctx.log(LogLevel.Debug, "debug") *> ctx.log(LogLevel.Error, "error").as(ok("done"))
      } |+|
      Tool("count").handleWith[IO] { (_, ctx) =>
        (1 to 3).toList.traverse_(i => ctx.progress(i.toDouble, Some(3))).as(ok("counted"))
      }

  val prompts: Prompts[IO] =
    Prompt("personal").handleWith[IO] { (_, ctx) =>
      ctx
        .inputs(Map("ctx" -> InputRequest.Elicit(form("Context?", "context"))))
        .map { in =>
          val context = in("ctx").hcursor.downField("content").get[String]("context").getOrElse("?")
          messages("personal")(user(s"context=$context"))
        }
    }

  /** The declarative server, plus a list-change feed driven by `changes`. */
  def server(changes: Topic[IO, ListChange]): Server[IO] =
    val base =
      Server.from[IO](ServerInfo("stateless-test", "1.0.0"), tools, Resources.empty, prompts)
    new Server[IO]:
      def info         = base.info
      def capabilities =
        base.capabilities.copy(tools = Some(ToolsCapability(listChanged = Some(true))))
      def listTools                                                            = base.listTools
      def callTool(n: String, a: Json)                                         = base.callTool(n, a)
      override def callToolWithContext(n: String, a: Json, c: ToolContext[IO]) =
        base.callToolWithContext(n, a, c)
      def listResources                                = base.listResources
      def listResourceTemplates                        = base.listResourceTemplates
      def readResource(uri: String)                    = base.readResource(uri)
      def listPrompts                                  = base.listPrompts
      def getPrompt(n: String, a: Map[String, String]) = base.getPrompt(n, a)
      override def getPromptWithContext(n: String, a: Map[String, String], c: ToolContext[IO]) =
        base.getPromptWithContext(n, a, c)
      override def listChanges = changes.subscribe(16)

  def cooperative(seen: Ref[IO, List[ServerNotification]]): McpClient[IO] =
    McpClientBuilder[IO]("stateless-client", "1.0.0")
      .withRoots(Roots[IO]("file:///work", "Work"))
      .withSampling(Samplings[IO] { p =>
        val asked = p.messages.headOption.map(_.content) match
          case Some(SamplingTextContent(t)) => t
          case _                            => ""
        IO.pure(CreateMessageResult(Role.Assistant, SamplingTextContent(s"hi $asked"), "m"))
      })
      .withElicitation(Elicitations[IO] {
        case f: ElicitFormParams =>
          val field = f.requestedSchema.properties.flatMap(_.keys.headOption).getOrElse("x")
          IO.pure(ElicitResult(ElicitAction.Accept, Some(Map(field -> Json.fromString("Ada")))))
        case _ => IO.pure(ElicitResult(ElicitAction.Decline))
      })
      .withNotifications(Notifications[IO] { case n => seen.update(_ :+ n) })
      .toClient

  val httpClient: CatsResource[IO, Client[IO]] = EmberClientBuilder.default[IO].build

  def serve(server: Server[IO]) = HttpTransport.serve[IO](server, HttpConfig(port = port"0"))

  def url(s: org.http4s.server.Server): String = s"http://localhost:${s.address.getPort}/mcp"

  /** A served test server and a connection to it with `client` and `protocol`. */
  def connected(
      client: Ref[IO, List[ServerNotification]] => McpClient[IO] = cooperative,
      protocol: ProtocolPreference = ProtocolPreference.Auto
  ): CatsResource[
    IO,
    (McpConnection[IO], Topic[IO, ListChange], Ref[IO, List[ServerNotification]])
  ] =
    for
      changes <- CatsResource.eval(Topic[IO, ListChange])
      seen    <- CatsResource.eval(Ref.of[IO, List[ServerNotification]](Nil))
      s       <- serve(server(changes))
      http    <- httpClient
      conn    <- HttpClientTransport.connect[IO](
        client(seen),
        HttpTransportConfig(url(s), protocol = protocol),
        http
      )
    yield (conn, changes, seen)

  // === Era selection ===

  test("Auto speaks 2026-07-28 to a server that offers it") {
    connected().use { (conn, _, _) =>
      conn.callTool("echo", Json.obj()).map { result =>
        assert(conn.isStateless)
        assertEquals(conn.protocolVersion, McpVersion.Latest)
        assertEquals(conn.serverInfo.name, "stateless-test")
        assertEquals(result.textContent, "echoed")
      }
    }
  }

  test("Legacy opens an initialize session with the same server") {
    connected(protocol = ProtocolPreference.Legacy).use { (conn, _, _) =>
      conn.callTool("echo", Json.obj()).map { result =>
        assert(!conn.isStateless)
        assertEquals(conn.protocolVersion, McpVersion.LatestLegacy)
        assertEquals(result.textContent, "echoed")
      }
    }
  }

  test("Auto falls back to initialize when the server rejects server/discover") {
    // A server that predates 2026-07-28: discover is an unknown method.
    val legacyOnly = (routes: org.http4s.HttpRoutes[IO]) =>
      org.http4s.HttpRoutes.of[IO] { req =>
        req.bodyText.compile.string.flatMap { body =>
          val isDiscover =
            parse(body).toOption
              .flatMap(_.hcursor.get[String]("method").toOption)
              .contains(McpMethod.ServerDiscover)
          if isDiscover then
            org.http4s
              .Response[IO](Status.NotFound)
              .withEntity(
                JsonRpcErrorResponse(
                  RequestId.NullId,
                  JsonRpcError.methodNotFound("server/discover")
                ).asJson
              )
              .pure[IO]
          else routes.run(req.withEntity(body)).getOrElse(org.http4s.Response[IO](Status.NotFound))
        }
      }
    val resource =
      for
        changes <- CatsResource.eval(Topic[IO, ListChange])
        routes  <- HttpTransport.routes[IO](server(changes))
        s       <- org.http4s.ember.server.EmberServerBuilder
          .default[IO]
          .withPort(port"0")
          .withHttpApp(org.http4s.server.Router("/" -> legacyOnly(routes)).orNotFound)
          .build
        http <- httpClient
        seen <- CatsResource.eval(Ref.of[IO, List[ServerNotification]](Nil))
        conn <- HttpClientTransport
          .connect[IO](cooperative(seen), HttpTransportConfig(url(s)), http)
      yield conn
    resource.use { conn =>
      conn.callTool("echo", Json.obj()).map { result =>
        assert(!conn.isStateless)
        assertEquals(result.textContent, "echoed")
      }
    }
  }

  // === Multi round-trip requests ===

  test("input-required rounds are answered with the client's handlers and retried") {
    connected().use { (conn, _, _) =>
      conn.callTool("interview", Json.obj()).map { result =>
        assertEquals(result.textContent, "Ada/hi Ada/file:///work")
      }
    }
  }

  test("prompts can ask for input too") {
    connected().use { (conn, _, _) =>
      conn.getPrompt("personal", Json.obj()).map { result =>
        assertEquals(
          result.messages.map(_.content),
          List(textContent("context=Ada"))
        )
      }
    }
  }

  test("a client without the capability gets -32021 instead of a request it cannot answer") {
    val bare =
      (_: Ref[IO, List[ServerNotification]]) => McpClientBuilder[IO]("bare", "1.0.0").toClient
    connected(bare).use { (conn, _, _) =>
      conn.callTool("interview", Json.obj()).attempt.map {
        case Left(McpError.MissingRequiredClientCapability(required)) =>
          assert(required.elicitation.isDefined)
        case other => fail(s"expected MissingRequiredClientCapability, got $other")
      }
    }
  }

  // === Per-request logging and progress ===

  test("logs are sent only at or above the level carried in _meta") {
    connected().use { (conn, _, seen) =>
      def logs = seen.get.map(_.collect { case ServerNotification.Log(m) => m.level })
      for
        _ <- conn.callTool("chatty", Json.obj())
        _ <- conn.setLogLevel(LogLevel.Error)
        _ <- conn.callTool("chatty", Json.obj())
        // Notifications are handled in order, but may still be on their way when a call returns. A
        // log from the first call would come before this one.
        received <- logs.iterateUntil(_.nonEmpty).timeout(5.seconds)
      yield assertEquals(received, List(LogLevel.Error))
    }
  }

  test("progress notifications reach the caller of each concurrent call") {
    connected().use { (conn, _, _) =>
      (1 to 10).toList
        .parTraverse { _ =>
          Ref.of[IO, Int](0).flatMap { n =>
            conn.callTool("count", Json.obj(), _ => n.update(_ + 1)) *> n.get
          }
        }
        .map(counts => assertEquals(counts, List.fill(10)(3)))
    }
  }

  // === subscriptions/listen ===

  test("listen streams the list changes its filter asks for") {
    connected().use { (conn, changes, _) =>
      val received = conn
        .listen(SubscriptionFilter(toolsListChanged = Some(true)))
        .take(1)
        .compile
        .lastOrError
      // The subscription is live once acknowledged; keep announcing until it hears one.
      val announce = (IO.sleep(50.millis) *> changes.publish1(ListChange.Tools)).foreverM
      IO.race(received, announce).map {
        case Left(n)  => assertEquals(n, ServerNotification.ToolsListChanged)
        case Right(_) => fail("announcer finished first")
      }
    }
  }

  test("listen is not available on a session") {
    connected(protocol = ProtocolPreference.Legacy).use { (conn, _, _) =>
      conn.listen(SubscriptionFilter()).compile.drain.attempt.map(r => assert(r.isLeft))
    }
  }

  // === Wire rules of a stateless HTTP server ===

  private def modernMeta(version: String = McpVersion.Latest): Json =
    RequestMeta(version, ClientCapabilities(), Some(ClientInfo("raw", "1"))).asJson

  private def postRaw(
      method: String,
      params: Json,
      headers: List[(String, String)]
  ): IO[(Status, Json)] =
    (changesTopic, httpClient).tupled.flatMap((t, c) => serve(server(t)).map(s => (c, s))).use {
      (client, s) =>
        val body = JsonRpcRequest(RequestId.NumberId(1), method, Some(params)).asJson
        val req  = Request[IO](Method.POST, Uri.unsafeFromString(url(s)))
          .withEntity(body)
          .putHeaders(Header.Raw(CIString("Accept"), "application/json, text/event-stream"))
          .putHeaders(headers.map((k, v) => Header.Raw(CIString(k), v): Header.ToRaw)*)
        client.run(req).use(resp => resp.as[Json].map(resp.status -> _))
    }

  private val changesTopic = CatsResource.eval(Topic[IO, ListChange])

  private def standard(method: String, version: String = McpVersion.Latest) =
    List(McpHeaders.Method -> method, McpHeaders.ProtocolVersion -> version)

  private def code(json: Json): Option[Int] =
    json.hcursor.downField("error").get[Int]("code").toOption

  test("server/discover answers with versions, capabilities and server info") {
    postRaw(
      McpMethod.ServerDiscover,
      Json.obj("_meta" -> modernMeta()),
      standard("server/discover")
    )
      .map { (status, json) =>
        assertEquals(status, Status.Ok)
        val result = json.hcursor.downField("result")
        assertEquals(
          result.get[List[String]]("supportedVersions").map(_.contains(McpVersion.Latest)),
          Right(true)
        )
        assertEquals(result.get[String]("resultType"), Right("complete"))
        assert(result.downField("_meta").downField(McpMeta.ServerInfo).succeeded)
      }
  }

  test("a missing Mcp-Method header is a 400 header mismatch") {
    postRaw(
      McpMethod.ToolsList,
      Json.obj("_meta"                -> modernMeta()),
      List(McpHeaders.ProtocolVersion -> McpVersion.Latest)
    ).map { (status, json) =>
      assertEquals(status, Status.BadRequest)
      assertEquals(code(json), Some(JsonRpcErrorCode.HeaderMismatch))
    }
  }

  test("an unsupported version is a 400 naming the supported ones") {
    postRaw(
      McpMethod.ToolsList,
      Json.obj("_meta" -> modernMeta("2099-01-01")),
      standard(McpMethod.ToolsList, "2099-01-01")
    ).map { (status, json) =>
      assertEquals(status, Status.BadRequest)
      assertEquals(code(json), Some(JsonRpcErrorCode.UnsupportedProtocolVersion))
      val supported =
        json.hcursor.downField("error").downField("data").get[List[String]]("supported")
      assertEquals(supported.map(_.contains(McpVersion.Latest)), Right(true))
    }
  }

  test("methods the stateless revision removed are a 404 method-not-found") {
    postRaw(McpMethod.Ping, Json.obj("_meta" -> modernMeta()), standard(McpMethod.Ping)).map {
      (status, json) =>
        assertEquals(status, Status.NotFound)
        assertEquals(code(json), Some(JsonRpcErrorCode.MethodNotFound))
    }
  }

  // === stdio carries both eras ===

  test("stdio answers a stateless request and an initialize session on one pipe") {
    val lines = List(
      JsonRpcRequest(
        RequestId.NumberId(1),
        McpMethod.ToolsCall,
        Some(Json.obj("name" -> "echo".asJson, "arguments" -> Json.obj(), "_meta" -> modernMeta()))
      ),
      JsonRpcRequest(
        RequestId.NumberId(2),
        McpMethod.Initialize,
        Some(
          InitializeParams(
            McpVersion.LatestLegacy,
            ClientCapabilities(),
            ClientInfo("c", "1")
          ).asJson
        )
      )
    ).map(_.asJson.noSpaces + "\n").mkString

    Topic[IO, ListChange].flatMap { t =>
      Ref.of[IO, String]("").flatMap { out =>
        StdioTransport
          .runWith[IO](
            server(t),
            Stream.emit(lines).through(fs2.text.utf8.encode),
            _.through(fs2.text.utf8.decode).evalMap(s => out.update(_ + s))
          ) *> out.get.map { written =>
          val replies = written.linesIterator.flatMap(parse(_).toOption).toList
          val byId    = replies.flatMap(j => j.hcursor.get[Long]("id").toOption.map(_ -> j)).toMap
          val call    = byId(1L).hcursor.downField("result")
          assertEquals(call.get[String]("resultType"), Right("complete"))
          assertEquals(
            byId(2L).hcursor.downField("result").get[String]("protocolVersion"),
            Right(McpVersion.LatestLegacy)
          )
        }
      }
    }
  }
