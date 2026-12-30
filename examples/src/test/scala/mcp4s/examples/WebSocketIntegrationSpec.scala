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

import cats.effect.{Deferred, IO, Ref, Resource}
import cats.syntax.all.*
import com.comcast.ip4s.port
import scala.concurrent.duration.*
import io.circe.Json
import org.typelevel.otel4s.trace.Tracer
import mcp4s.client.*
import mcp4s.protocol.*
import mcp4s.server.*
import mcp4s.server.transport.*
import mcp4s.client.transport.*
import munit.CatsEffectSuite
import org.http4s.{Header, Request, Status, Uri}
import org.http4s.ember.client.EmberClientBuilder

class WebSocketIntegrationSpec extends CatsEffectSuite:

  given Tracer[IO] = Tracer.noop[IO]

  // === Test Server Setup ===

  val testTool: Tool = Tool(
    name = "multiply",
    description = Some("Multiply two numbers"),
    inputSchema = JsonSchema.obj(
      Map(
        "a" -> JsonSchema.number(Some("First number")),
        "b" -> JsonSchema.number(Some("Second number"))
      ),
      List("a", "b")
    )
  )

  val testResource: mcp4s.protocol.Resource = mcp4s.protocol.Resource(
    uri = "file:///ws-test.txt",
    name = "WebSocket Test File",
    mimeType = Some("text/plain")
  )

  val testPrompt: Prompt = Prompt(
    name = "ws-greeting",
    description = Some("WebSocket greeting"),
    arguments = List(PromptArgument("name", Some("Name to greet"), required = true))
  )

  def createTestServer: Server[IO] =
    val tools =
      Tools.single[IO](testTool) { args =>
        val cursor = args.hcursor
        for
          a <- cursor.get[Double]("a").liftTo[IO]
          b <- cursor.get[Double]("b").liftTo[IO]
        yield ToolResult.text(s"${a * b}")
      } |+|
        Tools.singleWithContext[IO](
          Tool("slow_multiply", Some("Multiply with progress"), JsonSchema.empty)
        ) { (args, ctx) =>
          val cursor = args.hcursor
          for
            a <- cursor.get[Double]("a").liftTo[IO]
            b <- cursor.get[Double]("b").liftTo[IO]
            _ <- ctx.progress(0, Some(3))
            _ <- IO.sleep(20.millis)
            _ <- ctx.progress(1, Some(3))
            _ <- IO.sleep(20.millis)
            _ <- ctx.progress(2, Some(3))
            _ <- IO.sleep(20.millis)
            _ <- ctx.progress(3, Some(3))
          yield ToolResult.text(s"${a * b}")
        }
    val resources = Resources.single[IO](testResource)(_ =>
      IO.pure(ResourceContent.text("file:///ws-test.txt", "WebSocket test content"))
    )
    val prompts = Prompts.single[IO](testPrompt) { args =>
      val name = args.getOrElse("name", "World")
      IO.pure(
        GetPromptResult(
          Some("A WebSocket greeting"),
          List(PromptMessage(Role.User, TextContent(s"Hello via WebSocket, $name!")))
        )
      )
    }
    Server.from[IO](ServerInfo("ws-test-server", "1.0.0"), tools, resources, prompts)

  def testClient: McpClient[IO] = McpClient.from[IO](ClientInfo("ws-test-client", "1.0.0"))

  // Use port 0 for random available port
  def wsServerResource: Resource[IO, org.http4s.server.Server] =
    WebSocketTransport.serve[IO](createTestServer, WebSocketConfig(port = port"0"))

  def wsConnectedClient(serverPort: Int): Resource[IO, McpConnection[IO]] =
    WebSocketClientTransport.connect[IO](
      testClient,
      WebSocketTransportConfig[IO](uri = s"ws://localhost:$serverPort/ws")
    )

  // === WebSocket Integration Tests ===

  test("WebSocket: client connects and receives server info") {
    wsServerResource.use: server =>
      val port = server.address.getPort
      wsConnectedClient(port).use: conn =>
        IO {
          assertEquals(conn.serverInfo.name, "ws-test-server")
          assertEquals(conn.serverInfo.version, "1.0.0")
        }
  }

  test("WebSocket: client receives server capabilities") {
    wsServerResource.use: server =>
      val port = server.address.getPort
      wsConnectedClient(port).use: conn =>
        IO {
          assert(conn.serverCapabilities.tools.isDefined)
          assert(conn.serverCapabilities.resources.isDefined)
          assert(conn.serverCapabilities.prompts.isDefined)
        }
  }

  test("WebSocket: client lists tools from server") {
    wsServerResource.use: server =>
      val port = server.address.getPort
      wsConnectedClient(port).use: conn =>
        for tools <- conn.listAllTools
        yield
          assertEquals(tools.length, 2)
          assert(tools.exists(_.name == "multiply"))
  }

  test("WebSocket: client calls tool and receives result") {
    wsServerResource.use: server =>
      val port = server.address.getPort
      wsConnectedClient(port).use: conn =>
        for result <- conn.callTool(
            "multiply",
            Json.obj(
              "a" -> Json.fromDouble(5.0).get,
              "b" -> Json.fromDouble(3.0).get
            )
          )
        yield
          assertEquals(result.isError.getOrElse(false), false)
          assertEquals(result.content.length, 1)
          result.content.head match
            case TextContent(text, _, _) =>
              assertEquals(text, "15.0")
            case _ =>
              fail("Expected text content")
  }

  test("WebSocket: client handles tool error") {
    wsServerResource.use: server =>
      val port = server.address.getPort
      wsConnectedClient(port).use: conn =>
        conn
          .callTool("nonexistent", Json.obj())
          .attempt
          .map: result =>
            assert(result.isLeft)
  }

  test("WebSocket: client lists resources from server") {
    wsServerResource.use: server =>
      val port = server.address.getPort
      wsConnectedClient(port).use: conn =>
        for resources <- conn.listAllResources
        yield
          assertEquals(resources.length, 1)
          assertEquals(resources.head.uri, "file:///ws-test.txt")
  }

  test("WebSocket: client reads resource from server") {
    wsServerResource.use: server =>
      val port = server.address.getPort
      wsConnectedClient(port).use: conn =>
        for content <- conn.readResource("file:///ws-test.txt")
        yield
          assertEquals(content.uri, "file:///ws-test.txt")
          assertEquals(content.text, Some("WebSocket test content"))
  }

  test("WebSocket: client lists prompts from server") {
    wsServerResource.use: server =>
      val port = server.address.getPort
      wsConnectedClient(port).use: conn =>
        for prompts <- conn.listAllPrompts
        yield
          assertEquals(prompts.length, 1)
          assertEquals(prompts.head.name, "ws-greeting")
  }

  test("WebSocket: client gets prompt from server") {
    wsServerResource.use: server =>
      val port = server.address.getPort
      wsConnectedClient(port).use: conn =>
        for result <- conn.getPrompt("ws-greeting", Map("name" -> "WebSocket"))
        yield
          assertEquals(result.description, Some("A WebSocket greeting"))
          assertEquals(result.messages.length, 1)
          result.messages.head.content match
            case TextContent(text, _, _) =>
              assertEquals(text, "Hello via WebSocket, WebSocket!")
            case _ =>
              fail("Expected text content")
  }

  test("WebSocket: client pings server") {
    wsServerResource.use: server =>
      val port = server.address.getPort
      wsConnectedClient(port).use: conn =>
        conn.ping
  }

  test("WebSocket: client calls tool with progress and receives progress notifications") {
    wsServerResource.use: server =>
      val port = server.address.getPort
      wsConnectedClient(port).use: conn =>
        for
          progressUpdates <- Ref.of[IO, List[ProgressParams]](Nil)
          result          <- conn.callTool(
            "slow_multiply",
            Json.obj("a" -> Json.fromDouble(5.0).get, "b" -> Json.fromDouble(3.0).get),
            p => progressUpdates.update(_ :+ p)
          )
          updates <- progressUpdates.get
        yield
          // Verify the tool result
          assertEquals(result.isError.getOrElse(false), false)
          result.content.head match
            case TextContent(text, _, _) => assertEquals(text, "15.0")
            case _                       => fail("Expected text content")

          // Verify progress notifications were received
          assert(updates.nonEmpty, s"Expected progress notifications, got none")
          assertEquals(updates.length, 4)
          assertEquals(updates.head.progress, 0.0)
          assertEquals(updates.last.progress, 3.0)
          assert(updates.forall(_.total == Some(3.0)))
  }

  test("WebSocket: multiple concurrent tool calls") {
    wsServerResource.use: server =>
      val port = server.address.getPort
      wsConnectedClient(port).use: conn =>
        val calls = List(
          conn.callTool("multiply", Json.obj("a" -> Json.fromInt(2), "b" -> Json.fromInt(3))),
          conn.callTool("multiply", Json.obj("a" -> Json.fromInt(4), "b" -> Json.fromInt(5))),
          conn.callTool("multiply", Json.obj("a" -> Json.fromInt(6), "b" -> Json.fromInt(7)))
        )
        import cats.syntax.parallel.*
        for results <- calls.parSequence
        yield
          assertEquals(results.length, 3)
          assert(results.forall(!_.isError.getOrElse(false)))
  }

  test("WebSocket: health endpoint works") {
    wsServerResource.use: server =>
      val port = server.address.getPort
      import org.http4s.ember.client.EmberClientBuilder
      import org.http4s.*
      import org.http4s.circe.*

      EmberClientBuilder
        .default[IO]
        .build
        .use: httpClient =>
          val request = Request[IO](
            method = Method.GET,
            uri = Uri.unsafeFromString(s"http://localhost:$port/health")
          )
          for response <- httpClient.expect[Json](request)
          yield assertEquals(response.hcursor.get[String]("status"), Right("ok"))
  }

  // === Concurrency Tests ===

  test("WebSocket: multiple concurrent clients have isolated state") {
    wsServerResource.use: server =>
      val port = server.address.getPort
      // Connect 3 clients simultaneously
      val client1 = wsConnectedClient(port)
      val client2 = wsConnectedClient(port)
      val client3 = wsConnectedClient(port)

      (client1, client2, client3).tupled.use { case (conn1, conn2, conn3) =>
        for
          // Each client should have received proper server info (proves isolated initialization)
          _ <- IO {
            assertEquals(conn1.serverInfo.name, "ws-test-server")
            assertEquals(conn2.serverInfo.name, "ws-test-server")
            assertEquals(conn3.serverInfo.name, "ws-test-server")
          }
          // Each client can list tools independently
          tools1 <- conn1.listAllTools
          tools2 <- conn2.listAllTools
          tools3 <- conn3.listAllTools
        yield
          assertEquals(tools1.length, 2)
          assertEquals(tools2.length, 2)
          assertEquals(tools3.length, 2)
      }
  }

  test("WebSocket: concurrent requests from different clients don't interfere") {
    wsServerResource.use: server =>
      val port    = server.address.getPort
      val client1 = wsConnectedClient(port)
      val client2 = wsConnectedClient(port)

      (client1, client2).tupled.use { case (conn1, conn2) =>
        import cats.syntax.parallel.*
        // Send different requests from each client concurrently
        val requests = List(
          conn1.callTool("multiply", Json.obj("a" -> Json.fromInt(2), "b" -> Json.fromInt(3))),
          conn2.callTool("multiply", Json.obj("a" -> Json.fromInt(10), "b" -> Json.fromInt(10))),
          conn1.callTool("multiply", Json.obj("a" -> Json.fromInt(5), "b" -> Json.fromInt(5))),
          conn2.callTool("multiply", Json.obj("a" -> Json.fromInt(7), "b" -> Json.fromInt(7)))
        )
        for results <- requests.parSequence
        yield
          // Verify each result matches its request (no cross-contamination)
          assertEquals(results.length, 4)
          assert(results.forall(!_.isError.getOrElse(false)))
          // Results should be: 6.0, 100.0, 25.0, 49.0
          val texts = results.flatMap(_.content.collect { case TextContent(t, _, _) => t })
          assert(texts.contains("6.0"))
          assert(texts.contains("100.0"))
          assert(texts.contains("25.0"))
          assert(texts.contains("49.0"))
      }
  }

  test("WebSocket: rapid connect/disconnect cycle") {
    wsServerResource.use: server =>
      val port       = server.address.getPort
      val iterations = (1 to 10).toList
      iterations.traverse_ { _ =>
        wsConnectedClient(port).use: conn =>
          for
            tools <- conn.listAllTools
            _     <- IO(assertEquals(tools.length, 2))
          yield ()
        >> IO.sleep(50.millis) // Allow resource cleanup between iterations
      }
  }

  test("WebSocket: clients connect sequentially after previous disconnects") {
    wsServerResource.use: server =>
      val port = server.address.getPort
      for
        // First client connects, does work, disconnects
        result1 <- wsConnectedClient(port).use: conn =>
          conn.callTool("multiply", Json.obj("a" -> Json.fromInt(2), "b" -> Json.fromInt(2)))
        // Second client connects to same server (should get fresh state)
        result2 <- wsConnectedClient(port).use: conn =>
          conn.callTool("multiply", Json.obj("a" -> Json.fromInt(3), "b" -> Json.fromInt(3)))
      yield
        // Both should succeed independently
        assertEquals(result1.isError.getOrElse(false), false)
        assertEquals(result2.isError.getOrElse(false), false)
  }

  // === Refused and incomplete upgrades ===

  private def upgrade(port: Int, headers: (String, String)*): Request[IO] =
    val base = List(
      "Connection"            -> "Upgrade",
      "Upgrade"               -> "websocket",
      "Sec-WebSocket-Version" -> "13",
      "Sec-WebSocket-Key"     -> "dGhlIHNhbXBsZSBub25jZQ=="
    )
    Request[IO](uri = Uri.unsafeFromString(s"http://localhost:$port/ws"))
      .putHeaders((base ++ headers).map((k, v) => Header.ToRaw.keyValuesToRaw(k -> v))*)

  private def status(request: Request[IO]): IO[Status] =
    EmberClientBuilder.default[IO].build.use(_.run(request).use(r => IO.pure(r.status)))

  test("an upgrade from a foreign web page is refused") {
    wsServerResource.use { server =>
      val port = server.address.getPort
      for
        foreign <- status(upgrade(port, "Origin" -> "https://evil.example"))
        opaque  <- status(upgrade(port, "Origin" -> "null"))
        local   <- status(upgrade(port, "Origin" -> "http://localhost:1234"))
      yield
        assertEquals(foreign, Status.Forbidden)
        assertEquals(opaque, Status.Forbidden)
        assertNotEquals(local, Status.Forbidden)
    }
  }

  test("a tool that gives up on the client's answer tells the client") {
    for
      asked   <- Deferred[IO, Unit]
      stopped <- Deferred[IO, Unit]
      waiting = (asked.complete(()) *> IO.never[CreateMessageResult])
        .onCancel(stopped.complete(()).void)
      question = CreateMessageParams(
        List(SamplingMessage(Role.User, SamplingTextContent("?"))),
        10
      )
      server = Server.fromTools[IO](
        ServerInfo("impatient", "1.0.0"),
        Tools.singleWithContext[IO](Tool("ask", None, JsonSchema.empty)) { (_, ctx) =>
          IO.race(asked.get *> IO.sleep(100.millis), ctx.sampling.createMessage(question))
            .as(ToolResult.text("gave up"))
        }
      )
      client = McpClient.from[IO](
        ClientInfo("slow", "1.0.0"),
        sampling = Some(Samplings[IO](_ => waiting))
      )
      _ <- WebSocketTransport.serve[IO](server, WebSocketConfig(port = port"0")).use { s =>
        WebSocketClientTransport
          .connect[IO](
            client,
            WebSocketTransportConfig(
              s"ws://localhost:${s.address.getPort}/ws",
              // Only there do servers send requests of their own.
              protocol = ProtocolPreference.Legacy
            )
          )
          .use(_.callTool("ask", Json.obj()) *> stopped.get.timeout(3.seconds))
      }
    yield ()
  }

  test("a request that never upgrades leaves nothing running") {
    Ref[IO].of(0).flatMap { open =>
      val watching = createTestServer.watching(open)
      WebSocketTransport.serve[IO](watching, WebSocketConfig(port = port"0")).use { server =>
        val plain = Uri.unsafeFromString(s"http://localhost:${server.address.getPort}/ws")
        status(Request[IO](uri = plain)) *> IO.sleep(200.millis) *>
          open.get.map(assertEquals(_, 0))
      }
    }
  }

  test("a reply is not held back until the client acknowledges its first bytes") {
    WebSocketTransport.serve[IO](createTestServer, WebSocketConfig(port = port"0")).use { server =>
      WebSocketClientTransport
        .connect[IO](
          McpClient.from[IO](ClientInfo("quick", "1.0.0")),
          WebSocketTransportConfig(s"ws://localhost:${server.address.getPort}/ws")
        )
        .use { conn =>
          // Clients delay acknowledgements by about 40 ms, which even the fastest call would show,
          // but not those of the first packets on a connection.
          conn.ping.timed.map(_._1).replicateA(60).map(_.drop(40)).map { times =>
            assert(times.min < 30.millis, s"fastest: ${times.min}")
          }
        }
    }
  }

  extension (server: Server[IO])
    /** `server`, counting the subscribers to its resource changes in `open`. */
    private def watching(open: Ref[IO, Int]): Server[IO] =
      new Server[IO]:
        export server.{resourceChanges as _, *}
        override def resourceChanges: fs2.Stream[IO, String] =
          fs2.Stream.bracket(open.update(_ + 1))(_ => open.update(_ - 1)) >> fs2.Stream.never[IO]
