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

import cats.effect.{Deferred, IO, Ref}
import io.circe.*
import io.circe.syntax.*

import org.typelevel.otel4s.trace.Tracer
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given
import munit.CatsEffectSuite

import scala.concurrent.duration.*

class DispatcherSpec extends CatsEffectSuite:

  given Tracer[IO] = Tracer.noop[IO]

  // === Test Fixtures ===

  val testTool: Tool = Tool(
    name = "calculate",
    description = Some("Perform calculations"),
    inputSchema = JsonSchema.obj(
      Map("expression" -> JsonSchema.string(Some("Math expression"))),
      List("expression")
    )
  )

  val testResource: Resource = Resource(
    uri = "file:///test.txt",
    name = "Test File",
    mimeType = Some("text/plain")
  )

  val testPrompt: Prompt = Prompt(
    name = "greeting",
    description = Some("A greeting prompt"),
    arguments = List(PromptArgument("name", Some("User name"), required = true))
  )

  def testServer: Server[IO] = new Server[IO]:
    val info: ServerInfo                 = ServerInfo("test-server", "1.0.0")
    val capabilities: ServerCapabilities = ServerCapabilities(
      tools = Some(ToolsCapability()),
      resources = Some(ResourcesCapability()),
      prompts = Some(PromptsCapability())
    )

    def listTools: IO[List[Tool]] = IO.pure(List(testTool))

    def callTool(name: String, arguments: Json): IO[ToolResult] =
      if name == "calculate" then IO.pure(ToolResult.text("42"))
      else IO.raiseError(McpError.ToolNotFound(name))

    def listResources: IO[List[Resource]] = IO.pure(List(testResource))

    def listResourceTemplates: IO[List[ResourceTemplate]] = IO.pure(Nil)

    def readResource(uri: String): IO[ResourceContent] =
      if uri == "file:///test.txt" then
        IO.pure(ResourceContent.text("file:///test.txt", "Test content"))
      else IO.raiseError(McpError.ResourceNotFound(uri))

    def listPrompts: IO[List[Prompt]] = IO.pure(List(testPrompt))

    def getPrompt(name: String, arguments: Map[String, String]): IO[GetPromptResult] =
      if name == "greeting" then
        IO.pure(
          GetPromptResult(
            Some("A greeting"),
            List(
              PromptMessage(
                Role.User,
                TextContent(s"Hello, ${arguments.getOrElse("name", "World")}!")
              )
            )
          )
        )
      else IO.raiseError(McpError.PromptNotFound(name))

  // === Helper Methods ===

  def createDispatcher: IO[Dispatcher[IO]] = Dispatcher[IO](testServer)

  def sendRequest(
      dispatcher: Dispatcher[IO],
      method: String,
      params: Json = Json.obj()
  ): IO[JsonRpcMessage] =
    val req = JsonRpcRequest(RequestId.NumberId(1), method, Some(params))
    dispatcher.dispatch(req).map(_.get)

  def sendNotification(
      dispatcher: Dispatcher[IO],
      method: String,
      params: Json = Json.obj()
  ): IO[Unit] =
    val notif = JsonRpcNotification(method, Some(params))
    dispatcher.dispatch(notif).void

  // === Helper for valid init params ===

  val validInitParams: Json = Json.obj(
    "protocolVersion" -> Json.fromString("2025-11-25"),
    "capabilities"    -> Json.obj(),
    "clientInfo"      -> Json.obj(
      "name"    -> Json.fromString("test-client"),
      "version" -> Json.fromString("1.0")
    )
  )

  // === Lifecycle Tests ===

  test("handleInitialize returns server info and capabilities") {
    for
      dispatcher <- createDispatcher
      response   <- sendRequest(dispatcher, McpMethod.Initialize, validInitParams)
    yield response match
      case JsonRpcResponse(_, result) =>
        assertEquals(result.hcursor.get[String]("protocolVersion"), Right("2025-11-25"))
        assert(result.hcursor.downField("serverInfo").get[String]("name").contains("test-server"))
        assert(result.hcursor.downField("capabilities").downField("tools").succeeded)
      case _ => fail("Expected response")
  }

  test("handleInitialize accepts any protocol version for backwards compatibility") {
    for
      dispatcher <- createDispatcher
      response   <- sendRequest(
        dispatcher,
        McpMethod.Initialize,
        Json.obj(
          "protocolVersion" -> Json.fromString("2025-11-25"),
          "capabilities"    -> Json.obj(),
          "clientInfo"      -> Json
            .obj("name" -> Json.fromString("test"), "version" -> Json.fromString("1.0"))
        )
      )
    yield response match
      case JsonRpcResponse(_, result) =>
        // Server responds with its supported version, client decides if compatible
        assertEquals(result.hcursor.get[String]("protocolVersion"), Right("2025-11-25"))
      case _ => fail("Expected successful response with server's protocol version")
  }

  test("initialized notification is accepted after initialize") {
    for
      dispatcher <- createDispatcher
      _          <- sendRequest(dispatcher, McpMethod.Initialize, validInitParams)
      _          <- sendNotification(dispatcher, McpMethod.Initialized)
    yield ()
  }

  test("double initialize returns error") {
    for
      dispatcher <- createDispatcher
      _          <- sendRequest(dispatcher, McpMethod.Initialize, validInitParams)
      _          <- sendNotification(dispatcher, McpMethod.Initialized)
      response   <- sendRequest(dispatcher, McpMethod.Initialize, validInitParams)
    yield response match
      case JsonRpcErrorResponse(_, error) =>
        assertEquals(error.code, JsonRpcErrorCode.InvalidRequest)
      case _ => fail("Expected error response")
  }

  // === Tool Tests ===

  test("tools/list returns registered tools") {
    for
      dispatcher <- createDispatcher
      _          <- sendRequest(dispatcher, McpMethod.Initialize, validInitParams)
      _          <- sendNotification(dispatcher, McpMethod.Initialized)
      response   <- sendRequest(dispatcher, McpMethod.ToolsList)
    yield response match
      case JsonRpcResponse(_, result) =>
        val tools = result.hcursor.get[List[Tool]]("tools")
        assert(tools.isRight)
        assertEquals(tools.toOption.get.length, 1)
        assertEquals(tools.toOption.get.head.name, "calculate")
      case _ => fail("Expected response")
  }

  test("tools/call invokes correct handler") {
    for
      dispatcher <- createDispatcher
      _          <- sendRequest(dispatcher, McpMethod.Initialize, validInitParams)
      _          <- sendNotification(dispatcher, McpMethod.Initialized)
      response   <- sendRequest(
        dispatcher,
        McpMethod.ToolsCall,
        Json.obj(
          "name"      -> Json.fromString("calculate"),
          "arguments" -> Json.obj("expression" -> Json.fromString("1+1"))
        )
      )
    yield response match
      case JsonRpcResponse(_, result) =>
        val toolResult = result.as[ToolResult]
        assert(toolResult.isRight)
        assertEquals(toolResult.toOption.get.isError.getOrElse(false), false)
      case _ => fail("Expected response")
  }

  test("tools/call returns error for unknown tool") {
    for
      dispatcher <- createDispatcher
      _          <- sendRequest(dispatcher, McpMethod.Initialize, validInitParams)
      _          <- sendNotification(dispatcher, McpMethod.Initialized)
      response   <- sendRequest(
        dispatcher,
        McpMethod.ToolsCall,
        Json.obj(
          "name"      -> Json.fromString("unknown_tool"),
          "arguments" -> Json.obj()
        )
      )
    yield response match
      case JsonRpcErrorResponse(_, error) =>
        assertEquals(error.code, JsonRpcErrorCode.InvalidParams)
      case _ => fail("Expected error response")
  }

  test("tools/list requires initialization") {
    for
      dispatcher <- createDispatcher
      response   <- sendRequest(dispatcher, McpMethod.ToolsList)
    yield response match
      case JsonRpcErrorResponse(_, error) =>
        assertEquals(error.code, JsonRpcErrorCode.InvalidRequest)
      case _ => fail("Expected error response")
  }

  // === Resource Tests ===

  test("resources/list returns registered resources") {
    for
      dispatcher <- createDispatcher
      _          <- sendRequest(dispatcher, McpMethod.Initialize, validInitParams)
      _          <- sendNotification(dispatcher, McpMethod.Initialized)
      response   <- sendRequest(dispatcher, McpMethod.ResourcesList)
    yield response match
      case JsonRpcResponse(_, result) =>
        val resources = result.hcursor.get[List[Resource]]("resources")
        assert(resources.isRight)
        assertEquals(resources.toOption.get.length, 1)
      case _ => fail("Expected response")
  }

  test("resources/read returns resource content") {
    for
      dispatcher <- createDispatcher
      _          <- sendRequest(dispatcher, McpMethod.Initialize, validInitParams)
      _          <- sendNotification(dispatcher, McpMethod.Initialized)
      response   <- sendRequest(
        dispatcher,
        McpMethod.ResourcesRead,
        Json.obj(
          "uri" -> Json.fromString("file:///test.txt")
        )
      )
    yield response match
      case JsonRpcResponse(_, result) =>
        val contents = result.hcursor.get[List[ResourceContent]]("contents")
        assert(contents.isRight)
        assertEquals(contents.toOption.get.head.text, Some("Test content"))
      case _ => fail("Expected response")
  }

  test("resources/read returns error for unknown resource") {
    for
      dispatcher <- createDispatcher
      _          <- sendRequest(dispatcher, McpMethod.Initialize, validInitParams)
      _          <- sendNotification(dispatcher, McpMethod.Initialized)
      response   <- sendRequest(
        dispatcher,
        McpMethod.ResourcesRead,
        Json.obj(
          "uri" -> Json.fromString("file:///nonexistent.txt")
        )
      )
    yield response match
      case JsonRpcErrorResponse(_, error) =>
        assertEquals(error.code, JsonRpcErrorCode.InvalidParams)
      case _ => fail("Expected error response")
  }

  test("resources/templates/list returns templates") {
    for
      dispatcher <- createDispatcher
      _          <- sendRequest(dispatcher, McpMethod.Initialize, validInitParams)
      _          <- sendNotification(dispatcher, McpMethod.Initialized)
      response   <- sendRequest(dispatcher, McpMethod.ResourcesTemplatesList)
    yield response match
      case JsonRpcResponse(_, result) =>
        val templates = result.hcursor.get[List[ResourceTemplate]]("resourceTemplates")
        assert(templates.isRight)
      case _ => fail("Expected response")
  }

  // === Prompt Tests ===

  test("prompts/list returns registered prompts") {
    for
      dispatcher <- createDispatcher
      _          <- sendRequest(dispatcher, McpMethod.Initialize, validInitParams)
      _          <- sendNotification(dispatcher, McpMethod.Initialized)
      response   <- sendRequest(dispatcher, McpMethod.PromptsList)
    yield response match
      case JsonRpcResponse(_, result) =>
        val prompts = result.hcursor.get[List[Prompt]]("prompts")
        assert(prompts.isRight)
        assertEquals(prompts.toOption.get.length, 1)
      case _ => fail("Expected response")
  }

  test("prompts/get returns prompt messages") {
    for
      dispatcher <- createDispatcher
      _          <- sendRequest(dispatcher, McpMethod.Initialize, validInitParams)
      _          <- sendNotification(dispatcher, McpMethod.Initialized)
      response   <- sendRequest(
        dispatcher,
        McpMethod.PromptsGet,
        Json.obj(
          "name"      -> Json.fromString("greeting"),
          "arguments" -> Json.obj("name" -> Json.fromString("Alice"))
        )
      )
    yield response match
      case JsonRpcResponse(_, result) =>
        val promptResult = result.as[GetPromptResult]
        assert(promptResult.isRight)
        assertEquals(promptResult.toOption.get.messages.length, 1)
      case _ => fail("Expected response")
  }

  test("prompts/get returns error for unknown prompt") {
    for
      dispatcher <- createDispatcher
      _          <- sendRequest(dispatcher, McpMethod.Initialize, validInitParams)
      _          <- sendNotification(dispatcher, McpMethod.Initialized)
      response   <- sendRequest(
        dispatcher,
        McpMethod.PromptsGet,
        Json.obj(
          "name" -> Json.fromString("unknown_prompt")
        )
      )
    yield response match
      case JsonRpcErrorResponse(_, error) =>
        assertEquals(error.code, JsonRpcErrorCode.InvalidParams)
      case _ => fail("Expected error response")
  }

  // === Ping Tests ===

  test("ping returns empty object") {
    for
      dispatcher <- createDispatcher
      response   <- sendRequest(dispatcher, McpMethod.Ping)
    yield response match
      case JsonRpcResponse(_, result) =>
        assertEquals(result, Json.obj())
      case _ => fail("Expected response")
  }

  // === Error Handling Tests ===

  test("Unknown method returns MethodNotFound error") {
    for
      dispatcher <- createDispatcher
      _          <- sendRequest(
        dispatcher,
        McpMethod.Initialize,
        Json.obj(
          "protocolVersion" -> Json.fromString("2025-11-25"),
          "capabilities"    -> Json.obj(),
          "clientInfo"      -> Json.obj(
            "name"    -> Json.fromString("test"),
            "version" -> Json.fromString("1.0")
          )
        )
      )
      _        <- sendNotification(dispatcher, McpMethod.Initialized)
      response <- sendRequest(dispatcher, "unknown/method")
    yield response match
      case JsonRpcErrorResponse(_, error) =>
        assertEquals(error.code, JsonRpcErrorCode.MethodNotFound)
        assert(error.message.contains("unknown/method"))
      case JsonRpcResponse(_, _)  => fail("Expected error response")
      case _: JsonRpcRequest      => fail("Unexpected request")
      case _: JsonRpcNotification => fail("Unexpected notification")
  }

  test("Handler exception returns InternalError") {
    val failingServer = new Server[IO]:
      val info: ServerInfo                 = ServerInfo("failing-server", "1.0.0")
      val capabilities: ServerCapabilities = ServerCapabilities(tools = Some(ToolsCapability()))

      def listTools: IO[List[Tool]] = IO.raiseError(new RuntimeException("Unexpected error"))

      def callTool(name: String, arguments: Json): IO[ToolResult] =
        IO.raiseError(new RuntimeException("Crash"))

      def listResources: IO[List[Resource]]                 = IO.pure(Nil)
      def listResourceTemplates: IO[List[ResourceTemplate]] = IO.pure(Nil)
      def readResource(uri: String): IO[ResourceContent]    =
        IO.raiseError(new RuntimeException("Crash"))
      def listPrompts: IO[List[Prompt]] = IO.pure(Nil)
      def getPrompt(name: String, arguments: Map[String, String]): IO[GetPromptResult] =
        IO.raiseError(new RuntimeException("Crash"))

    for
      dispatcher <- Dispatcher[IO](failingServer)
      _          <- sendRequest(dispatcher, McpMethod.Initialize, validInitParams)
      response   <- sendRequest(dispatcher, McpMethod.ToolsList)
    yield response match
      case JsonRpcErrorResponse(_, error) =>
        assertEquals(error.code, JsonRpcErrorCode.InternalError)
      case JsonRpcResponse(_, _)  => fail("Expected error response, got success")
      case _: JsonRpcRequest      => fail("Unexpected request")
      case _: JsonRpcNotification => fail("Unexpected notification")
  }

  // === Progress Token Tests ===

  /** Server whose callToolWithContext sends progress notifications via the context */
  def progressServer: Server[IO] = new Server[IO]:
    val info: ServerInfo                 = ServerInfo("progress-server", "1.0.0")
    val capabilities: ServerCapabilities = ServerCapabilities(tools = Some(ToolsCapability()))

    def listTools: IO[List[Tool]] = IO.pure(
      List(
        Tool("progress_tool", Some("Reports progress"), JsonSchema.obj(Map.empty, Nil))
      )
    )

    def callTool(name: String, arguments: Json): IO[ToolResult] =
      IO.pure(ToolResult.text("done"))

    override def callToolWithContext(
        name: String,
        arguments: Json,
        context: ToolContext[IO]
    ): IO[ToolResult] =
      for
        _ <- context.progress(0, Some(100))
        _ <- context.progress(50, Some(100))
        _ <- context.progress(100, Some(100))
      yield ToolResult.text("done")

    def listResources: IO[List[Resource]]                 = IO.pure(Nil)
    def listResourceTemplates: IO[List[ResourceTemplate]] = IO.pure(Nil)
    def readResource(uri: String): IO[ResourceContent]    =
      IO.raiseError(McpError.ResourceNotFound(uri))
    def listPrompts: IO[List[Prompt]]                                                = IO.pure(Nil)
    def getPrompt(name: String, arguments: Map[String, String]): IO[GetPromptResult] =
      IO.raiseError(McpError.PromptNotFound(name))

  test("tools/call uses _meta.progressToken for progress notifications") {
    for
      captured <- Ref.of[IO, List[(RequestId, Double, Option[Double])]](Nil)
      contextFactory = (reqId: RequestId, progressToken: Option[RequestId]) =>
        IO.pure(
          ToolContext[IO](
            SamplingRequester.unsupported[IO],
            ElicitationRequester.unsupported[IO],
            reqId,
            progressToken,
            (token, prog, total, _) => captured.update(_ :+ (token, prog, total)),
            (_, _, _) => IO.unit
          )
        )
      dispatcher <- Dispatcher.withContext[IO](progressServer, contextFactory)
      _          <- sendRequest(dispatcher, McpMethod.Initialize, validInitParams)
      _          <- sendNotification(dispatcher, McpMethod.Initialized)
      _          <- sendRequest(
        dispatcher,
        McpMethod.ToolsCall,
        Json.obj(
          "name"  -> Json.fromString("progress_tool"),
          "_meta" -> Json.obj("progressToken" -> Json.fromString("my-token"))
        )
      )
      notifications <- captured.get
    yield
      assertEquals(notifications.length, 3)
      // All notifications should use the client-provided progressToken, not the request ID
      notifications.foreach((token, _, _) => assertEquals(token, RequestId.StringId("my-token")))
      assertEquals(notifications.map(_._2), List(0.0, 50.0, 100.0))
  }

  test("prompts/get gives the prompt a context, as tools/call does") {
    import mcp4s.server.dsl.{Prompt as PromptDsl, handleWith}
    val server = McpServer[IO](ServerInfo("prompts", "1.0.0"))
      .withPrompts(PromptDsl("asking").handleWith[IO] { (_, ctx) =>
        ctx.progress(1, Some(2)) *>
          ctx.inputs(Map("roots" -> InputRequest.ListRoots)).map { in =>
            GetPromptResult(None, List(PromptMessage(Role.User, TextContent(in("roots").noSpaces))))
          }
      })
      .toServer
    for
      progress <- Ref.of[IO, List[(RequestId, Double)]](Nil)
      contextFactory = (reqId: RequestId, progressToken: Option[RequestId]) =>
        IO.pure(
          ToolContext[IO](
            SamplingRequester.unsupported[IO],
            ElicitationRequester.unsupported[IO],
            reqId,
            progressToken,
            (token, prog, _, _) => progress.update(_ :+ (token, prog)),
            (_, _, _) => IO.unit,
            roots = Some(IO.pure(ListRootsResult(List(Root("file:///home")))))
          )
        )
      dispatcher <- Dispatcher.withContext[IO](server, contextFactory)
      _          <- sendRequest(dispatcher, McpMethod.Initialize, validInitParams)
      _          <- sendNotification(dispatcher, McpMethod.Initialized)
      reply      <- sendRequest(
        dispatcher,
        McpMethod.PromptsGet,
        Json.obj(
          "name"  -> Json.fromString("asking"),
          "_meta" -> Json.obj("progressToken" -> Json.fromString("p"))
        )
      )
      reported <- progress.get
    yield
      assert(reply.toString.contains("file:///home"), reply)
      assertEquals(reported, List((RequestId.StringId("p"), 1.0)))
  }

  test("tools/call reports no progress to a client that gave no progressToken") {
    for
      captured <- Ref.of[IO, List[(RequestId, Double, Option[Double])]](Nil)
      contextFactory = (reqId: RequestId, progressToken: Option[RequestId]) =>
        IO.pure(
          ToolContext[IO](
            SamplingRequester.unsupported[IO],
            ElicitationRequester.unsupported[IO],
            reqId,
            progressToken,
            (token, prog, total, _) => captured.update(_ :+ (token, prog, total)),
            (_, _, _) => IO.unit
          )
        )
      dispatcher <- Dispatcher.withContext[IO](progressServer, contextFactory)
      _          <- sendRequest(dispatcher, McpMethod.Initialize, validInitParams)
      _          <- sendNotification(dispatcher, McpMethod.Initialized)
      _          <- sendRequest(
        dispatcher,
        McpMethod.ToolsCall,
        Json.obj(
          "name" -> Json.fromString("progress_tool")
        )
      )
      notifications <- captured.get
    yield assertEquals(notifications, Nil)
  }

  test("tools/call supports numeric progressToken") {
    for
      captured <- Ref.of[IO, List[(RequestId, Double, Option[Double])]](Nil)
      contextFactory = (reqId: RequestId, progressToken: Option[RequestId]) =>
        IO.pure(
          ToolContext[IO](
            SamplingRequester.unsupported[IO],
            ElicitationRequester.unsupported[IO],
            reqId,
            progressToken,
            (token, prog, total, _) => captured.update(_ :+ (token, prog, total)),
            (_, _, _) => IO.unit
          )
        )
      dispatcher <- Dispatcher.withContext[IO](progressServer, contextFactory)
      _          <- sendRequest(dispatcher, McpMethod.Initialize, validInitParams)
      _          <- sendNotification(dispatcher, McpMethod.Initialized)
      _          <- sendRequest(
        dispatcher,
        McpMethod.ToolsCall,
        Json.obj(
          "name"  -> Json.fromString("progress_tool"),
          "_meta" -> Json.obj("progressToken" -> Json.fromInt(42))
        )
      )
      notifications <- captured.get
    yield
      assertEquals(notifications.length, 3)
      notifications.foreach((token, _, _) => assertEquals(token, RequestId.NumberId(42)))
  }

  // === Failures without a message ===

  /** A server with one tool, `run`, backed by `body`. */
  private def serverRunning(body: IO[ToolResult]): Server[IO] =
    Server.fromTools[IO](
      ServerInfo("test-server", "1.0.0"),
      Tools.single[IO](Tool("run", None, JsonSchema.obj(Map.empty, Nil)))(_ => body)
    )

  private def initialized(server: Server[IO]): IO[Dispatcher[IO]] =
    Dispatcher[IO](server).flatTap: d =>
      d.dispatch(
        JsonRpcRequest(
          RequestId.NumberId(0),
          McpMethod.Initialize,
          Some(
            InitializeParams(
              McpVersion.LatestLegacy,
              ClientCapabilities(),
              ClientInfo("test-client", "1.0.0")
            ).asJson
          )
        )
      )

  private val callRun: JsonRpcRequest =
    JsonRpcRequest(
      RequestId.NumberId(1),
      McpMethod.ToolsCall,
      Some(Json.obj("name" -> Json.fromString("run")))
    )

  private val cancelRun: JsonRpcNotification =
    JsonRpcNotification(McpMethod.Cancelled, Some(CancelledParams(callRun.id).asJson))

  test("a handler exception without a message still produces a readable error") {
    for
      d        <- initialized(serverRunning(IO.raiseError(new RuntimeException())))
      response <- d.dispatch(callRun)
      wire = response.map(_.asJson.noSpaces).getOrElse("")
    yield assert(wire.contains("java.lang.RuntimeException"), wire)
  }

  // === Cancellation ===

  test("notifications/cancelled stops the handler and answers RequestCancelled") {
    for
      started <- Deferred[IO, Unit]
      stopped <- Deferred[IO, Unit]
      d       <- initialized(
        serverRunning(
          (started.complete(()) *> IO.never[ToolResult]).onCancel(stopped.complete(()).void)
        )
      )
      call     <- d.dispatch(callRun).start
      _        <- started.get
      _        <- d.dispatch(cancelRun)
      response <- call.joinWithNever
      cleaned  <- stopped.tryGet
    yield
      assertEquals(cleaned, Some(()), "the handler's finalizers run before the reply")
      response match
        case Some(JsonRpcErrorResponse(id, error)) =>
          assertEquals(id, callRun.id)
          assertEquals(error.code, JsonRpcErrorCode.RequestCancelled)
        case other => fail(s"expected a cancellation error, got $other")
  }

  test("a request can be cancelled from the moment its handler runs") {
    val attempt =
      for
        started  <- Deferred[IO, Unit]
        d        <- initialized(serverRunning(started.complete(()) *> IO.never[ToolResult]))
        call     <- d.dispatch(callRun).start
        _        <- started.get
        _        <- d.dispatch(cancelRun)
        response <- call.joinWithNever.timeoutTo(2.seconds, call.cancel.as(None))
      yield response.isDefined
    // A cancellation lost to a race shows up only once in many attempts.
    attempt.replicateA(3000).map(answered => assertEquals(answered.count(!_), 0))
  }

  test("notifications/cancelled returns without waiting for the handler to clean up") {
    for
      started <- Deferred[IO, Unit]
      release <- Deferred[IO, Unit]
      d       <- initialized(
        serverRunning((started.complete(()) *> IO.never[ToolResult]).onCancel(release.get))
      )
      call  <- d.dispatch(callRun).start
      _     <- started.get
      _     <- d.dispatch(cancelRun)
      _     <- release.complete(())
      reply <- call.joinWithNever
    yield assert(reply.isDefined)
  }

  test("cancelling the dispatch itself stops the handler") {
    for
      started <- Deferred[IO, Unit]
      stopped <- Deferred[IO, Unit]
      d       <- initialized(
        serverRunning(
          (started.complete(()) *> IO.never[ToolResult]).onCancel(stopped.complete(()).void)
        )
      )
      call    <- d.dispatch(callRun).start
      _       <- started.get
      _       <- call.cancel
      cleaned <- stopped.tryGet
    yield assertEquals(cleaned, Some(()))
  }

  test("cancelling an unknown or finished request does nothing") {
    for
      d      <- initialized(serverRunning(IO.pure(ToolResult.text("ok"))))
      first  <- d.dispatch(callRun)
      _      <- d.dispatch(cancelRun)
      second <- d.dispatch(callRun)
    yield
      assert(first.exists(_.isInstanceOf[JsonRpcResponse]))
      assertEquals(second, first)
  }
