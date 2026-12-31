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

package mcp4s.client

import scala.concurrent.duration.FiniteDuration
import cats.effect.{Concurrent, Deferred, Ref}
import cats.effect.syntax.monadCancel.*
import cats.syntax.all.*
import io.circe.*
import io.circe.syntax.*
import fs2.Stream
import org.typelevel.otel4s.Attribute
import org.typelevel.otel4s.trace.Tracer
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given

/** Represents an active connection to an MCP server.
  *
  * Provides methods to invoke server capabilities:
  *   - List and call tools
  *   - List and read resources
  *   - List and get prompts
  *
  * Connections are created via the transport verbs on [[McpClient]]/`McpClientBuilder` —
  * `client.stdio(...)`, `client.http(...)`, and (JVM, `import mcp4s.client.syntax.*`)
  * `client.webSocket(...)` — or directly via a transport object such as
  * [[mcp4s.client.transport.HttpClientTransport]].
  */
trait McpConnection[F[_]]:

  /** Server info received during initialization */
  def serverInfo: ServerInfo

  /** Server capabilities received during initialization */
  def serverCapabilities: ServerCapabilities

  /** The protocol version negotiated during initialization */
  def protocolVersion: String

  /** Usage hints the server returned at initialization, for the model's system prompt */
  def instructions: Option[String]

  /** Whether this connection speaks the stateless protocol (2026-07-28): no session, every request
    * carries its own `_meta`, and server requests for input arrive as input-required results that
    * the connection answers with the client's handlers and retries.
    */
  def isStateless: Boolean = false

  // === Capability Checks ===

  /** Check if server supports tools capability */
  def supportsTools: Boolean = serverCapabilities.tools.isDefined

  /** Check if server supports resources capability */
  def supportsResources: Boolean = serverCapabilities.resources.isDefined

  /** Check if server supports prompts capability */
  def supportsPrompts: Boolean = serverCapabilities.prompts.isDefined

  /** Check if server supports resource subscriptions */
  def supportsResourceSubscriptions: Boolean =
    serverCapabilities.resources.exists(_.subscribe.contains(true))

  /** Check if server accepts task-augmented `tools/call` requests */
  def supportsToolTasks: Boolean = serverCapabilities.tasks.exists(_.supportsToolCalls)

  // === Tool Operations ===

  /** List available tools from the server.
    *
    * @param cursor
    *   Optional pagination cursor from a previous response's `nextCursor`
    */
  def listTools(cursor: Option[String] = None): F[(List[Tool], Option[String])]

  /** List all tools, automatically following pagination. */
  def listAllTools: F[List[Tool]]

  /** Call a tool with the given arguments.
    *
    * Requests are cancellable via fiber cancellation - the library automatically sends a
    * cancellation notification to the server when the fiber is cancelled.
    */
  def callTool[A: Encoder](name: String, arguments: A): F[ToolResult]

  /** Call a tool with progress reporting.
    *
    * The server sends `notifications/progress` during tool execution. Each progress notification is
    * routed to the `onProgress` callback with the progress value and optional total. Unlike the
    * TypeScript SDK (which only supports one global notification handler per type), per-request
    * callbacks never conflict with other notification handlers.
    *
    * @param name
    *   Tool name
    * @param arguments
    *   Tool arguments
    * @param onProgress
    *   Called for each progress notification from the server
    */
  def callTool[A: Encoder](
      name: String,
      arguments: A,
      onProgress: ProgressParams => F[Unit]
  ): F[ToolResult]

  // === Resource Operations ===

  /** List available resources from the server.
    *
    * @param cursor
    *   Optional pagination cursor from a previous response's `nextCursor`
    */
  def listResources(cursor: Option[String] = None): F[(List[Resource], Option[String])]

  /** List all resources, automatically following pagination. */
  def listAllResources: F[List[Resource]]

  /** List available resource templates.
    *
    * @param cursor
    *   Optional pagination cursor from a previous response's `nextCursor`
    */
  def listResourceTemplates(
      cursor: Option[String] = None
  ): F[(List[ResourceTemplate], Option[String])]

  /** List all resource templates, automatically following pagination. */
  def listAllResourceTemplates: F[List[ResourceTemplate]]

  /** Read a resource by URI. For a resource with several contents this is the first;
    * [[readResourceContents]] returns them all.
    *
    * Requests are cancellable via fiber cancellation - the library automatically sends a
    * cancellation notification to the server when the fiber is cancelled.
    */
  def readResource(uri: String): F[ResourceContent]

  /** Read everything a resource holds: usually one content, but a collection, such as a directory,
    * may hold any number, each with a URI of its own.
    */
  def readResourceContents(uri: String): F[List[ResourceContent]]

  /** Subscribe to `notifications/resources/updated` for a resource. Updates are delivered to the
    * client's notification handler (see `McpClientBuilder.withNotifications`).
    */
  def subscribeResource(uri: String): F[Unit]

  /** Cancel a resource subscription. */
  def unsubscribeResource(uri: String): F[Unit]

  // === Prompt Operations ===

  /** List available prompts from the server.
    *
    * @param cursor
    *   Optional pagination cursor from a previous response's `nextCursor`
    */
  def listPrompts(cursor: Option[String] = None): F[(List[Prompt], Option[String])]

  /** List all prompts, automatically following pagination. */
  def listAllPrompts: F[List[Prompt]]

  /** Get a prompt with the given arguments.
    *
    * Requests are cancellable via fiber cancellation - the library automatically sends a
    * cancellation notification to the server when the fiber is cancelled.
    */
  def getPrompt[A: Encoder](name: String, arguments: A): F[GetPromptResult]

  // === Utilities ===

  /** Ask the server for argument completions (`completion/complete`). */
  def complete(params: CompleteParams): F[Completion]

  /** Set the minimum level of log messages the server should send (`logging/setLevel`). */
  def setLogLevel(level: LogLevel): F[Unit]

  // === Tasks ===

  /** Invoke a tool as a task-augmented request (SEP-1686). Returns immediately with the task; poll
    * with [[getTask]] and fetch the outcome with [[taskResult]].
    *
    * @param ttl
    *   requested retention of the task on the server, from creation
    */
  def callToolTask[A: Encoder](
      name: String,
      arguments: A,
      ttl: Option[FiniteDuration] = None
  ): F[Task]

  /** Current state of a task (`tasks/get`). */
  def getTask(taskId: String): F[Task]

  /** The result of a tool task (`tasks/result`); the server answers once the task is terminal.
    * Fails with the task's error if it failed or was cancelled.
    */
  def taskResult(taskId: String): F[ToolResult]

  /** Cancel a task (`tasks/cancel`). */
  def cancelTask(taskId: String): F[Task]

  /** One page of the session's tasks (`tasks/list`). */
  def listTasks(cursor: Option[String] = None): F[(List[Task], Option[String])]

  /** The tasks extension of the 2026-07-28 protocol. */
  def tasks: TaskClient[F]

  // === Lifecycle ===

  /** Ping the server to check connectivity (`server/discover` on a stateless connection, which has
    * no `ping`).
    */
  def ping: F[Unit]

  /** Open a `subscriptions/listen` stream (2026-07-28) and emit the notifications it carries, for
    * as long as the stream is consumed. The acknowledgement is consumed here. Notifications are
    * also delivered to the client's notification handler. Fails on a legacy connection, which uses
    * `resources/subscribe` and the session's own stream instead.
    */
  def listen(filter: SubscriptionFilter): Stream[F, ServerNotification]

  /** Cancel a pending request by ID.
    *
    * This cancels the local fiber waiting for the response (if any) and sends a cancellation
    * notification to the server. The server may or may not honor the cancellation depending on the
    * request's state.
    *
    * @param requestId
    *   The ID of the request to cancel
    * @param reason
    *   Optional reason for cancellation (for logging/debugging)
    */
  def cancel(requestId: RequestId, reason: Option[String] = None): F[Unit]

object McpConnection:

  /** @param nextId
    *   allocator for fresh request ids — the connection's single id source (shared with the
    *   handshake via [[mcp4s.RequestCorrelator.nextId]] so ids are never reused)
    * @param progressHandlers
    *   per-request progress callbacks; the transport runner routes `notifications/progress` here
    */
  def apply[F[_]: Concurrent](
      initResult: InitializeResult,
      nextId: F[RequestId],
      sendRequest: JsonRpcRequest => F[Json],
      sendNotification: JsonRpcNotification => F[Unit],
      progressHandlers: Ref[F, Map[RequestId, ProgressParams => F[Unit]]],
      tracer: Tracer[F],
      stateless: Option[StatelessContext[F]] = None,
      toolsListed: Option[List[Tool] => F[Unit]] = None
  ): F[McpConnection[F]] =
    Ref.of[F, Map[RequestId, Deferred[F, Unit]]](Map.empty).map { inFlightRequests =>
      new Impl[F](
        initResult,
        nextId,
        sendRequest,
        sendNotification,
        inFlightRequests,
        tracer,
        progressHandlers,
        stateless,
        toolsListed.getOrElse(_ => Concurrent[F].unit)
      )
    }

  /** What a stateless (2026-07-28) connection needs beyond a legacy one.
    *
    * @param version
    *   the protocol version sent on each request; renegotiated if the server answers -32022
    * @param fulfil
    *   answers one input request (elicitation, sampling, roots) with the client's handlers
    * @param openListen
    *   sends a `subscriptions/listen` request and streams the messages addressed to it
    */
  final class StatelessContext[F[_]](
      val version: Ref[F, String],
      val capabilities: ClientCapabilities,
      val clientInfo: ClientInfo,
      val logLevel: Ref[F, Option[LogLevel]],
      val fulfil: InputRequest => F[Json],
      val openListen: JsonRpcRequest => Stream[F, JsonRpcMessage],
      val maxRounds: Int = 16
  )

  /** Methods on which a server may answer with an input-required result. */
  private val InputMethods: Set[String] =
    Set(McpMethod.ToolsCall, McpMethod.PromptsGet, McpMethod.ResourcesRead)

  /** A connection over an already-established channel with no progress routing (handy for tests and
    * custom transports).
    */
  def apply[F[_]: Concurrent](
      serverInfo: ServerInfo,
      serverCapabilities: ServerCapabilities,
      nextId: F[RequestId],
      sendRequest: JsonRpcRequest => F[Json],
      sendNotification: JsonRpcNotification => F[Unit],
      tracer: Tracer[F]
  ): F[McpConnection[F]] =
    Ref.of[F, Map[RequestId, ProgressParams => F[Unit]]](Map.empty).flatMap { handlers =>
      apply(
        InitializeResult(McpVersion.LatestLegacy, serverCapabilities, serverInfo),
        nextId,
        sendRequest,
        sendNotification,
        handlers,
        tracer
      )
    }

  private class Impl[F[_]: Concurrent](
      initResult: InitializeResult,
      nextId: F[RequestId],
      sendRequest: JsonRpcRequest => F[Json],
      sendNotification: JsonRpcNotification => F[Unit],
      inFlightRequests: Ref[F, Map[RequestId, Deferred[F, Unit]]],
      tracer: Tracer[F],
      progressHandlers: Ref[F, Map[RequestId, ProgressParams => F[Unit]]],
      stateless: Option[StatelessContext[F]],
      toolsListed: List[Tool] => F[Unit]
  ) extends McpConnection[F]:

    override val isStateless: Boolean = stateless.isDefined

    val serverInfo: ServerInfo                 = initResult.serverInfo
    val serverCapabilities: ServerCapabilities = initResult.capabilities
    val protocolVersion: String                = initResult.protocolVersion
    val instructions: Option[String]           = initResult.instructions

    private def cancelAndNotify(reqId: RequestId): F[Unit] =
      for
        tokenOpt <- inFlightRequests.get.map(_.get(reqId))
        _        <- tokenOpt.traverse_(_.complete(()).void.handleErrorWith(_ => Concurrent[F].unit))
        _        <- sendNotification(
          JsonRpcNotification(
            McpMethod.Cancelled,
            Some(CancelledParams(reqId, Some("Fiber cancelled")).asJson)
          )
        )
      yield ()

    private def request[A](
        method: String,
        params: Json,
        decode: Json => F[A],
        onProgress: Option[ProgressParams => F[Unit]] = None,
        declareTasks: Boolean = false
    ): F[A] =
      stateless match
        case None     => exchange(method, params, onProgress).flatMap(decode)
        case Some(st) =>
          statelessRequest(st, method, params, onProgress, declareTasks).flatMap(decode)

    /** One stateless request, carried to completion: each input-required round is answered with the
      * client's handlers and retried with `inputResponses` and the echoed `requestState`; a -32022
      * answer is retried once with a version both sides support.
      */
    private def statelessRequest(
        st: StatelessContext[F],
        method: String,
        params: Json,
        onProgress: Option[ProgressParams => F[Unit]],
        declareTasks: Boolean
    ): F[Json] =
      val caps =
        if declareTasks then TasksExtension.declare(st.capabilities) else st.capabilities
      def withMeta(p: Json): F[Json] =
        (st.version.get, st.logLevel.get).mapN { (version, level) =>
          val meta = RequestMeta(version, caps, Some(st.clientInfo), level).asJson
          p.deepMerge(Json.obj("_meta" -> meta))
        }

      def loop(p: Json, round: Int, renegotiated: Boolean): F[Json] =
        withMeta(p).flatMap(exchange(method, _, onProgress)).attempt.flatMap {
          case Left(McpError.UnsupportedProtocolVersion(_, supported)) if !renegotiated =>
            McpVersion.Modern.find(supported.contains) match
              case Some(v) => st.version.set(v) *> loop(p, round, renegotiated = true)
              case None    =>
                st.version.get.flatMap(v =>
                  Concurrent[F].raiseError(McpError.UnsupportedProtocolVersion(v, supported))
                )
          case Left(err)   => Concurrent[F].raiseError(err)
          case Right(json) =>
            ResultType.fromWire(json.hcursor.get[String](ResultType.Field).toOption) match
              case Left(msg) => Concurrent[F].raiseError(McpError.InternalError(msg))
              // A created task is the answer the caller asked for (see callToolTask).
              case Right(ResultType.Complete | ResultType.Task) => Concurrent[F].pure(json)
              case Right(ResultType.InputRequired)              =>
                if !InputMethods(method) then
                  Concurrent[F].raiseError(
                    McpError.InternalError(s"Server asked for input on $method, which cannot")
                  )
                else if round >= st.maxRounds then
                  Concurrent[F].raiseError(
                    McpError.InternalError(s"$method still needs input after $round rounds")
                  )
                else
                  for
                    requests <- json.hcursor
                      .getOrElse[Map[String, InputRequest]]("inputRequests")(Map.empty)
                      .liftTo[F]
                    answers <- requests.toList.traverse((key, r) => st.fulfil(r).tupleLeft(key))
                    state = json.hcursor.get[String]("requestState").toOption
                    retry = p.mapObject { o =>
                      val base =
                        o.remove("requestState").add("inputResponses", Json.fromFields(answers))
                      state.fold(base)(s => base.add("requestState", Json.fromString(s)))
                    }
                    result <- loop(retry, round + 1, renegotiated)
                  yield result
        }

      loop(params, 0, renegotiated = false)

    private def exchange(
        method: String,
        params: Json,
        onProgress: Option[ProgressParams => F[Unit]]
    ): F[Json] =
      tracer
        .span(s"mcp.client.$method")
        .use: span =>
          for
            reqId       <- nextId
            _           <- span.addAttribute(Attribute("mcp.request_id", reqId.toString))
            cancelToken <- Deferred[F, Unit]
            _           <- inFlightRequests.update(_ + (reqId -> cancelToken))
            // Inject _meta.progressToken when progress callback is provided
            finalParams = onProgress.fold(params): _ =>
              params.deepMerge(Json.obj("_meta" -> Json.obj("progressToken" -> reqId.asJson)))
            _ <- onProgress.traverse_(cb => progressHandlers.update(_ + (reqId -> cb)))
            req = JsonRpcRequest(reqId, method, Some(finalParams))
            result <- Concurrent[F]
              .race(
                cancelToken.get,
                sendRequest(req)
              )
              .flatMap {
                case Left(_) =>
                  span.addAttribute(Attribute("mcp.cancelled", true)) *>
                    Concurrent[F].raiseError(McpError.RequestCancelled(reqId))
                case Right(a) => Concurrent[F].pure(a)
              }
              .guarantee(
                inFlightRequests.update(_ - reqId) *>
                  progressHandlers.update(_ - reqId)
              )
              .onCancel(cancelAndNotify(reqId))
              .handleErrorWith: err =>
                span.addAttribute(Attribute("error", true)) *>
                  span.addAttribute(Attribute("error.type", err.getClass.getSimpleName)) *>
                  span.addAttribute(Attribute("error.message", McpError.describe(err))) *>
                  Concurrent[F].raiseError(err)
          yield result

    private def requestJson(method: String, params: Json = Json.obj()): F[Json] =
      request(method, params, Concurrent[F].pure)

    private def cursorParams(cursor: Option[String]): Json =
      cursor match
        case Some(c) => Json.obj("cursor" -> Json.fromString(c))
        case None    => Json.obj()

    /** Every page in turn. A server that sends a cursor it has sent before would keep us going
      * round forever.
      */
    private def paginate[A](fetch: Option[String] => F[(List[A], Option[String])]): F[List[A]] =
      def loop(cursor: Option[String], seen: Set[String], pages: List[List[A]]): F[List[A]] =
        fetch(cursor).flatMap: (items, nextCursor) =>
          val all = items :: pages
          nextCursor match
            case Some(c) if seen(c) =>
              Concurrent[F].raiseError(
                McpError.InternalError(s"The server's pages never end: it sent cursor '$c' twice")
              )
            case Some(c) => loop(nextCursor, seen + c, all)
            case None    => Concurrent[F].pure(all.reverse.flatten)
      loop(None, Set.empty, Nil)

    def listTools(cursor: Option[String] = None): F[(List[Tool], Option[String])] =
      request(
        McpMethod.ToolsList,
        cursorParams(cursor),
        json =>
          for
            listed <- json.hcursor.get[List[Tool]]("tools").liftTo[F]
            // SEP-2243: a tool whose x-mcp-header annotations are invalid MUST be ignored; the
            // others stay usable.
            tools = listed.filter(t => McpHeaders.params(t.inputSchema).isRight)
            _ <- toolsListed(tools)
            next = json.hcursor.get[String]("nextCursor").toOption
          yield (tools, next)
      )

    def listAllTools: F[List[Tool]] = paginate(listTools)

    private def toolCallParams[A: Encoder](name: String, arguments: A): Json =
      Json.obj("name" -> Json.fromString(name), "arguments" -> Encoder[A].apply(arguments))

    def callTool[A: Encoder](name: String, arguments: A): F[ToolResult] =
      request(McpMethod.ToolsCall, toolCallParams(name, arguments), _.as[ToolResult].liftTo[F])

    def callTool[A: Encoder](
        name: String,
        arguments: A,
        onProgress: ProgressParams => F[Unit]
    ): F[ToolResult] =
      request(
        McpMethod.ToolsCall,
        toolCallParams(name, arguments),
        _.as[ToolResult].liftTo[F],
        Some(onProgress)
      )

    def listResources(cursor: Option[String] = None): F[(List[Resource], Option[String])] =
      request(
        McpMethod.ResourcesList,
        cursorParams(cursor),
        json =>
          for
            resources <- json.hcursor.get[List[Resource]]("resources").liftTo[F]
            next = json.hcursor.get[String]("nextCursor").toOption
          yield (resources, next)
      )

    def listAllResources: F[List[Resource]] = paginate(listResources)

    def listResourceTemplates(
        cursor: Option[String] = None
    ): F[(List[ResourceTemplate], Option[String])] =
      request(
        McpMethod.ResourcesTemplatesList,
        cursorParams(cursor),
        json =>
          for
            templates <- json.hcursor.get[List[ResourceTemplate]]("resourceTemplates").liftTo[F]
            next = json.hcursor.get[String]("nextCursor").toOption
          yield (templates, next)
      )

    def listAllResourceTemplates: F[List[ResourceTemplate]] = paginate(listResourceTemplates)

    def readResource(uri: String): F[ResourceContent] =
      readResourceContents(uri).flatMap(_.headOption.liftTo[F](McpError.ResourceNotFound(uri)))

    def readResourceContents(uri: String): F[List[ResourceContent]] =
      request(
        McpMethod.ResourcesRead,
        Json.obj("uri" -> Json.fromString(uri)),
        _.hcursor.get[List[ResourceContent]]("contents").liftTo[F]
      )

    private def legacyOnly(method: String, alternative: String): F[Unit] =
      Concurrent[F].raiseError(
        McpError.MethodNotSupported(s"$method (stateless connection: use $alternative)")
      )

    def subscribeResource(uri: String): F[Unit] =
      if isStateless then legacyOnly(McpMethod.ResourcesSubscribe, "listen")
      else requestJson(McpMethod.ResourcesSubscribe, Json.obj("uri" -> Json.fromString(uri))).void

    def unsubscribeResource(uri: String): F[Unit] =
      if isStateless then legacyOnly(McpMethod.ResourcesUnsubscribe, "listen")
      else requestJson(McpMethod.ResourcesUnsubscribe, Json.obj("uri" -> Json.fromString(uri))).void

    def listPrompts(cursor: Option[String] = None): F[(List[Prompt], Option[String])] =
      request(
        McpMethod.PromptsList,
        cursorParams(cursor),
        json =>
          for
            prompts <- json.hcursor.get[List[Prompt]]("prompts").liftTo[F]
            next = json.hcursor.get[String]("nextCursor").toOption
          yield (prompts, next)
      )

    def listAllPrompts: F[List[Prompt]] = paginate(listPrompts)

    def getPrompt[A: Encoder](name: String, arguments: A): F[GetPromptResult] =
      request(
        McpMethod.PromptsGet,
        Json.obj("name" -> Json.fromString(name), "arguments" -> Encoder[A].apply(arguments)),
        _.as[GetPromptResult].liftTo[F]
      )

    def complete(params: CompleteParams): F[Completion] =
      request(
        McpMethod.CompletionComplete,
        params.asJson,
        _.as[CompleteResult].liftTo[F].map(_.completion)
      )

    def setLogLevel(level: LogLevel): F[Unit] =
      stateless match
        // Stateless: the level rides on each later request's _meta.
        case Some(st) => st.logLevel.set(Some(level))
        case None => requestJson(McpMethod.LoggingSetLevel, Json.obj("level" -> level.asJson)).void

    private def taskParams(taskId: String): Json =
      Json.obj("taskId" -> Json.fromString(taskId))

    def callToolTask[A: Encoder](
        name: String,
        arguments: A,
        ttl: Option[FiniteDuration] = None
    ): F[Task] =
      request(
        McpMethod.ToolsCall,
        toolCallParams(name, arguments)
          .deepMerge(Json.obj("task" -> TaskMetadata(ttl.map(_.toMillis)).asJson)),
        _.as[CreateTaskResult].liftTo[F].map(_.task)
      )

    def getTask(taskId: String): F[Task] =
      request(McpMethod.TasksGet, taskParams(taskId), _.as[Task].liftTo[F])

    def taskResult(taskId: String): F[ToolResult] =
      request(McpMethod.TasksResult, taskParams(taskId), _.as[ToolResult].liftTo[F])

    def cancelTask(taskId: String): F[Task] =
      request(McpMethod.TasksCancel, taskParams(taskId), _.as[Task].liftTo[F])

    def listTasks(cursor: Option[String] = None): F[(List[Task], Option[String])] =
      request(
        McpMethod.TasksList,
        cursorParams(cursor),
        _.as[ListTasksResult].liftTo[F].map(r => (r.tasks, r.nextCursor))
      )

    object tasks extends TaskClient[F]:
      def offered: Boolean = stateless.isDefined && TasksExtension.offeredBy(serverCapabilities)

      private def modern[A](method: String, params: Json)(decode: Json => F[A]): F[A] =
        stateless match
          case Some(st) => statelessRequest(st, method, params, None, true).flatMap(decode)
          case None     =>
            McpError
              .InvalidRequest(
                s"$method: the tasks extension needs a 2026-07-28 connection; use callToolTask"
              )
              .raiseError[F, A]

      def callTool[A: Encoder](name: String, arguments: A): F[ToolCallOutcome] =
        modern(McpMethod.ToolsCall, toolCallParams(name, arguments)) { json =>
          ResultType.fromWire(json.hcursor.get[String](ResultType.Field).toOption) match
            case Right(ResultType.Task) =>
              json.as[TaskInfo].liftTo[F].map(ToolCallOutcome.Created(_))
            case _ => json.as[ToolResult].liftTo[F].map(ToolCallOutcome.Completed(_))
        }

      def get(taskId: String): F[DetailedTask] =
        modern(McpMethod.TasksGet, taskParams(taskId))(_.as[DetailedTask].liftTo[F])

      def update(taskId: String, responses: InputResponses): F[Unit] =
        modern(
          McpMethod.TasksUpdate,
          taskParams(taskId).deepMerge(Json.obj("inputResponses" -> Json.fromFields(responses)))
        )(_ => Concurrent[F].unit)

      def cancel(taskId: String): F[Unit] =
        modern(McpMethod.TasksCancel, taskParams(taskId))(_ => Concurrent[F].unit)

      def await(taskId: String, pollInterval: Option[FiniteDuration] = None)(using
          T: cats.effect.Temporal[F]
      ): F[ToolResult] =
        get(taskId).flatMap { task =>
          task.status match
            case TaskStatus.Completed =>
              task.toolResult
                .getOrElse(Left(DecodingFailure("completed task without a result", Nil)))
                .liftTo[F]
            case TaskStatus.Failed =>
              val error = task.error.getOrElse(JsonRpcError.internalError("task failed"))
              T.raiseError(McpError.fromJsonRpcError(error))
            case TaskStatus.Cancelled =>
              T.raiseError(McpError.InternalError(s"Task $taskId was cancelled"))
            case TaskStatus.InputRequired =>
              val requests = task.inputRequests.getOrElse(Map.empty).toList
              val fulfil   = stateless
                .map(_.fulfil)
                .getOrElse((_: InputRequest) =>
                  T.raiseError[Json](McpError.InternalError("no input handlers"))
                )
              requests.traverse((key, r) => fulfil(r).tupleLeft(key)).flatMap { answers =>
                update(taskId, answers.toMap) *> await(taskId, pollInterval)
              }
            case TaskStatus.Working =>
              val interval = pollInterval
                .orElse(task.task.pollIntervalMs.map(ms => FiniteDuration(ms, "ms")))
                .getOrElse(FiniteDuration(1, "s"))
              T.sleep(interval) *> await(taskId, pollInterval)
        }

    def ping: F[Unit] =
      if isStateless then requestJson(McpMethod.ServerDiscover).void
      else requestJson(McpMethod.Ping).void

    def listen(filter: SubscriptionFilter): Stream[F, ServerNotification] =
      stateless match
        case None =>
          Stream.raiseError[F](McpError.MethodNotSupported(McpMethod.SubscriptionsListen))
        case Some(st) =>
          Stream.eval((nextId, st.version.get).tupled).flatMap { (id, version) =>
            val meta = RequestMeta(version, st.capabilities, Some(st.clientInfo)).asJson
            val req  = JsonRpcRequest(
              id,
              McpMethod.SubscriptionsListen,
              Some(Json.obj("notifications" -> filter.asJson, "_meta" -> meta))
            )
            st.openListen(req).flatMap {
              case n: JsonRpcNotification if n.method != McpMethod.SubscriptionsAcknowledged =>
                Stream.emit(ServerNotification.fromJsonRpc(n))
              case JsonRpcErrorResponse(_, error) =>
                Stream.raiseError[F](McpError.fromJsonRpcError(error, id))
              case _ => Stream.empty
            }
          }

    def cancel(requestId: RequestId, reason: Option[String] = None): F[Unit] =
      for
        tokenOpt <- inFlightRequests.get.map(_.get(requestId))
        _        <- tokenOpt.traverse_(_.complete(()).void.handleErrorWith(_ => Concurrent[F].unit))
        _        <- sendNotification(
          JsonRpcNotification(
            McpMethod.Cancelled,
            Some(CancelledParams(requestId, reason).asJson)
          )
        )
      yield ()
