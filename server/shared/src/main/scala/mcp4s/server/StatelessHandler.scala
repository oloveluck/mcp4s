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

import cats.effect.{Async, Ref, Resource}
import cats.effect.std.SecureRandom
import cats.effect.syntax.spawn.*
import cats.syntax.all.*
import fs2.Stream
import fs2.concurrent.Topic
import io.circe.{Decoder, Json, JsonObject}
import io.circe.syntax.*
import org.typelevel.otel4s.Attribute
import org.typelevel.otel4s.trace.Tracer
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given
import scodec.bits.ByteVector

import scala.concurrent.duration.*

/** Settings for serving the stateless protocol (2026-07-28).
  *
  * @param cacheHints
  *   `ttlMs`/`cacheScope` attached to cacheable results (`server/discover`, the list methods and
  *   `resources/read`)
  * @param requestStateKey
  *   HMAC key protecting multi round-trip `requestState`. `None` draws a random key at startup,
  *   which is right for a single instance; give every instance behind a load balancer the same key
  *   so any of them can continue a round trip another one started.
  * @param requestStateTtl
  *   how long a client may take to answer an `input_required` result
  * @param identifyServer
  *   include `io.modelcontextprotocol/serverInfo` in every result's `_meta`
  */
final case class StatelessConfig(
    cacheHints: CacheHints = CacheHints.default,
    requestStateKey: Option[ByteVector] = None,
    requestStateTtl: FiniteDuration = 10.minutes,
    identifyServer: Boolean = true
)

object StatelessConfig:
  val default: StatelessConfig = StatelessConfig()

/** Serves requests of the stateless protocol revision (2026-07-28).
  *
  * There is no session: each request carries its protocol version and client capabilities in
  * `_meta`, and is answered from that alone. One handler serves every client of a server, on every
  * transport. Server-to-client requests (sampling, elicitation, roots) become multi round-trip
  * `input_required` results, with the answers gathered so far carried in an HMAC-protected
  * `requestState`; change notifications are delivered on `subscriptions/listen` streams.
  *
  * Transports decide which requests are modern ([[StatelessHandler.isModern]]) and route the rest
  * to a legacy session.
  */
final class StatelessHandler[F[_]] private (
    server: Server[F],
    config: StatelessConfig,
    stateKey: Array[Byte],
    changes: Topic[F, StatelessHandler.Change],
    tracer: Tracer[F]
)(using F: Async[F]):
  import StatelessHandler.*

  /** Handle one modern request. `emit` delivers request-scoped notifications (progress, log
    * messages) on the request's own response stream; transports without one may drop them.
    */
  def handle(request: JsonRpcRequest, emit: JsonRpcMessage => F[Unit]): F[Outcome[F]] =
    tracer
      .span(
        "mcp.request",
        Attribute("mcp.method", request.method),
        Attribute("mcp.request_id", request.id.toString),
        Attribute("mcp.protocol", "stateless")
      )
      .surround {
        RequestMeta.parse(request.params) match
          case Left(err) => failure(request.id, err).pure[F]
          case Right(meta) if !McpVersion.isModern(meta.protocolVersion) =>
            failure(
              request.id,
              McpError.UnsupportedProtocolVersion(meta.protocolVersion, McpVersion.Supported)
            ).pure[F]
          case Right(meta) =>
            route(request, meta, emit).handleError(err => failure(request.id, err))
      }

  private def route(
      request: JsonRpcRequest,
      meta: RequestMeta,
      emit: JsonRpcMessage => F[Unit]
  ): F[Outcome[F]] =
    val params                              = request.params.getOrElse(Json.obj())
    val caps                                = server.capabilities
    def reply(json: F[Json]): F[Outcome[F]] =
      json.map(result => Outcome.Reply(JsonRpcResponse(request.id, result), HttpStatus.Ok))
    def need(present: Boolean): F[Unit] =
      F.raiseUnless(present)(McpError.MethodNotFound(request.method))
    request.method match
      case McpMethod.ServerDiscover =>
        reply(discover.asJson.pure[F].map(complete(_, cacheable = true)))

      case McpMethod.ToolsList =>
        reply(
          need(caps.tools.isDefined) *>
            server.listTools.map(t => complete(Json.obj("tools" -> t.asJson), cacheable = true))
        )

      case McpMethod.ToolsCall =>
        reply(need(caps.tools.isDefined) *> {
          val c = params.hcursor
          for
            name <- c.get[String]("name").liftTo[F]
            args <- c.get[Option[Json]]("arguments").map(_.getOrElse(Json.obj())).liftTo[F]
            json <- withInputs(request, meta, emit, name, args)(ctx =>
              server.callToolWithContext(name, args, ctx).map(_.asJson)
            )
          yield json
        })

      case McpMethod.ResourcesList =>
        reply(
          need(caps.resources.isDefined) *> server.listResources.map(r =>
            complete(Json.obj("resources" -> r.asJson), cacheable = true)
          )
        )

      case McpMethod.ResourcesTemplatesList =>
        reply(
          need(caps.resources.isDefined) *> server.listResourceTemplates.map(t =>
            complete(Json.obj("resourceTemplates" -> t.asJson), cacheable = true)
          )
        )

      case McpMethod.ResourcesRead =>
        reply(
          need(caps.resources.isDefined) *>
            params.hcursor
              .get[String]("uri")
              .liftTo[F]
              .flatMap(server.readResource)
              .map(c => complete(Json.obj("contents" -> List(c).asJson), cacheable = true))
        )

      case McpMethod.PromptsList =>
        reply(
          need(caps.prompts.isDefined) *> server.listPrompts.map(p =>
            complete(Json.obj("prompts" -> p.asJson), cacheable = true)
          )
        )

      case McpMethod.PromptsGet =>
        reply(need(caps.prompts.isDefined) *> {
          val c = params.hcursor
          for
            name <- c.get[String]("name").liftTo[F]
            args <- c.get[Option[Map[String, String]]]("arguments").liftTo[F]
            json <- withInputs(request, meta, emit, name, args.asJson)(ctx =>
              server.getPromptWithContext(name, args.getOrElse(Map.empty), ctx).map(_.asJson)
            )
          yield json
        })

      case McpMethod.CompletionComplete =>
        reply(
          need(caps.completions.isDefined) *>
            params
              .as[CompleteParams]
              .liftTo[F]
              .flatMap(server.complete)
              .map(c => complete(CompleteResult(c).asJson, cacheable = false))
        )

      case McpMethod.SubscriptionsListen =>
        params.hcursor
          .get[Option[SubscriptionFilter]]("notifications")
          .liftTo[F]
          .map(filter => Outcome.Listen(request.id, listen(request.id, filter)))

      // Includes everything the stateless revision removed: initialize, ping,
      // logging/setLevel, resources/subscribe and resources/unsubscribe, and the tasks methods
      // (now an extension this server does not offer on the stateless protocol).
      case other => McpError.MethodNotFound(other).raiseError[F, Outcome[F]]

  /** The `server/discover` result. Tasks moved out of the core protocol, so they are not advertised
    * here.
    */
  def discover: DiscoverResult =
    DiscoverResult(
      supportedVersions = McpVersion.Supported,
      capabilities = server.capabilities.copy(tasks = None),
      serverInfo = Some(server.info),
      instructions = server.instructions
    )

  // === Results ===

  /** Mark a result `complete` and add the server's identity and, if cacheable, caching hints. */
  private def complete(result: Json, cacheable: Boolean): Json =
    val obj    = result.asObject.getOrElse(JsonObject.empty)
    val meta   = obj("_meta").flatMap(_.asObject).getOrElse(JsonObject.empty)
    val tagged =
      if config.identifyServer then meta.add(McpMeta.ServerInfo, server.info.asJson) else meta
    val withMeta =
      if tagged.isEmpty then obj.remove("_meta") else obj.add("_meta", Json.fromJsonObject(tagged))
    val withCache =
      if cacheable then
        withMeta
          .add("ttlMs", Json.fromLong(config.cacheHints.ttlMs))
          .add("cacheScope", config.cacheHints.cacheScope.asJson)
      else withMeta
    Json.fromJsonObject(withCache.add(ResultType.Field, (ResultType.Complete: ResultType).asJson))

  private def failure(id: RequestId, err: Throwable): Outcome[F] =
    val error = err match
      case e: McpError                 => McpError.toJsonRpcError(e)
      case e: io.circe.DecodingFailure => JsonRpcError.invalidParams(e.getMessage)
      case e => JsonRpcError.internalError(Option(e.getMessage).getOrElse(e.toString))
    Outcome.Reply(JsonRpcErrorResponse(id, error), HttpStatus.of(error.code, err))

  // === Multi round-trip requests ===

  /** Run `body` with a context that answers input requests from the client's `inputResponses` and
    * the verified `requestState`, turning any still-unanswered ones into an `input_required`
    * result.
    */
  private def withInputs(
      request: JsonRpcRequest,
      meta: RequestMeta,
      emit: JsonRpcMessage => F[Unit],
      target: String,
      arguments: Json
  )(body: ToolContext[F] => F[Json]): F[Json] =
    val params  = request.params.getOrElse(Json.obj()).hcursor
    val binding = RequestState.binding(request.method, target, arguments)
    for
      now   <- F.realTime.map(_.toMillis)
      prior <- params.get[Option[String]]("requestState").liftTo[F].flatMap {
        case None        => Map.empty[String, Json].pure[F]
        case Some(token) =>
          RequestState.decode(token, stateKey, binding, now).map(_.answers).liftTo[F]
      }
      responses <- params.downField("inputResponses").focus match
        case None                          => Map.empty[String, Json].pure[F]
        case Some(j) if j.isNull           => Map.empty[String, Json].pure[F]
        case Some(j) if j.asObject.isEmpty =>
          McpError
            .InvalidParams("inputResponses must be an object")
            .raiseError[F, Map[String, Json]]
        case Some(j) => j.asObject.get.toMap.pure[F]
      ctx    <- InputContext.create(request.id, meta, prior ++ responses, emit)
      result <- body(ctx).attempt
      needed <- ctx.pending
      json   <-
        if needed.nonEmpty then
          ctx.consumed.map { answered =>
            val state = RequestState(binding, now + config.requestStateTtl.toMillis, answered)
            InputRequiredResult(Some(needed), Some(RequestState.encode(state, stateKey))).asJson
          }
        else result.liftTo[F].map(complete(_, cacheable = false))
    yield json

  // === Subscriptions ===

  private def listen(
      id: RequestId,
      requested: Option[SubscriptionFilter]
  ): Stream[F, JsonRpcMessage] =
    val filter = requested.getOrElse(SubscriptionFilter()).honoredBy(server.capabilities)
    val tag    = Json.obj(McpMeta.SubscriptionId -> id.asJson)
    def notify(method: String, fields: (String, Json)*) =
      JsonRpcNotification(method, Some(Json.obj((("_meta" -> tag) +: fields)*)))
    val ack = notify(McpMethod.SubscriptionsAcknowledged, "notifications" -> filter.asJson)
    val forward: Change => Option[JsonRpcMessage] =
      case Left(ListChange.Tools) if filter.wantsToolsListChanged =>
        Some(notify(ListChange.Tools.notificationMethod))
      case Left(ListChange.Prompts) if filter.wantsPromptsListChanged =>
        Some(notify(ListChange.Prompts.notificationMethod))
      case Left(ListChange.Resources) if filter.wantsResourcesListChanged =>
        Some(notify(ListChange.Resources.notificationMethod))
      case Right(uri) if filter.wantsResource(uri) =>
        Some(notify(McpMethod.ResourcesUpdated, "uri" -> Json.fromString(uri)))
      case _ => None
    // Subscribe before acknowledging: a client may change a list as soon as it sees the
    // acknowledgement, and that change must reach this stream.
    Stream.resource(changes.subscribeAwait(ListenBuffer)).flatMap { subscription =>
      Stream.emit(ack) ++ subscription.map(forward).unNone
    }

object StatelessHandler:

  /** The HTTP status a Streamable HTTP transport answers with. */
  enum HttpStatus:
    case Ok, BadRequest, NotFound

  object HttpStatus:
    /** 400 for malformed `_meta` and the stateless revision's own errors, 404 for unknown methods.
      */
    def of(code: Int, err: Throwable): HttpStatus =
      if code == JsonRpcErrorCode.MethodNotFound then NotFound
      else if JsonRpcErrorCode.Modern.contains(code) then BadRequest
      else
        err match
          case McpError.InvalidParams(detail) if detail.startsWith("Invalid request _meta") =>
            BadRequest
          case _ => Ok

  /** What a transport sends back for a modern request. */
  enum Outcome[F[_]]:
    /** A single response (result or error). */
    case Reply(message: JsonRpcMessage, status: HttpStatus)

    /** A `subscriptions/listen` stream: the acknowledgement, then notifications until the client
      * cancels it.
      */
    case Listen(id: RequestId, notifications: Stream[F, JsonRpcMessage])

  /** A list change, or the URI of an updated resource. */
  private[server] type Change = Either[ListChange, String]

  /** Changes buffered per listen stream before a slow reader holds up the others. */
  private val ListenBuffer = 256

  /** A handler for `server`. While the resource is open, the handler follows the server's list and
    * resource changes, so a listen stream gets every change made after its acknowledgement.
    */
  def apply[F[_]: Async](server: Server[F], config: StatelessConfig = StatelessConfig.default)(using
      tracer: Tracer[F]
  ): Resource[F, StatelessHandler[F]] =
    val key = config.requestStateKey match
      case Some(k) => k.toArray.pure[F]
      case None    => SecureRandom.javaSecuritySecureRandom[F].flatMap(_.nextBytes(32))
    for
      stateKey <- Resource.eval(key)
      changes  <- Resource.eval(Topic[F, Change])
      _        <- server.listChanges
        .map(Left(_))
        .merge(server.resourceChanges.map(Right(_)))
        .evalMap(changes.publish1)
        .compile
        .drain
        .background
    yield new StatelessHandler(server, config, stateKey, changes, tracer)

  /** Whether a request uses the stateless revision: it is one of the methods that only exist there,
    * or it carries modern per-request `_meta`. Everything else belongs to a legacy session.
    */
  def isModern(request: JsonRpcRequest): Boolean =
    request.method == McpMethod.ServerDiscover ||
      request.method == McpMethod.SubscriptionsListen ||
      RequestMeta.isPresent(request.params)

  /** The [[ToolContext]] of one modern request. Input requests are answered from `answers`;
    * unanswered ones are recorded and end the round with an `input_required` result.
    */
  final private class InputContext[F[_]](
      reqId: RequestId,
      meta: RequestMeta,
      answers: Map[String, Json],
      emit: JsonRpcMessage => F[Unit],
      pendingRef: Ref[F, Map[String, InputRequest]],
      consumedRef: Ref[F, Set[String]],
      counter: Ref[F, Int]
  )(using F: Async[F])
      extends ToolContext[F]:

    def requestId: RequestId                   = reqId
    def clientCapabilities: ClientCapabilities = meta.clientCapabilities

    def pending: F[Map[String, InputRequest]] = pendingRef.get

    /** The answers this round actually used: what the next round's `requestState` keeps. */
    def consumed: F[Map[String, Json]] =
      consumedRef.get.map(keys => answers.view.filterKeys(keys).toMap)

    def inputs(requests: Map[String, InputRequest]): F[InputResponses] =
      val unsupported = requests.values.filterNot(_.supportedBy(meta.clientCapabilities))
      if unsupported.nonEmpty then
        val required = unsupported.map(_.requiredCapability).reduce(mergeCaps)
        F.raiseError(McpError.MissingRequiredClientCapability(required))
      else
        // An answer counts only if it has the shape its request's result type requires; a
        // malformed one is asked for again rather than handed to the handler.
        val (answered, missing) =
          requests.partition((k, request) => answers.get(k).exists(isValidAnswer(request, _)))
        consumedRef.update(_ ++ answered.keySet) *> {
          if missing.isEmpty then answered.map((k, _) => k -> answers(k)).pure[F]
          else pendingRef.update(_ ++ missing) *> F.raiseError(InputRequired)
        }

    private def isValidAnswer(request: InputRequest, answer: Json): Boolean =
      request match
        case InputRequest.Elicit(_) => answer.as[ElicitResult].isRight
        case InputRequest.Sample(_) => answer.as[CreateMessageResult].isRight
        case InputRequest.ListRoots => answer.as[ListRootsResult].isRight

    private def single[A: Decoder](prefix: String, request: InputRequest): F[A] =
      counter.getAndUpdate(_ + 1).flatMap { n =>
        val key = s"$prefix-${n + 1}"
        inputs(Map(key -> request)).flatMap { got =>
          got(key)
            .as[A]
            .leftMap(e => McpError.InvalidParams(s"inputResponses.$key: ${e.getMessage}"))
            .liftTo[F]
        }
      }

    val sampling: SamplingRequester[F] = new SamplingRequester[F]:
      val supportsSampling: Boolean = meta.clientCapabilities.sampling.isDefined
      def createMessage(params: CreateMessageParams): F[CreateMessageResult] =
        single[CreateMessageResult]("sampling", InputRequest.Sample(params))

    val elicitation: ElicitationRequester[F] = new ElicitationRequester[F]:
      val supportsElicitation: Boolean = meta.clientCapabilities.elicitation.isDefined
      def elicit(params: ElicitParams): F[ElicitResult] =
        single[ElicitResult]("elicitation", InputRequest.Elicit(params))

    def listRoots: F[ListRootsResult] = single[ListRootsResult]("roots", InputRequest.ListRoots)

    def progress(value: Double, total: Option[Double]): F[Unit] =
      meta.progressToken.traverse_ { token =>
        emit(
          JsonRpcNotification(
            McpMethod.Progress,
            Some(ProgressParams(token, value, total).asJson)
          )
        )
      }

    // Without a requested level the server MUST NOT send log messages for the request.
    def log(level: LogLevel, message: String, data: Option[Json]): F[Unit] =
      meta.logLevel.traverse_ { min =>
        F.whenA(level.ordinal >= min.ordinal) {
          emit(
            JsonRpcNotification(
              McpMethod.LoggingMessage,
              Some(LogMessage(level, None, LogPayload(message, data)).asJson)
            )
          )
        }
      }

  private object InputContext:
    def create[F[_]: Async](
        reqId: RequestId,
        meta: RequestMeta,
        answers: Map[String, Json],
        emit: JsonRpcMessage => F[Unit]
    ): F[InputContext[F]] =
      (
        Ref.of[F, Map[String, InputRequest]](Map.empty),
        Ref.of[F, Set[String]](Set.empty),
        Ref.of[F, Int](0)
      ).mapN((p, c, n) => new InputContext(reqId, meta, answers, emit, p, c, n))

  /** Ends a round early: the handler asked for input the client has not provided yet. The context
    * records what is missing, so the round ends with `input_required` even if a handler catches
    * this error.
    */
  private case object InputRequired
      extends Exception("Input required from the client")
      with scala.util.control.NoStackTrace

  private def mergeCaps(a: ClientCapabilities, b: ClientCapabilities): ClientCapabilities =
    ClientCapabilities(
      roots = a.roots.orElse(b.roots),
      sampling = a.sampling.orElse(b.sampling),
      elicitation = a.elicitation.orElse(b.elicitation)
    )

/** Shapes a log message's payload: when both a message and structured data are given, the message
  * is folded into the data rather than dropped.
  */
private[server] object LogPayload:
  def apply(message: String, data: Option[Json]): Json =
    data match
      case None                       => Json.fromString(message)
      case Some(d) if message.isEmpty => d
      case Some(d)                    =>
        d.asObject match
          case Some(obj) if !obj.contains("message") =>
            Json.fromJsonObject(("message" -> Json.fromString(message)) +: obj)
          case Some(_) => d
          case None    => Json.obj("message" -> Json.fromString(message), "data" -> d)
