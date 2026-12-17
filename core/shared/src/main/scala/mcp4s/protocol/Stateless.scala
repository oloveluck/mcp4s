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

package mcp4s.protocol

import io.circe.Json

// Protocol types introduced by the stateless revision (2026-07-28): per-request metadata,
// server/discover, multi round-trip requests, caching hints and subscriptions/listen.
// Spec ref: https://modelcontextprotocol.io/specification/2026-07-28/changelog

/** Reserved `_meta` keys. Spec ref: basic/index#_meta */
object McpMeta:
  val ProtocolVersion: String    = "io.modelcontextprotocol/protocolVersion"
  val ClientInfo: String         = "io.modelcontextprotocol/clientInfo"
  val ClientCapabilities: String = "io.modelcontextprotocol/clientCapabilities"
  val LogLevel: String           = "io.modelcontextprotocol/logLevel"
  val ServerInfo: String         = "io.modelcontextprotocol/serverInfo"
  val SubscriptionId: String     = "io.modelcontextprotocol/subscriptionId"
  val ProgressToken: String      = "progressToken"

  /** Keys whose presence marks a request as using the stateless (modern) protocol. */
  val RequestKeys: Set[String] = Set(ProtocolVersion, ClientInfo, ClientCapabilities)

/** The per-request protocol fields every modern request carries in `params._meta`.
  *
  * @param protocolVersion
  *   the protocol version this request uses
  * @param clientCapabilities
  *   the capabilities the client offers for this request
  * @param clientInfo
  *   the client's self-reported identity (a SHOULD; never required)
  * @param logLevel
  *   the minimum level of `notifications/message` the server may emit for this request; without it
  *   the server sends no log messages at all
  * @param progressToken
  *   opts this request into `notifications/progress`
  */
final case class RequestMeta(
    protocolVersion: String,
    clientCapabilities: ClientCapabilities,
    clientInfo: Option[ClientInfo] = None,
    logLevel: Option[LogLevel] = None,
    progressToken: Option[RequestId] = None
)

/** Interpretation of a result's `resultType`. Spec ref: basic/index#resulttype */
enum ResultType:
  case Complete, InputRequired

  /** A task was created in place of the result (the tasks extension). */
  case Task

object ResultType:
  val Field: String = "resultType"

  def wire(rt: ResultType): String = rt match
    case Complete      => "complete"
    case InputRequired => "input_required"
    case Task          => "task"

  /** Earlier revisions omit the field, which means `complete`. Unknown values are invalid. */
  def fromWire(value: Option[String]): Either[String, ResultType] = value match
    case None | Some("complete") => Right(Complete)
    case Some("input_required")  => Right(InputRequired)
    case Some("task")            => Right(Task)
    case Some(other)             => Left(s"Unknown resultType: $other")

/** A server-to-client request embedded in an [[InputRequiredResult]]. Spec ref:
  * basic/patterns/mrtr#inputrequests
  */
enum InputRequest:
  /** `elicitation/create`: ask the user for input. */
  case Elicit(params: ElicitParams)

  /** `sampling/createMessage`: ask the client's LLM for a completion (deprecated feature). */
  case Sample(params: CreateMessageParams)

  /** `roots/list`: ask for the client's root directories (deprecated feature). */
  case ListRoots

  def method: String = this match
    case Elicit(_) => McpMethod.ElicitationCreate
    case Sample(_) => McpMethod.SamplingCreateMessage
    case ListRoots => McpMethod.RootsList

  /** The client capability a server must see declared before sending this request. */
  def requiredCapability: ClientCapabilities = this match
    case Elicit(_) => ClientCapabilities(elicitation = Some(ElicitationCapability()))
    case Sample(_) => ClientCapabilities(sampling = Some(SamplingCapability()))
    case ListRoots => ClientCapabilities(roots = Some(RootsCapability()))

  /** Whether `caps` declares the capability this request needs. */
  def supportedBy(caps: ClientCapabilities): Boolean = this match
    case Elicit(_) => caps.elicitation.isDefined
    case Sample(_) => caps.sampling.isDefined
    case ListRoots => caps.roots.isDefined

/** The client's answer to one [[InputRequest]], kept as the raw result object and decoded by the
  * code that asked for it.
  */
type InputResponses = Map[String, Json]

/** An interim result asking the client to gather input and retry the original request.
  *
  * At least one of the two fields is present. `requestState` is opaque to the client, which echoes
  * it verbatim on the retry. Spec ref: basic/patterns/mrtr#inputrequiredresult
  */
final case class InputRequiredResult(
    inputRequests: Option[Map[String, InputRequest]] = None,
    requestState: Option[String] = None
)

/** Whether shared intermediaries may cache a result. Spec ref: server/utilities/caching */
enum CacheScope:
  case Public, Private

/** Caching hints carried by cacheable results (`server/discover`, the list methods and
  * `resources/read`).
  *
  * @param ttlMs
  *   how long, in milliseconds, the client may consider the result fresh; `0` means immediately
  *   stale
  */
final case class CacheHints(ttlMs: Long = 0L, cacheScope: CacheScope = CacheScope.Private):
  require(ttlMs >= 0, "ttlMs must be >= 0")

object CacheHints:
  val default: CacheHints = CacheHints()

/** Result of `server/discover`. The server's identity travels in the result `_meta`. Spec ref:
  * server/discover
  */
final case class DiscoverResult(
    supportedVersions: List[String],
    capabilities: ServerCapabilities,
    serverInfo: Option[ServerInfo] = None,
    instructions: Option[String] = None
)

/** The notification types a `subscriptions/listen` stream opts in to. Spec ref:
  * basic/patterns/subscriptions#notification-filter
  */
final case class SubscriptionFilter(
    toolsListChanged: Option[Boolean] = None,
    promptsListChanged: Option[Boolean] = None,
    resourcesListChanged: Option[Boolean] = None,
    resourceSubscriptions: Option[List[String]] = None
):
  def wantsToolsListChanged: Boolean      = toolsListChanged.contains(true)
  def wantsPromptsListChanged: Boolean    = promptsListChanged.contains(true)
  def wantsResourcesListChanged: Boolean  = resourcesListChanged.contains(true)
  def wantsResource(uri: String): Boolean = resourceSubscriptions.exists(_.contains(uri))

  /** Restrict this filter to what a server with `caps` can deliver. */
  def honoredBy(caps: ServerCapabilities): SubscriptionFilter =
    SubscriptionFilter(
      toolsListChanged =
        toolsListChanged.filter(_ => caps.tools.exists(_.listChanged.contains(true))),
      promptsListChanged =
        promptsListChanged.filter(_ => caps.prompts.exists(_.listChanged.contains(true))),
      resourcesListChanged =
        resourcesListChanged.filter(_ => caps.resources.exists(_.listChanged.contains(true))),
      resourceSubscriptions =
        resourceSubscriptions.filter(_ => caps.resources.exists(_.subscribe.contains(true)))
    )

/** Which server list changed; delivered to legacy sessions and `subscriptions/listen` streams. */
enum ListChange:
  case Tools, Prompts, Resources

  def notificationMethod: String = this match
    case Tools     => McpMethod.ToolsListChanged
    case Prompts   => McpMethod.PromptsListChanged
    case Resources => McpMethod.ResourcesListChanged

object RequestMeta:
  import io.circe.{Decoder, DecodingFailure}
  import Codecs.given

  /** Whether `params` carries any modern per-request `_meta` field: the request uses the stateless
    * protocol (and is malformed if a required field is missing).
    */
  def isPresent(params: Option[Json]): Boolean =
    params
      .flatMap(_.hcursor.downField("_meta").focus)
      .flatMap(_.asObject)
      .exists(obj => McpMeta.RequestKeys.exists(obj.contains))

  /** Read and validate the per-request fields. A missing or malformed required field is `-32602`.
    */
  def parse(params: Option[Json]): Either[McpError, RequestMeta] =
    val meta                    = params.getOrElse(Json.obj()).hcursor.downField("_meta")
    def invalid(detail: String) = McpError.InvalidParams(s"Invalid request _meta: $detail")
    def field[A: Decoder](key: String): Either[McpError, Option[A]] =
      meta.get[Option[A]](key).left.map((e: DecodingFailure) => invalid(s"$key: ${e.message}"))
    for
      _       <- meta.focus.flatMap(_.asObject).toRight(invalid("missing _meta"))
      version <- field[String](McpMeta.ProtocolVersion).flatMap(
        _.toRight(invalid(s"missing ${McpMeta.ProtocolVersion}"))
      )
      caps <- field[ClientCapabilities](McpMeta.ClientCapabilities).flatMap(
        _.toRight(invalid(s"missing ${McpMeta.ClientCapabilities}"))
      )
      info     <- field[ClientInfo](McpMeta.ClientInfo)
      level    <- field[LogLevel](McpMeta.LogLevel)
      progress <- field[RequestId](McpMeta.ProgressToken)
    yield RequestMeta(version, caps, info, level, progress)
