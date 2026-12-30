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

import io.circe.*
import io.circe.generic.semiauto.*
import io.circe.syntax.*

import scala.deriving.Mirror

/** Circe codecs for JSON-RPC and MCP protocol types Spec ref:
  * https://modelcontextprotocol.io/specification/2025-11-25/schema
  */
object Codecs:

  /** The standard derived object encoder used throughout: absent (null) optional fields are omitted
    * from the output, per the MCP wire convention.
    */
  private inline def derivedEncoder[A](using inline m: Mirror.Of[A]): Encoder[A] =
    deriveEncoder[A].mapJson(_.dropNullValues)

  /** An object of the given fields, leaving out the `null` ones (absent optional fields). */
  private def objWithoutNulls(fields: (String, Json)*): Json =
    Json.fromFields(fields.filterNot(_._2.isNull))

  // === RequestId ===

  given Encoder[RequestId] = Encoder.instance:
    case RequestId.StringId(s) => Json.fromString(s)
    case RequestId.NumberId(n) => Json.fromLong(n)
    case RequestId.NullId      => Json.Null

  given Decoder[RequestId] = Decoder.instance: cursor =>
    val id = cursor.value
    if id.isString then cursor.as[String].map(RequestId.StringId(_))
    else if id.isNull then Right(RequestId.NullId)
    else cursor.as[Long].map(RequestId.NumberId(_))

  // === JsonRpcError ===

  given Encoder[JsonRpcError] = derivedEncoder[JsonRpcError]
  given Decoder[JsonRpcError] = deriveDecoder

  // === JSON-RPC Messages ===

  // Note: `params` is added only when present rather than via dropNullValues, which
  // would also strip a legitimate `"id": null` (RequestId.NullId) and turn the
  // request into a notification on the wire.
  given Encoder[JsonRpcRequest] = Encoder.instance: req =>
    Json.fromFields(
      List(
        "jsonrpc" -> Json.fromString(req.jsonrpc),
        "id"      -> req.id.asJson,
        "method"  -> Json.fromString(req.method)
      ) ++ req.params.map("params" -> _)
    )

  given Decoder[JsonRpcRequest] = Decoder.instance: cursor =>
    for
      id     <- cursor.get[RequestId]("id")
      method <- cursor.get[String]("method")
      params <- cursor.get[Option[Json]]("params")
    yield JsonRpcRequest(id, method, params)

  given Encoder[JsonRpcNotification] = Encoder.instance: notif =>
    Json.fromFields(
      List(
        "jsonrpc" -> Json.fromString(notif.jsonrpc),
        "method"  -> Json.fromString(notif.method)
      ) ++ notif.params.map("params" -> _)
    )

  given Decoder[JsonRpcNotification] = Decoder.instance: cursor =>
    for
      method <- cursor.get[String]("method")
      params <- cursor.get[Option[Json]]("params")
    yield JsonRpcNotification(method, params)

  given Encoder[JsonRpcResponse] = Encoder.instance: resp =>
    Json.obj(
      "jsonrpc" -> Json.fromString(resp.jsonrpc),
      "id"      -> resp.id.asJson,
      "result"  -> resp.result
    )

  given Decoder[JsonRpcResponse] = Decoder.instance: cursor =>
    for
      id     <- cursor.get[RequestId]("id")
      result <- cursor.get[Json]("result")
    yield JsonRpcResponse(id, result)

  given Encoder[JsonRpcErrorResponse] = Encoder.instance: resp =>
    Json.obj(
      "jsonrpc" -> Json.fromString(resp.jsonrpc),
      "id"      -> resp.id.asJson,
      "error"   -> resp.error.asJson
    )

  given Decoder[JsonRpcErrorResponse] = Decoder.instance: cursor =>
    for
      id    <- cursor.getOrElse[RequestId]("id")(RequestId.NullId)
      error <- cursor.get[JsonRpcError]("error")
    yield JsonRpcErrorResponse(id, error)

  given Encoder[JsonRpcMessage] = Encoder.instance:
    case r: JsonRpcRequest       => r.asJson
    case n: JsonRpcNotification  => n.asJson
    case r: JsonRpcResponse      => r.asJson
    case e: JsonRpcErrorResponse => e.asJson

  given Decoder[JsonRpcMessage] = Decoder.instance: cursor =>
    val fields             = cursor.value.asObject.getOrElse(JsonObject.empty)
    def has(field: String) = fields.contains(field)

    (has("id"), has("method"), has("result"), has("error")) match
      case (true, true, false, false)  => cursor.as[JsonRpcRequest]
      case (false, true, false, false) => cursor.as[JsonRpcNotification]
      case (true, false, true, false)  => cursor.as[JsonRpcResponse]
      // An error about a request whose id could not be read may come without one.
      case (_, false, false, true) => cursor.as[JsonRpcErrorResponse]
      case _                       =>
        Left(DecodingFailure("Invalid JSON-RPC message structure", cursor.history))

  // === Common Types ===

  given Encoder[Icon] = derivedEncoder[Icon]
  given Decoder[Icon] = deriveDecoder

  given Encoder[Annotations] = derivedEncoder[Annotations]
  given Decoder[Annotations] = deriveDecoder

  // === MCP Types ===

  // ClientInfo is an alias of ServerInfo, so these givens cover both.
  given Encoder[ServerInfo] = derivedEncoder[ServerInfo]
  given Decoder[ServerInfo] = deriveDecoder

  // === Capabilities ===

  given Encoder[ToolsCapability] = derivedEncoder[ToolsCapability]
  given Decoder[ToolsCapability] = deriveDecoder

  given Encoder[ResourcesCapability] = derivedEncoder[ResourcesCapability]
  given Decoder[ResourcesCapability] = deriveDecoder

  given Encoder[PromptsCapability] = derivedEncoder[PromptsCapability]
  given Decoder[PromptsCapability] = deriveDecoder

  given Encoder[LoggingCapability] = Encoder.instance(_ => Json.obj())
  given Decoder[LoggingCapability] = Decoder.instance(_ => Right(LoggingCapability()))

  given Encoder[CompletionsCapability] = Encoder.instance(_ => Json.obj())
  given Decoder[CompletionsCapability] = Decoder.instance(_ => Right(CompletionsCapability()))

  // Server tasks
  given Encoder[ToolTaskRequests] = derivedEncoder[ToolTaskRequests]
  given Decoder[ToolTaskRequests] = deriveDecoder

  given Encoder[ServerTaskRequests] = derivedEncoder[ServerTaskRequests]
  given Decoder[ServerTaskRequests] = deriveDecoder

  given Encoder[ServerTasksCapability] = derivedEncoder[ServerTasksCapability]
  given Decoder[ServerTasksCapability] = deriveDecoder

  given Encoder[ServerCapabilities] = derivedEncoder[ServerCapabilities]
  given Decoder[ServerCapabilities] = deriveDecoder

  // Client tasks
  given Encoder[SamplingTaskRequests] = derivedEncoder[SamplingTaskRequests]
  given Decoder[SamplingTaskRequests] = deriveDecoder

  given Encoder[ElicitationTaskRequests] = derivedEncoder[ElicitationTaskRequests]
  given Decoder[ElicitationTaskRequests] = deriveDecoder

  given Encoder[ClientTaskRequests] = derivedEncoder[ClientTaskRequests]
  given Decoder[ClientTaskRequests] = deriveDecoder

  given Encoder[ClientTasksCapability] = derivedEncoder[ClientTasksCapability]
  given Decoder[ClientTasksCapability] = deriveDecoder

  given Encoder[ElicitationCapability] = derivedEncoder[ElicitationCapability]
  given Decoder[ElicitationCapability] = deriveDecoder

  given Encoder[RootsCapability] = derivedEncoder[RootsCapability]
  given Decoder[RootsCapability] = deriveDecoder

  given Encoder[SamplingCapability] = derivedEncoder[SamplingCapability]
  given Decoder[SamplingCapability] = deriveDecoder

  given Encoder[ClientCapabilities] = derivedEncoder[ClientCapabilities]
  given Decoder[ClientCapabilities] = deriveDecoder

  // === JSON Schema ===

  // A schema may say more than its fields can hold: other keywords, and other values for the known
  // ones, such as `"type": ["string", "null"]`. All of that is kept in `extra`, so that one unusual
  // schema neither fails a whole listing nor changes on its way through.

  private val ExtraField = "extra"

  private def withExtra[A](extra: A => Map[String, Json])(enc: Encoder.AsObject[A]): Encoder[A] =
    Encoder.instance { a =>
      val typed = enc.encodeObject(a).remove(ExtraField).filter((_, value) => !value.isNull)
      Json.fromJsonObject(
        extra(a).foldLeft(typed)((obj, kv) =>
          if obj.contains(kv._1) then obj else obj.add(kv._1, kv._2)
        )
      )
    }

  /** Reads the keywords of one schema, and remembers which of them a field could hold. */
  final private class Keywords(cursor: HCursor, obj: JsonObject):
    private var held = Set.empty[String]

    def get[A: Decoder](key: String): Option[A] =
      val value = cursor.get[Option[A]](key).toOption.flatten
      if value.isDefined then held += key
      value

    def rest: Map[String, Json] = obj.filterKeys(!held(_)).toMap

  given Encoder[JsonSchemaProperty] =
    withExtra[JsonSchemaProperty](_.extra)(deriveEncoder[JsonSchemaProperty])

  given schemaProperty: Decoder[JsonSchemaProperty] = Decoder.instance { cursor =>
    (cursor.value.asObject, cursor.value.asBoolean) match
      case (Some(obj), _) =>
        val k        = Keywords(cursor, obj)
        val property = JsonSchemaProperty(
          `type` = k.get[String]("type"),
          description = k.get[String]("description"),
          `enum` = k.get[List[String]]("enum"),
          default = k.get[Json]("default"),
          oneOf = k.get[List[Json]]("oneOf"),
          enumNames = k.get[List[String]]("enumNames"),
          items = k.get("items")(using schemaProperty),
          anyOf = k.get[List[Json]]("anyOf"),
          properties = k.get("properties")(using
            Decoder.decodeMap(using KeyDecoder.decodeKeyString, schemaProperty)
          ),
          required = k.get[List[String]]("required"),
          additionalProperties = k.get[Json]("additionalProperties"),
          `$ref` = k.get[String]("$ref")
        )
        Right(property.copy(extra = k.rest))
      // The schema `true` accepts everything, like `{}`; `false` accepts nothing.
      case (_, Some(true))  => Right(JsonSchemaProperty(None))
      case (_, Some(false)) => Right(JsonSchemaProperty(None, extra = Map("not" -> Json.obj())))
      case _                => Left(DecodingFailure("Expected a JSON Schema", cursor.history))
  }

  given Encoder[JsonSchema] =
    withExtra[JsonSchema](_.extra)(
      deriveEncoder[JsonSchema].mapJsonObject(o =>
        if o("type").contains(Json.fromString("")) then o.remove("type") else o
      )
    )

  given Decoder[JsonSchema] = Decoder.instance { cursor =>
    cursor.value.asObject.toRight(DecodingFailure("Expected a JSON Schema", cursor.history)).map {
      obj =>
        val k      = Keywords(cursor, obj)
        val schema = JsonSchema(
          `type` = k.get[String]("type").getOrElse(""),
          properties = k.get[Map[String, JsonSchemaProperty]]("properties"),
          required = k.get[List[String]]("required"),
          `$schema` = k.get[String]("$schema"),
          description = k.get[String]("description"),
          `enum` = k.get[List[String]]("enum"),
          oneOf = k.get[List[Json]]("oneOf"),
          items = k.get[JsonSchemaProperty]("items"),
          additionalProperties = k.get[Json]("additionalProperties"),
          `$defs` = k.get[Map[String, Json]]("$defs")
        )
        schema.copy(extra = k.rest)
    }
  }

  // === Tools ===

  given Encoder[ToolAnnotations] = derivedEncoder[ToolAnnotations]
  given Decoder[ToolAnnotations] = deriveDecoder

  given Encoder[TaskSupport] = Encoder.encodeString.contramap:
    case TaskSupport.Forbidden => "forbidden"
    case TaskSupport.Optional  => "optional"
    case TaskSupport.Required  => "required"

  given Decoder[TaskSupport] = Decoder.decodeString.emap:
    case "forbidden" => Right(TaskSupport.Forbidden)
    case "optional"  => Right(TaskSupport.Optional)
    case "required"  => Right(TaskSupport.Required)
    case other       => Left(s"Unknown task support: $other")

  given Encoder[ToolExecution] = derivedEncoder[ToolExecution]
  given Decoder[ToolExecution] = deriveDecoder

  given Encoder[Tool] = derivedEncoder[Tool]
  given Decoder[Tool] = deriveDecoder

  // === Content Types ===

  given Encoder[ContentType] = Encoder.encodeString.contramap:
    case ContentType.Text         => "text"
    case ContentType.Image        => "image"
    case ContentType.Audio        => "audio"
    case ContentType.Resource     => "resource"
    case ContentType.ResourceLink => "resource_link"

  given Decoder[ContentType] = Decoder.decodeString.emap:
    case "text"          => Right(ContentType.Text)
    case "image"         => Right(ContentType.Image)
    case "audio"         => Right(ContentType.Audio)
    case "resource"      => Right(ContentType.Resource)
    case "resource_link" => Right(ContentType.ResourceLink)
    case other           => Left(s"Unknown content type: $other")

  given Encoder[TextContent] = Encoder.instance: tc =>
    objWithoutNulls(
      "type"        -> Json.fromString("text"),
      "text"        -> Json.fromString(tc.text),
      "annotations" -> tc.annotations.asJson,
      "_meta"       -> tc._meta.asJson
    )

  given Encoder[ImageContent] = Encoder.instance: ic =>
    objWithoutNulls(
      "type"        -> Json.fromString("image"),
      "data"        -> Json.fromString(ic.data),
      "mimeType"    -> Json.fromString(ic.mimeType),
      "annotations" -> ic.annotations.asJson,
      "_meta"       -> ic._meta.asJson
    )

  given Encoder[AudioContent] = Encoder.instance: ac =>
    objWithoutNulls(
      "type"        -> Json.fromString("audio"),
      "data"        -> Json.fromString(ac.data),
      "mimeType"    -> Json.fromString(ac.mimeType),
      "annotations" -> ac.annotations.asJson,
      "_meta"       -> ac._meta.asJson
    )

  given Encoder[ResourceContentRef] = Encoder.instance: rc =>
    objWithoutNulls(
      "type"     -> Json.fromString("resource"),
      "resource" -> objWithoutNulls(
        "uri"      -> Json.fromString(rc.uri),
        "mimeType" -> rc.mimeType.fold(Json.Null)(Json.fromString),
        "text"     -> rc.text.fold(Json.Null)(Json.fromString),
        "blob"     -> rc.blob.fold(Json.Null)(Json.fromString),
        "_meta"    -> rc.resourceMeta.asJson
      ),
      "annotations" -> rc.annotations.asJson,
      "_meta"       -> rc._meta.asJson
    )

  given Encoder[ResourceLinkContent] = Encoder.instance: rl =>
    objWithoutNulls(
      "type"        -> Json.fromString("resource_link"),
      "uri"         -> Json.fromString(rl.uri),
      "name"        -> Json.fromString(rl.name),
      "title"       -> rl.title.asJson,
      "description" -> rl.description.asJson,
      "mimeType"    -> rl.mimeType.asJson,
      "annotations" -> rl.annotations.asJson,
      "size"        -> rl.size.asJson,
      "icons"       -> rl.icons.asJson,
      "_meta"       -> rl._meta.asJson
    )

  given Encoder[Content] = Encoder.instance:
    case tc: TextContent         => tc.asJson
    case ic: ImageContent        => ic.asJson
    case ac: AudioContent        => ac.asJson
    case rc: ResourceContentRef  => rc.asJson
    case rl: ResourceLinkContent => rl.asJson

  given Decoder[Content] = Decoder.instance: cursor =>
    cursor
      .get[String]("type")
      .flatMap:
        case "text" =>
          for
            text        <- cursor.get[String]("text")
            annotations <- cursor.get[Option[Annotations]]("annotations")
            meta        <- cursor.get[Option[Json]]("_meta")
          yield TextContent(text, annotations, meta)

        case "image" =>
          for
            data        <- cursor.get[String]("data")
            mime        <- cursor.get[String]("mimeType")
            annotations <- cursor.get[Option[Annotations]]("annotations")
            meta        <- cursor.get[Option[Json]]("_meta")
          yield ImageContent(data, mime, annotations, meta)

        case "audio" =>
          for
            data        <- cursor.get[String]("data")
            mime        <- cursor.get[String]("mimeType")
            annotations <- cursor.get[Option[Annotations]]("annotations")
            meta        <- cursor.get[Option[Json]]("_meta")
          yield AudioContent(data, mime, annotations, meta)

        case "resource" =>
          val res = cursor.downField("resource")
          for
            uri         <- res.get[String]("uri")
            mime        <- res.get[Option[String]]("mimeType")
            text        <- res.get[Option[String]]("text")
            blob        <- res.get[Option[String]]("blob")
            resMeta     <- res.get[Option[Json]]("_meta")
            annotations <- cursor.get[Option[Annotations]]("annotations")
            meta        <- cursor.get[Option[Json]]("_meta")
          yield ResourceContentRef(uri, mime, text, annotations, meta, blob, resMeta)

        case "resource_link" =>
          for
            uri         <- cursor.get[String]("uri")
            name        <- cursor.get[String]("name")
            title       <- cursor.get[Option[String]]("title")
            description <- cursor.get[Option[String]]("description")
            mimeType    <- cursor.get[Option[String]]("mimeType")
            annotations <- cursor.get[Option[Annotations]]("annotations")
            size        <- cursor.get[Option[Long]]("size")
            icons       <- cursor.get[Option[List[Icon]]]("icons")
            meta        <- cursor.get[Option[Json]]("_meta")
          yield ResourceLinkContent(
            uri,
            name,
            title,
            description,
            mimeType,
            annotations,
            size,
            icons,
            meta
          )

        case other =>
          Left(DecodingFailure(s"Unknown content type: $other", cursor.history))

  given Encoder[ToolResult] = derivedEncoder[ToolResult]
  given Decoder[ToolResult] = deriveDecoder

  // === Resources ===

  given Encoder[Resource] = derivedEncoder[Resource]
  given Decoder[Resource] = deriveDecoder

  given Encoder[ResourceTemplate] = derivedEncoder[ResourceTemplate]
  given Decoder[ResourceTemplate] = deriveDecoder

  given Encoder[ResourceContent] = derivedEncoder[ResourceContent]
  given Decoder[ResourceContent] = deriveDecoder

  // === Prompts ===

  given Encoder[PromptArgument] = derivedEncoder[PromptArgument]
  given Decoder[PromptArgument] = Decoder.instance: cursor =>
    for
      name        <- cursor.get[String]("name")
      description <- cursor.get[Option[String]]("description")
      required    <- cursor.getOrElse[Boolean]("required")(false)
      title       <- cursor.get[Option[String]]("title")
    yield PromptArgument(name, description, required, title)

  given Encoder[Prompt] = derivedEncoder[Prompt]
  given Decoder[Prompt] = Decoder.instance: cursor =>
    for
      name        <- cursor.get[String]("name")
      description <- cursor.get[Option[String]]("description")
      arguments   <- cursor.getOrElse[List[PromptArgument]]("arguments")(Nil)
      title       <- cursor.get[Option[String]]("title")
      icons       <- cursor.get[Option[List[Icon]]]("icons")
      meta        <- cursor.get[Option[Json]]("_meta")
    yield Prompt(name, description, arguments, title, icons, meta)

  given Encoder[Role] = Encoder.encodeString.contramap:
    case Role.User      => "user"
    case Role.Assistant => "assistant"

  given Decoder[Role] = Decoder.decodeString.emap:
    case "user"      => Right(Role.User)
    case "assistant" => Right(Role.Assistant)
    case other       => Left(s"Unknown role: $other")

  given Encoder[PromptMessage] = derivedEncoder[PromptMessage]
  given Decoder[PromptMessage] = deriveDecoder

  given Encoder[GetPromptResult] = derivedEncoder[GetPromptResult]
  given Decoder[GetPromptResult] = deriveDecoder

  // === Lifecycle ===

  given Encoder[InitializeParams] = derivedEncoder[InitializeParams]
  given Decoder[InitializeParams] = deriveDecoder

  given Encoder[InitializeResult] = derivedEncoder[InitializeResult]
  given Decoder[InitializeResult] = deriveDecoder

  // === Logging ===

  given Encoder[LogLevel] = Encoder.encodeString.contramap:
    case LogLevel.Debug     => "debug"
    case LogLevel.Info      => "info"
    case LogLevel.Notice    => "notice"
    case LogLevel.Warning   => "warning"
    case LogLevel.Error     => "error"
    case LogLevel.Critical  => "critical"
    case LogLevel.Alert     => "alert"
    case LogLevel.Emergency => "emergency"

  given Decoder[LogLevel] = Decoder.decodeString.emap:
    case "debug"     => Right(LogLevel.Debug)
    case "info"      => Right(LogLevel.Info)
    case "notice"    => Right(LogLevel.Notice)
    case "warning"   => Right(LogLevel.Warning)
    case "error"     => Right(LogLevel.Error)
    case "critical"  => Right(LogLevel.Critical)
    case "alert"     => Right(LogLevel.Alert)
    case "emergency" => Right(LogLevel.Emergency)
    case other       => Left(s"Unknown log level: $other")

  given Encoder[LogMessage] = derivedEncoder[LogMessage]
  given Decoder[LogMessage] = deriveDecoder

  // === Notifications ===

  given Encoder[CancelledParams] = derivedEncoder[CancelledParams]
  given Decoder[CancelledParams] = deriveDecoder

  given Encoder[ProgressParams] = derivedEncoder[ProgressParams]
  given Decoder[ProgressParams] = deriveDecoder

  // === Tasks ===

  given Encoder[TaskStatus] = Encoder.encodeString.contramap:
    case TaskStatus.Working       => "working"
    case TaskStatus.InputRequired => "input_required"
    case TaskStatus.Completed     => "completed"
    case TaskStatus.Failed        => "failed"
    case TaskStatus.Cancelled     => "cancelled"

  given Decoder[TaskStatus] = Decoder.decodeString.emap:
    case "working"        => Right(TaskStatus.Working)
    case "input_required" => Right(TaskStatus.InputRequired)
    case "completed"      => Right(TaskStatus.Completed)
    case "failed"         => Right(TaskStatus.Failed)
    case "cancelled"      => Right(TaskStatus.Cancelled)
    case other            => Left(s"Unknown task status: $other")

  // `ttl` is required on the wire and `null` means unlimited, so it must survive the
  // null-dropping applied to the other optional fields.
  given Encoder[Task] = Encoder.instance: t =>
    objWithoutNulls(
      "taskId"        -> Json.fromString(t.taskId),
      "status"        -> t.status.asJson,
      "statusMessage" -> t.statusMessage.asJson,
      "createdAt"     -> Json.fromString(t.createdAt),
      "lastUpdatedAt" -> Json.fromString(t.lastUpdatedAt),
      "pollInterval"  -> t.pollInterval.asJson
    )
      .deepMerge(Json.obj("ttl" -> t.ttl.asJson))

  given Decoder[Task] = Decoder.instance: cursor =>
    for
      taskId        <- cursor.get[String]("taskId")
      status        <- cursor.get[TaskStatus]("status")
      createdAt     <- cursor.get[String]("createdAt")
      lastUpdatedAt <- cursor.get[String]("lastUpdatedAt")
      ttl           <- cursor.get[Option[Long]]("ttl")
      statusMessage <- cursor.get[Option[String]]("statusMessage")
      pollInterval  <- cursor.get[Option[Long]]("pollInterval")
    yield Task(taskId, status, createdAt, lastUpdatedAt, ttl, statusMessage, pollInterval)

  given Encoder[TaskMetadata] = derivedEncoder[TaskMetadata]
  given Decoder[TaskMetadata] = deriveDecoder

  given Encoder[CreateTaskResult] = derivedEncoder[CreateTaskResult]
  given Decoder[CreateTaskResult] = deriveDecoder

  given Encoder[ListTasksResult] = derivedEncoder[ListTasksResult]
  given Decoder[ListTasksResult] = deriveDecoder

  // === Completions ===

  given Encoder[CompletionRef] = Encoder.instance:
    case CompletionRef.PromptRef(name) =>
      Json.obj("type" -> Json.fromString("ref/prompt"), "name" -> Json.fromString(name))
    case CompletionRef.ResourceRef(uri) =>
      Json.obj("type" -> Json.fromString("ref/resource"), "uri" -> Json.fromString(uri))

  given Decoder[CompletionRef] = Decoder.instance: cursor =>
    cursor
      .get[String]("type")
      .flatMap:
        case "ref/prompt"   => cursor.get[String]("name").map(CompletionRef.PromptRef(_))
        case "ref/resource" => cursor.get[String]("uri").map(CompletionRef.ResourceRef(_))
        case other => Left(DecodingFailure(s"Unknown completion ref type: $other", cursor.history))

  given Encoder[CompletionArgument] = derivedEncoder[CompletionArgument]
  given Decoder[CompletionArgument] = deriveDecoder

  given Encoder[CompleteParams] = Encoder.instance: p =>
    objWithoutNulls(
      "ref"      -> p.ref.asJson,
      "argument" -> p.argument.asJson,
      "context"  -> p.context.map(args => Json.obj("arguments" -> args.asJson)).asJson
    )

  given Decoder[CompleteParams] = Decoder.instance: cursor =>
    for
      ref      <- cursor.get[CompletionRef]("ref")
      argument <- cursor.get[CompletionArgument]("argument")
      context  <- cursor.downField("context").get[Option[Map[String, String]]]("arguments") match
        case Right(args) => Right(args)
        case Left(_)     => Right(None)
    yield CompleteParams(ref, argument, context)

  given Encoder[Completion] = derivedEncoder[Completion]
  given Decoder[Completion] = deriveDecoder

  given Encoder[CompleteResult] = derivedEncoder[CompleteResult]
  given Decoder[CompleteResult] = deriveDecoder

  // === Roots (Client Feature) ===

  given Encoder[Root] = derivedEncoder[Root]
  given Decoder[Root] = deriveDecoder

  given Encoder[ListRootsResult] = derivedEncoder[ListRootsResult]
  given Decoder[ListRootsResult] = deriveDecoder

  // === Sampling (Client Feature) ===

  given Encoder[SamplingTextContent] = Encoder.instance: stc =>
    Json.obj(
      "type" -> Json.fromString("text"),
      "text" -> Json.fromString(stc.text)
    )

  given Encoder[SamplingImageContent] = Encoder.instance: sic =>
    Json.obj(
      "type"     -> Json.fromString("image"),
      "data"     -> Json.fromString(sic.data),
      "mimeType" -> Json.fromString(sic.mimeType)
    )

  given Encoder[SamplingAudioContent] = Encoder.instance: sac =>
    Json.obj(
      "type"     -> Json.fromString("audio"),
      "data"     -> Json.fromString(sac.data),
      "mimeType" -> Json.fromString(sac.mimeType)
    )

  given Encoder[ToolUseContent] = Encoder.instance: tuc =>
    Json.obj(
      "type"  -> Json.fromString("tool_use"),
      "id"    -> Json.fromString(tuc.id),
      "name"  -> Json.fromString(tuc.name),
      "input" -> tuc.input
    )

  given Encoder[ToolResultContent] = Encoder.instance: trc =>
    objWithoutNulls(
      "type"      -> Json.fromString("tool_result"),
      "toolUseId" -> Json.fromString(trc.toolUseId),
      "content"   -> trc.content.asJson,
      "isError"   -> Json.fromBoolean(trc.isError)
    )

  private val encodeSamplingBlock: Encoder[SamplingContent] = Encoder.instance:
    case stc: SamplingTextContent  => stc.asJson
    case sic: SamplingImageContent => sic.asJson
    case sac: SamplingAudioContent => sac.asJson
    case tuc: ToolUseContent       => tuc.asJson
    case trc: ToolResultContent    => trc.asJson
    case nested: SamplingContents  =>
      nested.blocks.flatMap(_.blocks).map(encodeSamplingBlock(_)).asJson

  given Encoder[SamplingContent] = encodeSamplingBlock

  private val samplingBlock: Decoder[SamplingContent] = Decoder.instance: cursor =>
    cursor
      .get[String]("type")
      .flatMap:
        case "text" =>
          cursor.get[String]("text").map(SamplingTextContent(_))
        case "image" =>
          for
            data <- cursor.get[String]("data")
            mime <- cursor.get[String]("mimeType")
          yield SamplingImageContent(data, mime)
        case "audio" =>
          for
            data <- cursor.get[String]("data")
            mime <- cursor.get[String]("mimeType")
          yield SamplingAudioContent(data, mime)
        case "tool_use" =>
          for
            id    <- cursor.get[String]("id")
            name  <- cursor.get[String]("name")
            input <- cursor.get[Json]("input")
          yield ToolUseContent(id, name, input)
        case "tool_result" =>
          for
            toolUseId <- cursor.get[String]("toolUseId")
            content   <- cursor.get[List[Content]]("content")
            isError   <- cursor.getOrElse[Boolean]("isError")(false)
          yield ToolResultContent(toolUseId, content, isError)
        case other =>
          Left(DecodingFailure(s"Unknown sampling content type: $other", cursor.history))

  // The spec allows a single block or a list of them.
  given Decoder[SamplingContent] = Decoder.instance: cursor =>
    if cursor.value.isArray then
      cursor
        .as(using Decoder.decodeList(using samplingBlock))
        .map:
          case List(only) => only
          case several    => SamplingContents(several)
    else samplingBlock(cursor)

  given Encoder[SamplingMessage] = Encoder.instance: sm =>
    objWithoutNulls(
      "role"    -> sm.role.asJson,
      "content" -> sm.content.asJson,
      "_meta"   -> sm._meta.asJson
    )

  given Decoder[SamplingMessage] = Decoder.instance: cursor =>
    for
      role    <- cursor.get[Role]("role")
      content <- cursor.get[SamplingContent]("content")
      meta    <- cursor.get[Option[Json]]("_meta")
    yield SamplingMessage(role, content, meta)

  given Encoder[ModelHint] = derivedEncoder[ModelHint]
  given Decoder[ModelHint] = deriveDecoder

  given Encoder[ModelPreferences] = derivedEncoder[ModelPreferences]
  given Decoder[ModelPreferences] = deriveDecoder

  given Encoder[ToolChoice] = Encoder.instance: choice =>
    val mode = choice match
      case ToolChoice.Auto     => "auto"
      case ToolChoice.Required => "required"
      case ToolChoice.None     => "none"
    Json.obj("mode" -> Json.fromString(mode))

  given Decoder[ToolChoice] = Decoder.instance: cursor =>
    cursor
      .get[Option[String]]("mode")
      .flatMap:
        case Some("auto") | None => Right(ToolChoice.Auto)
        case Some("required")    => Right(ToolChoice.Required)
        case Some("none")        => Right(ToolChoice.None)
        case Some(other)         =>
          Left(DecodingFailure(s"Unknown tool choice mode: $other", cursor.history))

  given Encoder[CreateMessageParams] = derivedEncoder[CreateMessageParams]
  given Decoder[CreateMessageParams] = deriveDecoder

  given Encoder[CreateMessageResult] = Encoder.instance: cmr =>
    objWithoutNulls(
      "role"       -> cmr.role.asJson,
      "content"    -> cmr.content.asJson,
      "model"      -> Json.fromString(cmr.model),
      "stopReason" -> cmr.stopReason.asJson,
      "_meta"      -> cmr._meta.asJson
    )

  given Decoder[CreateMessageResult] = Decoder.instance: cursor =>
    for
      role       <- cursor.get[Role]("role")
      content    <- cursor.get[SamplingContent]("content")
      model      <- cursor.get[String]("model")
      stopReason <- cursor.get[Option[String]]("stopReason")
      meta       <- cursor.get[Option[Json]]("_meta")
    yield CreateMessageResult(role, content, model, stopReason, meta)

  // === Elicitation (Client Feature) ===

  given Encoder[ElicitFormParams] = Encoder.instance: efp =>
    Json.obj(
      "mode"            -> Json.fromString("form"),
      "message"         -> Json.fromString(efp.message),
      "requestedSchema" -> efp.requestedSchema.asJson
    )

  given Encoder[ElicitUrlParams] = Encoder.instance: eup =>
    Json.fromFields(
      List(
        "mode"    -> Json.fromString("url"),
        "message" -> Json.fromString(eup.message),
        "url"     -> Json.fromString(eup.url)
      ) ++ Option.when(eup.elicitationId.nonEmpty)(
        "elicitationId" -> Json.fromString(eup.elicitationId)
      )
    )

  given Encoder[ElicitParams] = Encoder.instance:
    case efp: ElicitFormParams => efp.asJson
    case eup: ElicitUrlParams  => eup.asJson

  given Decoder[ElicitParams] = Decoder.instance: cursor =>
    cursor
      .get[Option[String]]("mode")
      .flatMap:
        case Some("url") =>
          for
            message       <- cursor.get[String]("message")
            elicitationId <- cursor.getOrElse[String]("elicitationId")("")
            url           <- cursor.get[String]("url")
          yield ElicitUrlParams(message, elicitationId, url)
        case _ => // Default to form mode
          for
            message <- cursor.get[String]("message")
            schema  <- cursor.get[JsonSchema]("requestedSchema")
          yield ElicitFormParams(message, schema)

  given Encoder[ElicitAction] = Encoder.encodeString.contramap:
    case ElicitAction.Accept  => "accept"
    case ElicitAction.Decline => "decline"
    case ElicitAction.Cancel  => "cancel"

  given Decoder[ElicitAction] = Decoder.decodeString.emap:
    case "accept"  => Right(ElicitAction.Accept)
    case "decline" => Right(ElicitAction.Decline)
    case "cancel"  => Right(ElicitAction.Cancel)
    case other     => Left(s"Unknown elicit action: $other")

  given Encoder[ElicitResult] = Encoder.instance: er =>
    objWithoutNulls(
      "action"  -> er.action.asJson,
      "content" -> er.content.map(_.asJson).getOrElse(Json.Null)
    )

  given Decoder[ElicitResult] = Decoder.instance: cursor =>
    for
      action  <- cursor.get[ElicitAction]("action")
      content <- cursor.get[Option[Map[String, Json]]]("content")
    yield ElicitResult(action, content)

  given Encoder[ElicitationCompleteParams] = derivedEncoder[ElicitationCompleteParams]
  given Decoder[ElicitationCompleteParams] = deriveDecoder

  // === Stateless protocol (2026-07-28) ===

  given Encoder[ResultType] = Encoder.encodeString.contramap(ResultType.wire)
  given Decoder[ResultType] = Decoder.decodeOption[String].emap(ResultType.fromWire)

  given Encoder[CacheScope] = Encoder.encodeString.contramap:
    case CacheScope.Public  => "public"
    case CacheScope.Private => "private"

  given Decoder[CacheScope] = Decoder.decodeString.emap:
    case "public"  => Right(CacheScope.Public)
    case "private" => Right(CacheScope.Private)
    case other     => Left(s"Unknown cacheScope: $other")

  given Encoder[CacheHints] = Encoder.instance: h =>
    Json.obj("ttlMs" -> Json.fromLong(h.ttlMs), "cacheScope" -> h.cacheScope.asJson)

  given Decoder[CacheHints] = Decoder.instance: cursor =>
    for
      ttl   <- cursor.get[Option[Long]]("ttlMs")
      scope <- cursor.get[Option[CacheScope]]("cacheScope")
    yield CacheHints(ttl.getOrElse(0L).max(0L), scope.getOrElse(CacheScope.Private))

  given Encoder[RequestMeta] = Encoder.instance: m =>
    objWithoutNulls(
      McpMeta.ProtocolVersion    -> Json.fromString(m.protocolVersion),
      McpMeta.ClientCapabilities -> m.clientCapabilities.asJson,
      McpMeta.ClientInfo         -> m.clientInfo.asJson,
      McpMeta.LogLevel           -> m.logLevel.asJson,
      McpMeta.ProgressToken      -> m.progressToken.asJson
    )

  given Encoder[InputRequest] = Encoder.instance: r =>
    val params = r match
      case InputRequest.Elicit(p) => p.asJson
      case InputRequest.Sample(p) => p.asJson
      case InputRequest.ListRoots => Json.obj()
    Json.obj("method" -> Json.fromString(r.method), "params" -> params)

  given Decoder[InputRequest] = Decoder.instance: cursor =>
    cursor.get[String]("method").flatMap {
      case McpMethod.ElicitationCreate =>
        cursor.get[ElicitParams]("params").map(InputRequest.Elicit(_))
      case McpMethod.SamplingCreateMessage =>
        cursor.get[CreateMessageParams]("params").map(InputRequest.Sample(_))
      case McpMethod.RootsList => Right(InputRequest.ListRoots)
      case other               =>
        Left(DecodingFailure(s"Unsupported input request method: $other", cursor.history))
    }

  given Encoder[InputRequiredResult] = Encoder.instance: r =>
    objWithoutNulls(
      ResultType.Field -> (ResultType.InputRequired: ResultType).asJson,
      "inputRequests"  -> r.inputRequests.asJson,
      "requestState"   -> r.requestState.asJson
    )

  given Decoder[InputRequiredResult] = deriveDecoder

  // === Tasks extension ===

  // `ttlMs` is always present on the wire, `null` meaning no limit.
  given Encoder[TaskInfo] = Encoder.instance: t =>
    objWithoutNulls(
      "taskId"         -> Json.fromString(t.taskId),
      "status"         -> t.status.asJson,
      "statusMessage"  -> t.statusMessage.asJson,
      "createdAt"      -> Json.fromString(t.createdAt),
      "lastUpdatedAt"  -> Json.fromString(t.lastUpdatedAt),
      "pollIntervalMs" -> t.pollIntervalMs.asJson
    )
      .deepMerge(Json.obj("ttlMs" -> t.ttlMs.asJson))

  given Decoder[TaskInfo] = Decoder.instance: cursor =>
    for
      taskId         <- cursor.get[String]("taskId")
      status         <- cursor.get[TaskStatus]("status")
      createdAt      <- cursor.get[String]("createdAt")
      lastUpdatedAt  <- cursor.get[String]("lastUpdatedAt")
      ttlMs          <- cursor.get[Option[Long]]("ttlMs")
      pollIntervalMs <- cursor.get[Option[Long]]("pollIntervalMs")
      statusMessage  <- cursor.get[Option[String]]("statusMessage")
    yield TaskInfo(taskId, status, createdAt, lastUpdatedAt, ttlMs, pollIntervalMs, statusMessage)

  given Encoder[DetailedTask] = Encoder.instance: d =>
    d.task.asJson.deepMerge(
      objWithoutNulls(
        "result"        -> d.result.asJson,
        "error"         -> d.error.asJson,
        "inputRequests" -> d.inputRequests.asJson
      )
    )

  given Decoder[DetailedTask] = Decoder.instance: cursor =>
    for
      task          <- cursor.as[TaskInfo]
      result        <- cursor.get[Option[Json]]("result")
      error         <- cursor.get[Option[JsonRpcError]]("error")
      inputRequests <- cursor.get[Option[Map[String, InputRequest]]]("inputRequests")
    yield DetailedTask(task, result, error, inputRequests)

  given Encoder[DiscoverResult] = Encoder.instance: d =>
    objWithoutNulls(
      "supportedVersions" -> d.supportedVersions.asJson,
      "capabilities"      -> d.capabilities.asJson,
      "instructions"      -> d.instructions.asJson,
      "_meta"             -> d.serverInfo.map(i => Json.obj(McpMeta.ServerInfo -> i.asJson)).asJson
    )

  given Decoder[DiscoverResult] = Decoder.instance: cursor =>
    for
      versions <- cursor.get[List[String]]("supportedVersions")
      caps     <- cursor.get[ServerCapabilities]("capabilities")
      inMeta   <- cursor
        .downField("_meta")
        .get[Option[ServerInfo]](McpMeta.ServerInfo)
        .orElse(Right(None))
      inBody <- cursor.get[Option[ServerInfo]]("serverInfo")
      info = inMeta.orElse(inBody)
      instructions <- cursor.get[Option[String]]("instructions")
    yield DiscoverResult(versions, caps, info, instructions)

  given Encoder[SubscriptionFilter] = derivedEncoder[SubscriptionFilter]
  given Decoder[SubscriptionFilter] = deriveDecoder
