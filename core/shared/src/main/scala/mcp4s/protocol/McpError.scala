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

/** MCP-specific errors for protocol operations.
  *
  * These errors are raised during MCP operations and can be converted to/from JSON-RPC errors via
  * `toJsonRpcError` and `fromJsonRpcError`.
  *
  * The no-argument cases are enum singletons, so each is a single shared instance (with a single
  * shared stack trace). That is fine here: an `McpError` is only ever read via its `message` and
  * converted into a JSON-RPC error for the wire — its stack trace is never consumed.
  */
enum McpError(val message: String) extends Exception(message):
  /** Tool with the given name was not found on the server */
  case ToolNotFound(name: String) extends McpError(s"Tool not found: $name")

  /** Resource with the given URI was not found */
  case ResourceNotFound(uri: String) extends McpError(s"Resource not found: $uri")

  /** Prompt with the given name was not found */
  case PromptNotFound(name: String) extends McpError(s"Prompt not found: $name")

  /** Tool arguments failed validation */
  case InvalidToolArguments(name: String, reason: String)
      extends McpError(s"Invalid arguments for tool '$name': $reason")

  /** Prompt arguments failed validation */
  case InvalidPromptArguments(name: String, reason: String)
      extends McpError(s"Invalid arguments for prompt '$name': $reason")

  /** Client and server protocol versions are incompatible */
  case ProtocolVersionMismatch(requested: String, supported: String)
      extends McpError(s"Protocol version mismatch: requested $requested, supported $supported")

  /** Operation attempted before server initialization */
  case NotInitialized extends McpError("Server not initialized")

  /** Initialization attempted on already-initialized server */
  case AlreadyInitialized extends McpError("Server already initialized")

  /** Generic internal error */
  case InternalError(detail: String) extends McpError(detail)

  /** Peer rejected the request with JSON-RPC `-32602` (invalid params) */
  case InvalidParams(detail: String) extends McpError(detail)

  /** Peer rejected the request with JSON-RPC `-32600` (invalid request) */
  case InvalidRequest(detail: String) extends McpError(detail)

  /** JSON-RPC method not found */
  case MethodNotFound(method: String) extends McpError(s"Method not found: $method")

  /** Method exists but is not supported by this server */
  case MethodNotSupported(method: String) extends McpError(s"Method not supported: $method")

  /** Request was cancelled by the client */
  case RequestCancelled(requestId: RequestId) extends McpError(s"Request cancelled: $requestId")

  /** Server does not support the required capability */
  case CapabilityNotSupported(capability: String)
      extends McpError(s"Server does not support capability: $capability")

  /** Client does not support sampling capability */
  case SamplingNotSupported extends McpError("Client does not support sampling")

  /** Client does not support elicitation capability */
  case ElicitationNotSupported extends McpError("Client does not support elicitation")

  /** Tool ran but reported an error result (`isError = true`) */
  case ToolExecutionError(name: String, detail: String)
      extends McpError(s"Tool '$name' returned an error: $detail")

  /** The request asked for a protocol version the server does not implement (2026-07-28). */
  case UnsupportedProtocolVersion(requested: String, supported: List[String])
      extends McpError(
        s"Unsupported protocol version: $requested (supported: ${supported.mkString(", ")})"
      )

  /** Streamable HTTP headers disagree with the body or a required one is missing (2026-07-28). */
  case HeaderMismatch(detail: String) extends McpError(s"Header mismatch: $detail")

  /** Handling the request needs client capabilities it did not declare (2026-07-28). */
  case MissingRequiredClientCapability(required: ClientCapabilities)
      extends McpError("Missing required client capability")

  /** A multi round-trip `requestState` failed verification (tampered, expired or misapplied). */
  case InvalidRequestState(detail: String) extends McpError(s"Invalid requestState: $detail")

object McpError:
  /** Convert a JSON-RPC error to a typed McpError, preserving any `data` payload in the detail. */
  def fromJsonRpcError(error: JsonRpcError): McpError =
    fromJsonRpcError(error, RequestId.NullId)

  /** Like [[fromJsonRpcError]], attributing a cancellation error to `requestId`. */
  def fromJsonRpcError(error: JsonRpcError, requestId: RequestId): McpError =
    val detail = error.data.fold(error.message)(d => s"${error.message} (data: ${d.noSpaces})")
    def data[A: io.circe.Decoder](field: String): Option[A] =
      error.data.flatMap(_.hcursor.get[A](field).toOption)
    error.code match
      case JsonRpcErrorCode.UnsupportedProtocolVersion =>
        UnsupportedProtocolVersion(
          data[String]("requested").getOrElse(""),
          data[List[String]]("supported").getOrElse(Nil)
        )
      case JsonRpcErrorCode.HeaderMismatch                  => HeaderMismatch(error.message)
      case JsonRpcErrorCode.MissingRequiredClientCapability =>
        import Codecs.given
        MissingRequiredClientCapability(
          data[ClientCapabilities]("requiredCapabilities").getOrElse(ClientCapabilities())
        )
      case JsonRpcErrorCode.MethodNotFound   => MethodNotFound(error.message)
      case JsonRpcErrorCode.InvalidParams    => InvalidParams(detail)
      case JsonRpcErrorCode.InvalidRequest   => InvalidRequest(detail)
      case JsonRpcErrorCode.RequestCancelled => RequestCancelled(requestId)
      case _                                 => InternalError(detail)

  /** The JSON-RPC error answering a request that failed with `err`: the typed error for an
    * [[McpError]], an internal error for anything else.
    */
  private[mcp4s] def answerFor(err: Throwable): JsonRpcError = err match
    case e: McpError => toJsonRpcError(e)
    case e           => JsonRpcError.internalError(describe(e))

  /** The exception's message, or its class name when it has none. Many exceptions carry a `null`
    * message, which cannot be written as a JSON string.
    */
  private[mcp4s] def describe(err: Throwable): String =
    Option(err.getMessage).getOrElse(err.toString)

  def toJsonRpcError(err: McpError): JsonRpcError = err match
    // Unknown tools are invalid params (spec: tools#error-handling), not an unknown method.
    case ToolNotFound(_)       => JsonRpcError.invalidParams(err.message)
    case ResourceNotFound(uri) =>
      JsonRpcError(
        JsonRpcErrorCode.InvalidParams,
        err.message,
        Some(io.circe.Json.obj("uri" -> io.circe.Json.fromString(uri)))
      )
    case PromptNotFound(_)             => JsonRpcError.invalidParams(err.message)
    case InvalidToolArguments(_, _)    => JsonRpcError.invalidParams(err.message)
    case InvalidPromptArguments(_, _)  => JsonRpcError.invalidParams(err.message)
    case ProtocolVersionMismatch(_, _) => JsonRpcError.invalidRequest(err.message)
    case NotInitialized                => JsonRpcError.invalidRequest(err.message)
    case AlreadyInitialized            => JsonRpcError.invalidRequest(err.message)
    case MethodNotFound(_)             => JsonRpcError.methodNotFound(err.message)
    case MethodNotSupported(_)         => JsonRpcError.methodNotFound(err.message)
    case RequestCancelled(_) => JsonRpcError(JsonRpcErrorCode.RequestCancelled, err.message, None)
    case CapabilityNotSupported(_) => JsonRpcError.invalidRequest(err.message)
    case SamplingNotSupported      => JsonRpcError.invalidRequest(err.message)
    case ElicitationNotSupported   => JsonRpcError.invalidRequest(err.message)
    case ToolExecutionError(_, _)  => JsonRpcError.internalError(err.message)
    case InternalError(_)          => JsonRpcError.internalError(err.message)
    case InvalidParams(_)          => JsonRpcError.invalidParams(err.message)
    case InvalidRequest(_)         => JsonRpcError.invalidRequest(err.message)
    case InvalidRequestState(_)    => JsonRpcError.invalidParams(err.message)
    case HeaderMismatch(_)         =>
      JsonRpcError(JsonRpcErrorCode.HeaderMismatch, err.message, None)
    case UnsupportedProtocolVersion(requested, supported) =>
      JsonRpcError(
        JsonRpcErrorCode.UnsupportedProtocolVersion,
        "Unsupported protocol version",
        Some(
          Json.obj(
            "supported" -> Json.fromValues(supported.map(Json.fromString)),
            "requested" -> Json.fromString(requested)
          )
        )
      )
    case MissingRequiredClientCapability(required) =>
      import Codecs.given
      JsonRpcError(
        JsonRpcErrorCode.MissingRequiredClientCapability,
        err.message,
        Some(Json.obj("requiredCapabilities" -> io.circe.syntax.EncoderOps(required).asJson))
      )
