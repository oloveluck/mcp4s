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
import scodec.bits.ByteVector

import java.nio.charset.StandardCharsets.UTF_8

/** The request metadata headers of Streamable HTTP (2026-07-28): `Mcp-Method`, `Mcp-Name` and the
  * `Mcp-Param-{Name}` headers a tool designates with `x-mcp-header`.
  *
  * Spec ref: basic/transports/streamable-http#request-metadata
  */
object McpHeaders:
  val ProtocolVersion: String = "MCP-Protocol-Version"
  val Method: String          = "Mcp-Method"
  val Name: String            = "Mcp-Name"
  val ParamPrefix: String     = "Mcp-Param-"

  /** The schema keyword that mirrors a tool argument into a header. */
  val Annotation: String = "x-mcp-header"

  private val Prefix = "=?base64?"
  private val Suffix = "?="

  /** The `Mcp-Name` source for methods that require it: `params.name`, `params.uri` or, for the
    * tasks extension's methods, `params.taskId`.
    */
  def nameOf(method: String, params: Option[Json]): Option[String] =
    val c = params.getOrElse(Json.obj()).hcursor
    method match
      case McpMethod.ToolsCall | McpMethod.PromptsGet => c.get[String]("name").toOption
      case McpMethod.ResourcesRead                    => c.get[String]("uri").toOption
      case m if taskMethods.contains(m)               => c.get[String]("taskId").toOption
      case _                                          => None

  /** Methods whose requests must carry `Mcp-Name`. */
  val NamedMethods: Set[String] =
    Set(McpMethod.ToolsCall, McpMethod.PromptsGet, McpMethod.ResourcesRead) ++ taskMethods

  private def taskMethods: Set[String] =
    Set(McpMethod.TasksGet, McpMethod.TasksUpdate, McpMethod.TasksCancel)

  /** Encode a header value: as-is when it is plain visible ASCII without surrounding whitespace,
    * otherwise (or when it would read as the sentinel) as `=?base64?...?=` of its UTF-8 bytes.
    */
  def encodeValue(value: String): String =
    // An empty value is sent as an empty header: there is nothing to protect.
    val plain = value.isEmpty || (value.forall(c => c >= 0x20 && c <= 0x7e) &&
      value.head != ' ' && value.last != ' ' &&
      !(value.startsWith(Prefix) && value.endsWith(Suffix)))
    if plain then value
    else s"$Prefix${ByteVector(value.getBytes(UTF_8)).toBase64}$Suffix"

  /** Decode a received header value (already trimmed of surrounding whitespace). Only a value with
    * both sentinel markers is Base64; anything else is literal. Malformed Base64 is an error.
    */
  def decodeValue(value: String): Either[String, String] =
    if value.startsWith(Prefix) && value.endsWith(
        Suffix
      ) && value.length >= Prefix.length + Suffix.length
    then
      val encoded = value.substring(Prefix.length, value.length - Suffix.length)
      val strict  = encoded.nonEmpty && encoded.length % 4 == 0 &&
        encoded.matches("[A-Za-z0-9+/]*={0,2}")
      if !strict then Left(s"invalid Base64 header value: $value")
      else
        ByteVector
          .fromBase64(encoded)
          .map(b => new String(b.toArray, UTF_8))
          .toRight(s"invalid Base64 header value: $value")
    else if value.exists(c => (c < 0x20 && c != '\t') || c == 0x7f) then
      Left("header value contains control characters")
    else Right(value)

  /** One argument mirrored into a header: the `properties` path to it and the header name suffix.
    */
  final case class Param(path: List[String], header: String, `type`: String):
    def headerName: String = ParamPrefix + header

    /** The header value for `arguments`, if the argument is present and not null. */
    def valueIn(arguments: Json): Option[String] =
      path
        .foldLeft(Option(arguments))((j, key) => j.flatMap(_.hcursor.downField(key).focus))
        .filterNot(_.isNull)
        .flatMap(render)

    /** Whether a decoded header value matches the argument value. */
    def matches(headerValue: String, argument: Json): Boolean =
      `type` match
        case "integer" =>
          (headerValue.toDoubleOption, argument.asNumber.map(_.toDouble)) match
            case (Some(h), Some(a)) => h == a
            case _                  => false
        case _ => render(argument).contains(headerValue)

    private def render(j: Json): Option[String] =
      j.asString
        .orElse(j.asBoolean.map(_.toString))
        .orElse(j.asNumber.flatMap(n => n.toLong.map(_.toString)))

  private val TokenChars: Set[Char] =
    (('a' to 'z') ++ ('A' to 'Z') ++ ('0' to '9') ++ "!#$%&'*+-.^_`|~").toSet

  /** The `x-mcp-header` parameters of a tool's input schema, or why the tool definition is invalid
    * (clients must then exclude the tool).
    */
  def params(inputSchema: JsonSchema): Either[String, List[Param]] =
    import Codecs.given
    import io.circe.syntax.*
    params(inputSchema.asJson)

  def params(inputSchema: Json): Either[String, List[Param]] =
    // Annotations are only valid on statically reachable properties: chains of `properties`.
    def reachable(schema: Json, path: List[String]): List[(List[String], Json)] =
      schema.hcursor.downField("properties").focus.flatMap(_.asObject).toList.flatMap {
        _.toList.flatMap((k, sub) => (path :+ k, sub) :: reachable(sub, path :+ k))
      }
    // Any annotation found elsewhere (items, allOf, $defs, ...) makes the definition invalid.
    def all(j: Json): Int =
      j.fold(
        0,
        _ => 0,
        _ => 0,
        _ => 0,
        arr => arr.map(all).sum,
        obj => obj.toList.map((k, v) => (if k == Annotation then 1 else 0) + all(v)).sum
      )
    val found = reachable(inputSchema, Nil).flatMap { (path, sub) =>
      sub.hcursor.downField(Annotation).focus.map(v => (path, sub, v))
    }
    val checked = found.foldLeft[Either[String, List[Param]]](Right(Nil)) {
      case (Left(e), _)                 => Left(e)
      case (Right(acc), (path, sub, v)) =>
        val where = path.mkString(".")
        for
          name <- v.asString.toRight(s"$Annotation on '$where' must be a string")
          _    <- Either.cond(
            name.nonEmpty && name.forall(TokenChars),
            (),
            s"invalid $Annotation '$name'"
          )
          tpe <- sub.hcursor
            .get[String]("type")
            .left
            .map(_ => s"$Annotation on '$where' needs a type")
          _ <- Either.cond(
            Set("string", "integer", "boolean")(tpe),
            (),
            s"$Annotation on '$where' must be on a string, integer or boolean"
          )
          _ <- Either.cond(
            !acc.exists(_.header.equalsIgnoreCase(name)),
            (),
            s"duplicate $Annotation '$name'"
          )
        yield acc :+ Param(path, name, tpe)
    }
    checked.flatMap { ps =>
      Either.cond(
        all(inputSchema) == ps.size,
        ps,
        s"$Annotation on a property that is not statically reachable"
      )
    }
