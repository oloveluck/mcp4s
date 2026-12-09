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
import io.circe.parser.parse
import io.circe.syntax.*
import munit.FunSuite
import mcp4s.protocol.Codecs.given

/** The 2026-07-28 wire pieces: request `_meta`, result types, input-required results, discover, and
  * the SEP-2243 header helpers.
  */
class StatelessSpec extends FunSuite:

  private def json(s: String): Json = parse(s).fold(throw _, identity)

  private val validMeta = json(
    """{"_meta": {
      "io.modelcontextprotocol/protocolVersion": "2026-07-28",
      "io.modelcontextprotocol/clientCapabilities": {"sampling": {}},
      "io.modelcontextprotocol/clientInfo": {"name": "c", "version": "1"},
      "io.modelcontextprotocol/logLevel": "warning",
      "progressToken": 7
    }}"""
  )

  // === Request _meta ===

  test("a complete request _meta parses") {
    val meta = RequestMeta.parse(Some(validMeta)).fold(e => fail(e.getMessage), identity)
    assertEquals(meta.protocolVersion, "2026-07-28")
    assert(meta.clientCapabilities.sampling.isDefined)
    assertEquals(meta.clientInfo.map(_.name), Some("c"))
    assertEquals(meta.logLevel, Some(LogLevel.Warning))
    assertEquals(meta.progressToken, Some(RequestId.NumberId(7)))
  }

  test("_meta without protocolVersion or clientCapabilities is invalid params") {
    val noVersion = json("""{"_meta": {"io.modelcontextprotocol/clientCapabilities": {}}}""")
    val noCaps    = json("""{"_meta": {"io.modelcontextprotocol/protocolVersion": "2026-07-28"}}""")
    for params <- List(noVersion, noCaps) do
      RequestMeta.parse(Some(params)) match
        case Left(McpError.InvalidParams(detail)) =>
          assert(detail.startsWith("Invalid request _meta"))
        case other => fail(s"expected InvalidParams, got $other")
  }

  test("a request is modern exactly when its _meta carries a modern key") {
    assert(RequestMeta.isPresent(Some(validMeta)))
    assert(!RequestMeta.isPresent(Some(json("""{"_meta": {"progressToken": 1}}"""))))
    assert(!RequestMeta.isPresent(None))
  }

  test("the request _meta encoder writes the namespaced keys") {
    val encoded = RequestMeta("2026-07-28", ClientCapabilities(), Some(ClientInfo("c", "1"))).asJson
    assertEquals(encoded.hcursor.get[String](McpMeta.ProtocolVersion), Right("2026-07-28"))
    assert(encoded.hcursor.downField(McpMeta.ClientCapabilities).succeeded)
    assertEquals(
      encoded.hcursor.downField(McpMeta.ClientInfo).get[String]("name"),
      Right("c")
    )
  }

  // === Result types ===

  test("a missing resultType means complete; unknown values are rejected") {
    assertEquals(ResultType.fromWire(None), Right(ResultType.Complete))
    assertEquals(ResultType.fromWire(Some("input_required")), Right(ResultType.InputRequired))
    assert(ResultType.fromWire(Some("later")).isLeft)
  }

  test("an input-required result round-trips its requests and state") {
    val result = InputRequiredResult(
      Some(
        Map(
          "name"  -> InputRequest.Elicit(ElicitFormParams("Name?", JsonSchema.empty)),
          "roots" -> InputRequest.ListRoots
        )
      ),
      Some("opaque")
    )
    val encoded = result.asJson
    assertEquals(encoded.hcursor.get[String]("resultType"), Right("input_required"))
    assertEquals(encoded.hcursor.get[String]("requestState"), Right("opaque"))
    assertEquals(
      encoded.hcursor.downField("inputRequests").downField("roots").get[String]("method"),
      Right("roots/list")
    )
    val decoded = encoded.hcursor.get[Map[String, InputRequest]]("inputRequests")
    assertEquals(decoded.map(_.keySet), Right(Set("name", "roots")))
  }

  test("input requests know the client capability they need") {
    val caps = ClientCapabilities(sampling = Some(SamplingCapability()))
    assert(InputRequest.Sample(CreateMessageParams(Nil, 1)).supportedBy(caps))
    assert(!InputRequest.ListRoots.supportedBy(caps))
    assert(!InputRequest.Elicit(ElicitFormParams("x", JsonSchema.empty)).supportedBy(caps))
  }

  test("discover reads serverInfo from _meta or the result body") {
    val inMeta = json(
      """{"supportedVersions": ["2026-07-28"], "capabilities": {},
          "_meta": {"io.modelcontextprotocol/serverInfo": {"name": "s", "version": "1"}}}"""
    )
    val inBody = json(
      """{"supportedVersions": ["2026-07-28"], "capabilities": {},
          "serverInfo": {"name": "t", "version": "1"}}"""
    )
    assertEquals(inMeta.as[DiscoverResult].map(_.serverInfo.map(_.name)), Right(Some("s")))
    assertEquals(inBody.as[DiscoverResult].map(_.serverInfo.map(_.name)), Right(Some("t")))
  }

  // === Versions ===

  test("only legacy versions are negotiated through initialize") {
    assert(McpVersion.isModern(McpVersion.Latest))
    assert(McpVersion.isLegacy(McpVersion.LatestLegacy))
    assertEquals(McpVersion.negotiate(McpVersion.Latest), McpVersion.LatestLegacy)
    assertEquals(McpVersion.negotiate("2025-06-18"), "2025-06-18")
  }

  // === JSON Schema keyword preservation ===

  test("unknown JSON Schema keywords survive a decode/encode round trip") {
    val schema = json(
      """{"type": "object", "$anchor": "root",
          "properties": {"a": {"type": "string", "x-mcp-header": "A", "pattern": "^x"}},
          "allOf": [{"required": ["a"]}], "if": {"required": ["a"]}, "then": {}, "else": {}}"""
    )
    val roundTripped = schema.as[JsonSchema].map(_.asJson)
    assertEquals(roundTripped.map(_.deepDropNullValues), Right(schema))
  }

  // === SEP-2243 headers ===

  test("header values: plain when safe, Base64 sentinel otherwise") {
    assertEquals(McpHeaders.encodeValue("us-west1"), "us-west1")
    assertEquals(McpHeaders.encodeValue(""), "")
    assertEquals(McpHeaders.encodeValue(" padded "), "=?base64?IHBhZGRlZCA=?=")
    assertEquals(McpHeaders.encodeValue("Hello, 世界"), "=?base64?SGVsbG8sIOS4lueVjA==?=")
    for v <- List("us-west1", " padded ", "line1\nline2", "\tx", "世界", "=?base64?abc?=") do
      assertEquals(McpHeaders.decodeValue(McpHeaders.encodeValue(v)), Right(v))
  }

  test("header decoding rejects malformed Base64 and raw control characters") {
    assert(McpHeaders.decodeValue("=?base64?abc?=").isLeft)  // bad padding
    assert(McpHeaders.decodeValue("=?base64?ab$d?=").isLeft) // outside the alphabet
    assert(McpHeaders.decodeValue("a\u0001b").isLeft)
    assertEquals(McpHeaders.decodeValue("plain value"), Right("plain value"))
  }

  test("Mcp-Name names the target of tools/call, resources/read and prompts/get only") {
    val params = Some(json("""{"name": "t", "uri": "file:///x"}"""))
    assertEquals(McpHeaders.nameOf(McpMethod.ToolsCall, params), Some("t"))
    assertEquals(McpHeaders.nameOf(McpMethod.ResourcesRead, params), Some("file:///x"))
    assertEquals(McpHeaders.nameOf(McpMethod.ToolsList, params), None)
  }

  private def schemaWith(props: String): Json =
    json(s"""{"type": "object", "properties": {$props}}""")

  test("x-mcp-header parameters are collected and mirrored from arguments") {
    val params = McpHeaders
      .params(schemaWith(""""region": {"type": "string", "x-mcp-header": "Region"},
                            "n": {"type": "integer", "x-mcp-header": "N"},
                            "q": {"type": "string"}"""))
      .fold(fail(_), identity)
    assertEquals(params.map(_.headerName).toSet, Set("Mcp-Param-Region", "Mcp-Param-N"))
    val args   = json("""{"region": "eu", "n": 42, "q": "x"}""")
    val values = params.map(p => p.headerName -> p.valueIn(args)).toMap
    assertEquals(values("Mcp-Param-Region"), Some("eu"))
    assertEquals(values("Mcp-Param-N"), Some("42"))
    assert(params.find(_.header == "N").exists(_.matches("42.0", Json.fromInt(42))))
    assertEquals(params.head.valueIn(json("""{"region": null}""")), None)
  }

  test("invalid x-mcp-header annotations make the tool invalid") {
    val invalid = List(
      """"a": {"type": "string", "x-mcp-header": ""}""",
      """"a": {"type": "object", "x-mcp-header": "A"}""",
      """"a": {"type": "number", "x-mcp-header": "A"}""",
      """"a": {"type": "string", "x-mcp-header": "Dup"}, "b": {"type": "string", "x-mcp-header": "dup"}""",
      """"a": {"type": "string", "x-mcp-header": "Has Space"}""",
      """"a": {"type": "string", "x-mcp-header": "Colon:"}"""
    )
    for props <- invalid do assert(McpHeaders.params(schemaWith(props)).isLeft, s"accepted: $props")
  }
