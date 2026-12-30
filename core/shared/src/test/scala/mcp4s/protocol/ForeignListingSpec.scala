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
import mcp4s.protocol.Codecs.given
import munit.FunSuite

/** Listings from servers that are valid, but not written the way mcp4s writes them. */
class ForeignListingSpec extends FunSuite:

  private def json(s: String): Json = parse(s).fold(throw _, identity)

  test("a prompt may leave out its arguments, and an argument whether it is required") {
    assertEquals(json("""{"name": "p"}""").as[Prompt], Right(Prompt("p")))
    assertEquals(
      json("""{"name": "p", "arguments": [{"name": "a"}]}""").as[Prompt],
      Right(Prompt("p", arguments = List(PromptArgument("a"))))
    )
  }

  List(
    "a type that is a list"   -> """{"a": {"type": ["string", "null"], "description": "x"}}""",
    "an enum of numbers"      -> """{"a": {"type": "integer", "enum": [1, 2]}}""",
    "an enum with null"       -> """{"a": {"enum": ["x", null]}}""",
    "a default of null"       -> """{"a": {"type": "string", "default": null}}""",
    "items for each position" -> """{"a": {"type": "array", "items": [{"type": "string"}]}}""",
    "a nested type that is list" -> """{"a": {"type": "object", "properties": {"b": {"type": ["integer", "null"]}}}}"""
  ).foreach { (what, properties) =>
    test(s"a tool whose schema has $what is read and passed on unchanged") {
      val tool =
        json(s"""{"name": "t", "inputSchema": {"type": "object", "properties": $properties}}""")
      assertEquals(tool.as[Tool].map(_.asJson), Right(tool))
    }
  }

  test("a root type that is a list is passed on unchanged") {
    val schema = json("""{"type": ["object", "null"], "properties": {}}""")
    assertEquals(schema.as[JsonSchema].map(_.asJson), Right(schema))
  }

  test("the schemas true and false keep their meaning") {
    val schema = json("""{"type": "object", "properties": {"any": true, "none": false}}""")
    assertEquals(
      schema.as[JsonSchema].map(_.asJson),
      Right(json("""{"type": "object", "properties": {"any": {}, "none": {"not": {}}}}"""))
    )
  }

  test("known keywords beside an unusual one are still typed") {
    val property =
      json("""{"type": ["string", "null"], "description": "x"}""").as[JsonSchemaProperty]
    assertEquals(property.map(_.description), Right(Some("x")))
  }
