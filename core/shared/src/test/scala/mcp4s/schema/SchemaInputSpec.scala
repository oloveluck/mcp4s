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

package mcp4s.schema

import io.circe.Json
import io.circe.syntax.*
import mcp4s.protocol.Codecs.given
import munit.FunSuite

import java.util.UUID
import scala.compiletime.testing.typeCheckErrors

/** What a schema makes of the arguments that clients, and the models behind them, really send. */
class SchemaInputSpec extends FunSuite:

  private given Schema[UUID] = Schema.bijection[String, UUID](UUID.fromString, _.toString)

  final case class Nick(value: Option[String])
  private given Schema[Nick] = Schema.bijection[Option[String], Nick](Nick(_), _.value)

  final case class Search(
      query: String,
      days: Int = 3,
      tags: List[String] = List("all"),
      note: Option[String] = Some("none"),
      id: Option[UUID] = None
  ) derives Schema

  final case class Payload(value: Json, values: List[Json] = Nil) derives Schema

  final case class Greeting(nick: Nick) derives Schema

  private def decode(fields: (String, Json)*): Either[String, Search] =
    Schema[Search].decoder
      .decodeJson(Json.obj((("query" -> "q".asJson) +: fields)*))
      .left
      .map(_.getMessage)

  test("a conversion that throws refuses the argument and says where") {
    val refused = decode("id" -> "nope".asJson).left.getOrElse("accepted")
    assert(refused.contains(".id") && refused.contains("nope"), refused)
    assert(
      PromptCodec.decode(Schema[Search], Map("query" -> "q", "id" -> "nope")).isLeft
    )
  }

  test("null for an argument with a default means the default") {
    assertEquals(decode("days" -> Json.Null, "tags" -> Json.Null), Right(Search("q")))
  }

  test("null for an optional argument with a default still means none") {
    assertEquals(decode("note" -> Json.Null).map(_.note), Right(None))
  }

  test("null for a required argument is refused") {
    assert(Schema[Search].decoder.decodeJson(Json.obj("query" -> Json.Null)).isLeft)
  }

  test("a number that is none is refused with the expected type") {
    val refused = decode("days" -> "soon".asJson).left.getOrElse("accepted")
    assert(refused.contains(".days") && refused.contains("integer"), refused)
    assert(refused.contains("soon"), refused)
  }

  test("a Json field is advertised as any value, not only an object") {
    val properties = Schema[Payload].jsonSchema.asJson.hcursor.downField("properties")
    assertEquals(properties.downField("value").get[String]("type").toOption, None)
    assertEquals(
      properties.downField("values").downField("items").get[String]("type").toOption,
      None
    )
  }

  test("a prompt argument that wraps an Option may be left out") {
    assertEquals(PromptCodec.decode(Schema[Greeting], Map.empty), Right(Greeting(Nick(None))))
  }

  test("a case whose field would be overwritten by the discriminator does not compile") {
    val errors = typeCheckErrors("""
      enum Shape derives mcp4s.schema.Schema:
        case Circle(radius: Double)
        case Named(`type`: String)
    """)
    assert(errors.exists(_.message.contains("`type`")), errors)
  }
