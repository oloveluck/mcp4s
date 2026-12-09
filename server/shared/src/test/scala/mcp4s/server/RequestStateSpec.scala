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

import java.nio.charset.StandardCharsets.UTF_8

import io.circe.Json
import munit.FunSuite
import mcp4s.protocol.McpError

class RequestStateSpec extends FunSuite:

  private def utf8(s: String): Array[Byte] = s.getBytes(UTF_8)

  // === SHA-256 / HMAC (pure Scala, shared by every platform) ===

  test("SHA-256 matches the FIPS 180-2 test vectors") {
    assertEquals(
      Sha256.hex(utf8("abc")),
      "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
    )
    assertEquals(
      Sha256.hex(utf8("")),
      "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
    )
    assertEquals(
      Sha256.hex(utf8("abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq")),
      "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"
    )
  }

  test("HMAC-SHA-256 matches RFC 4231 test case 2") {
    val mac = Sha256.hmac(utf8("Jefe"), utf8("what do ya want for nothing?"))
    assertEquals(
      mac.map(b => f"${b & 0xff}%02x").mkString,
      "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"
    )
  }

  // === requestState ===

  private val key     = utf8("0123456789abcdef0123456789abcdef")
  private val binding =
    RequestState.binding("tools/call", "greet", Json.obj("a" -> Json.fromInt(1)))
  private val state =
    RequestState(binding, expiresAtMillis = 2000L, Map("name" -> Json.fromString("Ada")))

  test("a signed state decodes back to its answers") {
    val token = RequestState.encode(state, key)
    assertEquals(RequestState.decode(token, key, binding, nowMillis = 1000L), Right(state))
  }

  test("the binding ignores argument key order") {
    val reordered = RequestState.binding(
      "tools/call",
      "greet",
      Json.obj("b" -> Json.fromInt(2), "a" -> Json.fromInt(1))
    )
    val original = RequestState.binding(
      "tools/call",
      "greet",
      Json.obj("a" -> Json.fromInt(1), "b" -> Json.fromInt(2))
    )
    assertEquals(reordered, original)
  }

  private def rejected(result: Either[McpError, RequestState]): Unit =
    result match
      case Left(McpError.InvalidRequestState(_)) => ()
      case other => fail(s"expected InvalidRequestState, got $other")

  test("a tampered, re-signed, rebound or expired state is rejected") {
    val token = RequestState.encode(state, key)
    rejected(RequestState.decode(token + "-TAMPERED", key, binding, 1000L))
    rejected(RequestState.decode(token.reverse, key, binding, 1000L))
    rejected(RequestState.decode(token, utf8("another key, another signature!"), binding, 1000L))
    rejected(
      RequestState.decode(
        token,
        key,
        RequestState.binding("tools/call", "other", Json.obj()),
        1000L
      )
    )
    rejected(RequestState.decode(token, key, binding, nowMillis = 3000L))
    rejected(RequestState.decode("not-a-token", key, binding, 1000L))
  }
