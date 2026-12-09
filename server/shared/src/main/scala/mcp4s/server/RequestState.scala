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

import io.circe.{Json, Printer}
import io.circe.parser.parse
import mcp4s.protocol.McpError
import scodec.bits.ByteVector

import java.nio.charset.StandardCharsets.UTF_8

/** The `requestState` mcp4s hands out with an `input_required` result.
  *
  * Holds the answers the client gave in earlier rounds of a multi round-trip request, so the
  * handler can be re-run without any server-side storage. It is integrity-protected with
  * HMAC-SHA256 and bound to the request it was issued for (method and a digest of its target and
  * arguments) and to an expiry. The answers are readable by the client (they are its own); the
  * signature only stops them being altered, replayed on a different request, or used late.
  *
  * Wire format: `base64url(payload) "." base64url(hmac)`, payload a JSON object.
  */
final private[server] case class RequestState(
    binding: String,
    expiresAtMillis: Long,
    answers: Map[String, Json]
)

private[server] object RequestState:

  private val printer = Printer.noSpacesSortKeys

  /** A digest identifying one logical request: its method, target and arguments. */
  def binding(method: String, target: String, arguments: Json): String =
    Sha256.hex(s"$method\u0000$target\u0000${printer.print(arguments)}".getBytes(UTF_8))

  def encode(state: RequestState, key: Array[Byte]): String =
    val payload = Json.obj(
      "v" -> Json.fromInt(1),
      "b" -> Json.fromString(state.binding),
      "e" -> Json.fromLong(state.expiresAtMillis),
      "a" -> Json.fromFields(state.answers)
    )
    val bytes = printer.print(payload).getBytes(UTF_8)
    s"${b64(bytes)}.${b64(Sha256.hmac(key, bytes))}"

  /** Verify and decode a client-supplied `requestState`; every failure is `-32602`. */
  def decode(
      token: String,
      key: Array[Byte],
      expectedBinding: String,
      nowMillis: Long
  ): Either[McpError, RequestState] =
    def invalid(detail: String) = McpError.InvalidRequestState(detail)
    token.split('.') match
      case Array(p, s) =>
        for
          payload <- unb64(p).toRight(invalid("malformed"))
          sig     <- unb64(s).toRight(invalid("malformed"))
          _       <- Either.cond(
            constantTimeEquals(sig, Sha256.hmac(key, payload)),
            (),
            invalid("signature mismatch")
          )
          json <- parse(new String(payload, UTF_8)).left.map(_ => invalid("malformed"))
          c = json.hcursor
          binding <- c.get[String]("b").left.map(_ => invalid("malformed"))
          expires <- c.get[Long]("e").left.map(_ => invalid("malformed"))
          answers <- c.get[Map[String, Json]]("a").left.map(_ => invalid("malformed"))
          _       <- Either.cond(
            binding == expectedBinding,
            (),
            invalid("issued for a different request")
          )
          _ <- Either.cond(nowMillis <= expires, (), invalid("expired"))
        yield RequestState(binding, expires, answers)
      case _ => Left(invalid("malformed"))

  private def b64(bytes: Array[Byte]): String =
    ByteVector(bytes).toBase64UrlNoPad

  private def unb64(s: String): Option[Array[Byte]] =
    ByteVector.fromBase64(s, scodec.bits.Bases.Alphabets.Base64UrlNoPad).map(_.toArray)

  private def constantTimeEquals(a: Array[Byte], b: Array[Byte]): Boolean =
    a.length == b.length && a.indices.foldLeft(0)((acc, i) => acc | (a(i) ^ b(i))) == 0

/** SHA-256 and HMAC-SHA256 (FIPS 180-4, RFC 2104) in plain Scala, so request state signing works
  * identically on the JVM, Scala.js and Scala Native.
  */
private[server] object Sha256:

  private val K: Array[Int] = Array(
    0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
    0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
    0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
    0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
    0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
    0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
    0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
    0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2
  )

  def digest(message: Array[Byte]): Array[Byte] =
    val h = Array(0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c,
      0x1f83d9ab, 0x5be0cd19)
    val bitLength = message.length.toLong * 8
    val padded    = new Array[Byte](((message.length + 9 + 63) / 64) * 64)
    System.arraycopy(message, 0, padded, 0, message.length)
    padded(message.length) = 0x80.toByte
    for i <- 0 until 8 do padded(padded.length - 1 - i) = (bitLength >>> (8 * i)).toByte
    val w = new Array[Int](64)
    for block <- 0 until padded.length / 64 do
      for t <- 0 until 16 do
        val i = block * 64 + t * 4
        w(t) = ((padded(i) & 0xff) << 24) | ((padded(i + 1) & 0xff) << 16) |
          ((padded(i + 2) & 0xff) << 8) | (padded(i + 3) & 0xff)
      for t <- 16 until 64 do
        val s0 = Integer.rotateRight(w(t - 15), 7) ^ Integer.rotateRight(w(t - 15), 18) ^
          (w(t - 15) >>> 3)
        val s1 = Integer.rotateRight(w(t - 2), 17) ^ Integer.rotateRight(w(t - 2), 19) ^
          (w(t - 2) >>> 10)
        w(t) = w(t - 16) + s0 + w(t - 7) + s1
      var a = h(0); var b = h(1); var c = h(2); var d  = h(3)
      var e = h(4); var f = h(5); var g = h(6); var hh = h(7)
      for t <- 0 until 64 do
        val S1 = Integer.rotateRight(e, 6) ^ Integer.rotateRight(e, 11) ^ Integer.rotateRight(e, 25)
        val ch = (e & f) ^ (~e & g)
        val t1 = hh + S1 + ch + K(t) + w(t)
        val S0 = Integer.rotateRight(a, 2) ^ Integer.rotateRight(a, 13) ^ Integer.rotateRight(a, 22)
        val mj = (a & b) ^ (a & c) ^ (b & c)
        val t2 = S0 + mj
        hh = g; g = f; f = e; e = d + t1; d = c; c = b; b = a; a = t1 + t2
      h(0) += a; h(1) += b; h(2) += c; h(3) += d; h(4) += e; h(5) += f; h(6) += g; h(7) += hh
    val out = new Array[Byte](32)
    for i <- 0 until 8; j <- 0 until 4 do out(i * 4 + j) = (h(i) >>> (24 - 8 * j)).toByte
    out

  def hmac(key: Array[Byte], message: Array[Byte]): Array[Byte] =
    val block = 64
    val k0    = if key.length > block then digest(key) else key
    val k     = java.util.Arrays.copyOf(k0, block)
    val ipad  = k.map(b => (b ^ 0x36).toByte)
    val opad  = k.map(b => (b ^ 0x5c).toByte)
    digest(opad ++ digest(ipad ++ message))

  def hex(message: Array[Byte]): String =
    ByteVector(digest(message)).toHex
