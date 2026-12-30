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

package mcp4s.server.transport

import cats.effect.{IO, Ref}
import fs2.{Chunk, Stream}
import io.circe.syntax.*
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given
import mcp4s.server.*
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.headers.`Content-Length`
import org.http4s.implicits.*
import org.typelevel.otel4s.trace.Tracer

/** How large a request may be. */
class RequestSizeSpec extends CatsEffectSuite:

  given Tracer[IO] = Tracer.noop[IO]

  private val config = HttpConfig(enableSessions = false, maxRequestSize = 1000)

  private def post(body: Stream[IO, Byte], length: Option[Long]): IO[(Status, String)] =
    HttpTransport
      .routes[IO](McpServer[IO](ServerInfo("small", "1.0.0")).toServer, config)
      .use { routes =>
        val request = Request[IO](Method.POST, uri"/mcp").withBodyStream(body)
        routes.orNotFound
          .run(length.fold(request)(n => request.putHeaders(`Content-Length`(n))))
          .flatMap(r => r.bodyText.compile.string.map(r.status -> _))
      }

  /** A ping, padded to `size` bytes. */
  private def ping(size: Int): Stream[IO, Byte] =
    val json = JsonRpcRequest(RequestId.NumberId(1), McpMethod.Ping, None).asJson.noSpaces
    Stream.emits(json.padTo(size, ' ').getBytes).chunkLimit(64).unchunks

  test("a request of the largest size is answered, and one byte more is refused") {
    for
      largest  <- post(ping(1000), None)
      more     <- post(ping(1001), None)
      declared <- post(ping(1001), Some(1001))
    yield
      assertEquals(largest._1, Status.Ok, largest._2)
      assertEquals(more._1, Status.PayloadTooLarge)
      assertEquals(declared._1, Status.PayloadTooLarge)
      assert(clue(more._2).contains("HttpConfig.maxRequestSize (1000 bytes)"))
  }

  test("a body that never ends is refused") {
    for
      read <- Ref.of[IO, Long](0L)
      chunk = Chunk.array(Array.fill(100)(' '.toByte))
      body  = Stream.chunk(chunk).covary[IO].repeat.chunks.evalTap(c => read.update(_ + c.size))
      answer <- post(body.unchunks, None)
      bytes  <- read.get
    yield
      assertEquals(answer._1, Status.PayloadTooLarge)
      // Reads on for a while, so that the client gets to the answer.
      assert(clue(bytes) <= 11200)
  }

  test("a body that is far too large is refused without reading it") {
    for
      read    <- Ref.of[IO, Boolean](false)
      answer  <- post(Stream.exec(read.set(true)) ++ ping(1000), Some(1000000))
      wasRead <- read.get
    yield
      assertEquals(answer._1, Status.PayloadTooLarge)
      assert(!wasRead)
  }
