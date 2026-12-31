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

package mcp4s.examples

import cats.effect.IO
import cats.syntax.all.*
import com.comcast.ip4s.port
import mcp4s.client.*
import mcp4s.client.transport.*
import mcp4s.protocol.{Resource as _, *}
import mcp4s.server.McpServer
import mcp4s.server.dsl.*
import mcp4s.server.transport.*
import munit.CatsEffectSuite
import org.http4s.ember.client.EmberClientBuilder
import org.typelevel.otel4s.trace.Tracer

import scala.concurrent.duration.*

/** One resource may hold several contents. */
class ResourceContentsSpec extends CatsEffectSuite:

  given Tracer[IO] = Tracer.noop[IO]

  private val notes =
    List("a", "b").map(n => ResourceContent.text(s"notes://$n", s"note $n"))

  private val collections = Resource.collection[IO]("notes://all", "All notes")(IO.pure(notes)) |+|
    Resource.collection[IO]("notes://none", "No notes")(IO.pure(Nil))

  private val single = Resource.text[IO]("readme://", "README")("read me")

  // Matched by scanning the composition rather than by looking the URI up.
  private val template = Resource.template[IO]("user://{id}", "User")(uri =>
    IO.pure(ResourceContent.text(uri, "a user"))
  )

  private def server(resources: mcp4s.server.Resources[IO]) =
    McpServer[IO](ServerInfo("notes", "1.0.0")).withResources(resources).toServer

  private val servers = List(
    "one server"               -> server(collections |+| single),
    "a server with a template" -> server(single |+| template |+| collections),
    "two servers combined"     -> (server(single |+| template) |+| server(collections))
  )

  for
    (name, server) <- servers
    protocol       <- List(ProtocolPreference.Legacy, ProtocolPreference.Stateless())
  do
    test(s"$name, $protocol: every content of a resource reaches the client") {
      (for
        s <- HttpTransport.serve[IO](
          server,
          HttpConfig(port = port"0", shutdownTimeout = 1.second)
        )
        http       <- EmberClientBuilder.default[IO].build
        connection <- HttpClientTransport.connect[IO](
          McpClient.from[IO](ClientInfo("reader", "1.0.0")),
          HttpTransportConfig[IO](
            s"http://localhost:${s.address.getPort}/mcp",
            protocol = protocol
          ),
          http
        )
      yield connection).use { connection =>
        for
          _ <- connection.readResourceContents("notes://all").assertEquals(notes)
          _ <- connection.readResource("notes://all").assertEquals(notes.head)
          _ <- connection.readResourceContents("notes://none").assertEquals(Nil)
          _ <- connection
            .readResourceContents("readme://")
            .map(_.map(_.text))
            .assertEquals(
              List(Some("read me"))
            )
          missing <- connection.readResourceContents("notes:nowhere").attempt
        yield assert(missing.isLeft, missing)
      }
    }
