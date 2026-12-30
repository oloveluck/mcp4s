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

import cats.effect.IO
import cats.syntax.all.*
import com.comcast.ip4s.*
import io.circe.syntax.*
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given
import mcp4s.server.*
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.*
import org.http4s.implicits.*
import org.typelevel.ci.CIString
import org.typelevel.otel4s.trace.Tracer

/** Which `Host` headers a server answers to. */
class AllowedHostsSpec extends CatsEffectSuite:

  given Tracer[IO] = Tracer.noop[IO]

  private val ping =
    JsonRpcRequest(RequestId.NumberId(1), McpMethod.Ping, None).asJson

  /** The status and body of a request to `config`'s server under the name `host`. */
  private def reach(host: String, config: HttpConfig): IO[(Status, String)] =
    HttpTransport
      .routes[IO](McpServer[IO](ServerInfo("named", "1.0.0")).toServer, config)
      .use { routes =>
        routes.orNotFound
          .run(
            Request[IO](Method.POST, uri"/mcp")
              .withEntity(ping)
              .putHeaders(Header.Raw(CIString("Host"), host))
          )
          .flatMap(r => r.bodyText.compile.string.tupleLeft(r.status))
      }

  private def isRefused(host: String, config: HttpConfig): IO[Boolean] =
    reach(host, config).map(_._1 == Status.Forbidden)

  test("by default only localhost is accepted, and the refusal names the setting") {
    for
      local  <- isRefused("localhost:3000", HttpConfig())
      remote <- reach("mcp.example.com", HttpConfig())
    yield
      assert(!local)
      assertEquals(remote._1, Status.Forbidden)
      assert(remote._2.contains("mcp.example.com") && remote._2.contains("allowedHosts"), remote._2)
  }

  test("allowedHosts adds names, whatever their port and case") {
    val config = HttpConfig(allowedHosts = Set("mcp.example.com"))
    List(
      "mcp.example.com"      -> false,
      "MCP.example.com:8443" -> false,
      "localhost:3000"       -> false,
      "evil.example.com"     -> true,
      ":"                    -> true
    ).traverse_ { (host, refused) =>
      isRefused(host, config).map(assertEquals(_, refused, host))
    }
  }

  test("a `*` in allowedHosts accepts any name") {
    isRefused("10.0.3.7:3000", HttpConfig(allowedHosts = Set("*"))).map(refused => assert(!refused))
  }

  test("a server bound to one address of its own accepts any name") {
    isRefused("mcp.example.com", HttpConfig(host = host"10.0.0.5")).map(refused => assert(!refused))
  }
