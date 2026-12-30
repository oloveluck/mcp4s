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

package mcp4s.client.transport

import cats.effect.IO
import fs2.io.file.Files
import mcp4s.protocol.*
import munit.CatsEffectSuite

import scala.concurrent.duration.*

/** Runs small shell scripts as servers. */
class StdioClientTransportSpec extends CatsEffectSuite:

  private def script(code: String, args: String*): ClientTransport[IO] =
    StdioClientTransport[IO](
      StdioTransportConfig("sh", List("-c", code, "server") ++ args)
    )

  private val ping = JsonRpcRequest(RequestId.NumberId(1), McpMethod.Ping, None)

  test("a server sees the end of its input and finishes before it is stopped") {
    Files[IO].tempDirectory.use { dir =>
      val marker = dir / "finished"
      val echo   = """while read -r line; do echo "$line"; done; sleep 0.2; echo yes > "$1""""
      for
        reply <- script(echo, marker.toString).open.use { channel =>
          channel.send(ping) *> channel.incoming.head.compile.lastOrError
        }
        finished <- Files[IO].exists(marker)
      yield
        assertEquals(reply, ping)
        assert(finished, "the server was stopped before it could finish")
    }
  }

  test("a server that ignores the end of its input is stopped") {
    script("while :; do sleep 0.1; done").open
      .use(_ => IO.unit)
      .timed
      .map((elapsed, _) => assert(elapsed < 10.seconds, s"took $elapsed"))
  }
