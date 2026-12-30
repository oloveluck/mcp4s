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

import cats.effect.{Deferred, IO}
import cats.syntax.all.*
import fs2.Stream
import mcp4s.protocol.*
import mcp4s.server.*
import mcp4s.server.dsl.{Resource, *}
import munit.CatsEffectSuite
import org.typelevel.otel4s.trace.Tracer

import scala.concurrent.duration.*

/** Releasing a session's streams must never wait for a client that stopped reading. */
class HttpSessionSpec extends CatsEffectSuite:

  given Tracer[IO] = Tracer.noop[IO]

  private val server: Server[IO] =
    Server.fromTools[IO](ServerInfo("test", "1.0.0"), Tools.empty[IO])

  private val tinyQueue = SessionConfig(maxQueueSize = 1)
  private val message   = JsonRpcNotification("notifications/message", None)

  test("a request stream with a full queue can still be released") {
    HttpSession.create[IO](server, tinyQueue).flatMap { session =>
      session
        .requestStream(RequestId.NumberId(1))
        .use(_.send(message))
        .timeoutAndForget(5.seconds)
    }
  }

  test("a session whose client stopped reading can still be shut down") {
    HttpSession.create[IO](server, tinyQueue).flatMap { session =>
      session.standaloneStream.allocated.flatMap { (stream, _) =>
        stream.traverse_(_.send(message)) *> session.shutdown.timeoutAndForget(5.seconds)
      }
    }
  }

  test("a closed stream delivers what was queued, then ends") {
    HttpSession.create[IO](server).flatMap { session =>
      session.requestStream(RequestId.NumberId(1)).use { stream =>
        stream.send(message) *> stream.close *>
          stream.messages.compile.toList.map(assertEquals(_, List[JsonRpcMessage](message)))
      }
    }
  }

  test("stopping the session manager shuts its sessions down") {
    for
      stopped <- Deferred[IO, Unit]
      watched = McpServer[IO](ServerInfo("watched", "1.0.0"))
        .withResources(
          Resource.subscribable[IO](
            "file:///a",
            "A",
            Stream.never[IO].onFinalize(stopped.complete(()).void)
          )(uri => IO.pure(text(uri, "a")))
        )
        .toServer
      _ <- SessionManager.withCleanup[IO](watched).use(_.create *> IO.sleep(100.millis))
      _ <- stopped.get.timeout(5.seconds)
    yield ()
  }
