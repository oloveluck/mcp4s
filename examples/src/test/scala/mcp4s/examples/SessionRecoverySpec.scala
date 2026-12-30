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

import scala.concurrent.duration.*

import cats.effect.{IO, Ref, Resource as CatsResource}
import cats.effect.std.NonEmptyHotswap
import cats.syntax.all.*
import fs2.concurrent.Topic
import io.circe.Json
import io.circe.parser.decode
import mcp4s.client.*
import mcp4s.client.transport.*
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given
import mcp4s.server.*
import mcp4s.server.transport.*
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.client.Client
import org.typelevel.otel4s.trace.Tracer

/** A session-based client whose server restarts, and so forgets the session. */
class SessionRecoverySpec extends CatsEffectSuite:

  given Tracer[IO] = Tracer.noop[IO]

  import mcp4s.server.dsl.*

  override val munitIOTimeout: FiniteDuration = 20.seconds

  private class Fixture(
      val changes: Topic[IO, Unit],
      val received: Ref[IO, List[String]],
      val updates: Ref[IO, Int],
      current: Ref[IO, HttpApp[IO]],
      servers: NonEmptyHotswap[IO, Option[Unit]]
  ):
    private val server: Server[IO] =
      McpServer[IO](ServerInfo("restarting", "1"))
        .withTools(Tool("echo").handle[IO](_ => IO.pure(ok("echoed"))))
        .withResources(
          Resource.subscribable[IO]("file:///watched", "Watched", changes.subscribe(16)) { uri =>
            IO.pure(text(uri, "content"))
          }
        )
        .toServer

    /** Replace the server with a new one, which takes `sessions` sessions. */
    def restart(sessions: Int = 10): IO[Unit] =
      val config = HttpConfig(sessionConfig = SessionConfig(maxSessions = sessions))
      servers.swap(
        HttpTransport
          .routes[IO](server, config)
          .evalMap(r => current.set(r.orNotFound))
          .map(Some(_))
      )

    /** Records the methods of the requests that the server receives. */
    private val app = HttpApp[IO] { req =>
      req.bodyText.compile.string.flatMap { body =>
        val method = decode[JsonRpcMessage](body).toOption.collect {
          case r: JsonRpcRequest      => r.method
          case n: JsonRpcNotification => n.method
        }
        method.traverse_(m => received.update(_ :+ m)) *>
          current.get.flatMap(_.run(req.withBodyStream(fs2.Stream.emits(body.getBytes))))
      }
    }

    val connect: CatsResource[IO, McpConnection[IO]] =
      val client = McpClientBuilder[IO]("c", "1")
        .withNotifications(Notifications[IO] { case ServerNotification.ResourceUpdated(_) =>
          updates.update(_ + 1)
        })
        .toClient
      HttpClientTransport.connect[IO](
        client,
        HttpTransportConfig("http://localhost/mcp", protocol = ProtocolPreference.Legacy),
        Client.fromHttpApp(app)
      )

  private def withServer(test: Fixture => IO[Unit]): IO[Unit] =
    NonEmptyHotswap.empty[IO, Unit].use { servers =>
      (
        Topic[IO, Unit],
        Ref.of[IO, List[String]](Nil),
        Ref.of[IO, Int](0),
        Ref.of[IO, HttpApp[IO]](HttpApp.notFound[IO]),
        IO.pure(servers)
      ).mapN(Fixture(_, _, _, _, _)).flatMap(f => f.restart() *> test(f))
    }

  private def echo(connection: McpConnection[IO]): IO[Unit] =
    connection.callTool("echo", Json.obj()).map(r => assertEquals(r.textContent, "echoed"))

  test("calls go on in one new session after a restart") {
    withServer { f =>
      f.connect.use { connection =>
        for
          _        <- echo(connection)
          _        <- f.restart() *> f.received.set(Nil)
          _        <- echo(connection).parReplicateA_(20)
          received <- f.received.get
        yield assertEquals(received.count(_ == McpMethod.Initialize), 1)
      }
    }
  }

  test("a new session has the subscriptions and log level of the old one, without any call") {
    withServer { f =>
      f.connect.use { connection =>
        val awaitUpdate = f.updates.set(0) *>
          (f.changes.publish1(()) *> IO.sleep(50.millis) *> f.updates.get).iterateUntil(_ > 0)
        for
          _        <- connection.setLogLevel(LogLevel.Error)
          _        <- connection.subscribeResource("file:///watched")
          _        <- awaitUpdate
          _        <- f.restart() *> f.received.set(Nil)
          _        <- awaitUpdate
          received <- f.received.get
          _        <- connection.unsubscribeResource("file:///watched")
          _        <- f.restart() *> f.received.set(Nil)
          _        <- echo(connection)
          later    <- f.received.get
        yield
          assertEquals(received.take(2), List(McpMethod.Initialize, McpMethod.Initialized))
          assertEquals(
            received.drop(2).toSet,
            Set(McpMethod.LoggingSetLevel, McpMethod.ResourcesSubscribe)
          )
          assert(!clue(later).contains(McpMethod.ResourcesSubscribe))
      }
    }
  }

  test("a client that gets no new session says why, and tries again on the next call") {
    withServer { f =>
      f.connect.use { connection =>
        for
          _      <- f.restart(sessions = 0)
          failed <- connection.callTool("echo", Json.obj()).attempt
          _      <- f.restart()
          _      <- echo(connection)
        yield assert(clue(failed).isLeft)
      }
    }
  }
