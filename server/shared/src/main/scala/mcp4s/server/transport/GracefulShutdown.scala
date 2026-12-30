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

import cats.data.Kleisli
import cats.effect.{Deferred, Resource, Temporal}
import cats.syntax.all.*
import fs2.Stream
import fs2.concurrent.SignallingRef
import org.http4s.HttpApp

import scala.concurrent.duration.*

/** Stops a server without waiting for clients that are only connected.
  *
  * Ember waits on shutdown for every open connection, idle ones included, and an MCP client keeps
  * one for as long as it runs. This counts what is actually running instead, so that Ember only has
  * to flush the last bytes.
  */
final private[transport] class GracefulShutdown[F[_]] private (
    running: SignallingRef[F, Long],
    closing: Deferred[F, Unit]
)(using F: Temporal[F]):

  /** Completes when the server closes what clients leave open: SSE streams and WebSockets. */
  def closed: F[Unit] = closing.get

  def close: F[Unit] = closing.complete(()).void

  /** Hold up the shutdown while this is in use. */
  val track: Resource[F, Unit] =
    Resource.make(running.update(_ + 1))(_ => running.update(_ - 1))

  /** Hold up the shutdown while a request is handled or its response body is sent. The body is
    * counted once it runs, so one that is never read cannot be left counted.
    */
  def trackRequests(app: HttpApp[F]): HttpApp[F] =
    Kleisli { req =>
      track.surround(app(req)).map(r => r.withBodyStream(Stream.resource(track) >> r.body))
    }

  /** Wait until nothing is running, for at most `timeout`. */
  def awaitIdle(timeout: FiniteDuration): F[Unit] =
    F.timeoutTo(running.waitUntil(_ == 0), timeout, F.unit)

private[transport] object GracefulShutdown:

  /** What Ember gets to flush once nothing is running, before it drops open connections. */
  val FlushTimeout: FiniteDuration = 250.millis

  def apply[F[_]](using F: Temporal[F]): F[GracefulShutdown[F]] =
    (SignallingRef.of[F, Long](0L), Deferred[F, Unit]).mapN(new GracefulShutdown(_, _))
