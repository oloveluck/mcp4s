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

import cats.effect.{Async, Ref}
import cats.effect.std.Queue
import cats.syntax.all.*
import fs2.Stream

import scala.concurrent.duration.*

/** Delivery of a server's list and resource changes. */
private[server] object ChangeStreams:

  private val FirstRetry: FiniteDuration = 1.second
  private val MaxRetry: FiniteDuration   = 1.minute

  /** `first`, then `source` without ever making it wait, also while `first` is unread: an element
    * that is still unread when it comes again is delivered once. Change notifications only say what
    * to read again, so nothing is lost, and what is held for a client that has stopped reading
    * stays small.
    */
  def coalesce[F[_]: Async, A](first: Option[A], source: Stream[F, A]): Stream[F, A] =
    Stream
      .eval((Ref.of[F, Set[A]](Set.empty), Queue.bounded[F, Unit](1)).tupled)
      .flatMap { (unread, ready) =>
        val rest = Stream
          .repeatEval(ready.take *> unread.getAndSet(Set.empty))
          .flatMap(Stream.iterable)
        (Stream.fromOption(first) ++ rest)
          .concurrently(source.evalMap(a => unread.update(_ + a) *> ready.tryOffer(()).void))
      }

  /** `source`, started again after a pause whenever it fails: one failed poll must not end the
    * notifications for good. The pause doubles, up to a minute, while `source` fails sooner than
    * that after a start.
    */
  def retrying[F[_], A](what: String, source: Stream[F, A])(using F: Async[F]): Stream[F, A] =
    def go(pause: FiniteDuration): Stream[F, A] =
      Stream.eval(F.monotonic).flatMap { started =>
        source.handleErrorWith { err =>
          Stream
            .eval(F.monotonic.map(now => if now - started > MaxRetry then FirstRetry else pause))
            .flatMap { p =>
              Stream.exec(
                F.delay(
                  System.err.println(s"[MCP] the server's $what failed, retrying in $p: $err")
                ) *> F.sleep(p)
              ) ++ go((p * 2).min(MaxRetry))
            }
        }
      }
    go(FirstRetry)
