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

import cats.effect.{Async, Deferred, Fiber, Ref}
import cats.effect.syntax.all.*
import cats.syntax.all.*
import io.circe.Json
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given
import mcp4s.server.StatelessHandler
import mcp4s.server.StatelessHandler.Outcome

/** Per-message era routing for message-stream transports (stdio, WebSocket).
  *
  * One connection can carry both eras. A 2026-07-28 request (it carries the modern `_meta`, or is
  * `server/discover` or `subscriptions/listen`) is answered statelessly by the
  * [[StatelessHandler]]; everything else goes to the connection's legacy [[ServerSession]]. Modern
  * requests run in fibers keyed by request id, so `notifications/cancelled` stops them,
  * `subscriptions/listen` included.
  */
final private[transport] class ModernRouter[F[_]] private (
    handler: StatelessHandler[F],
    running: Ref[F, Map[RequestId, Fiber[F, Throwable, Unit]]]
)(using F: Async[F]):

  /** Handle `message` when it belongs to the modern era: `None` means the caller should route it to
    * the legacy session; `Some` means it was taken (any reply goes out through `send`).
    */
  def route(message: JsonRpcMessage, send: JsonRpcMessage => F[Unit]): F[Option[Unit]] =
    message match
      case req: JsonRpcRequest if StatelessHandler.isModern(req) => start(req, send).map(Some(_))
      case n: JsonRpcNotification if n.method == McpMethod.Cancelled =>
        cancelledId(n).flatTraverse(cancel)
      case _ => F.pure(None)

  /** Run a modern request to completion (or cancellation), sending its reply and notifications. */
  private def start(req: JsonRpcRequest, send: JsonRpcMessage => F[Unit]): F[Unit] =
    val body: F[Unit] = handler.handle(req, send).flatMap {
      case Outcome.Reply(message, _)        => send(message)
      case Outcome.Listen(_, notifications) => notifications.evalMap(send).compile.drain
    }
    F.uncancelable { poll =>
      for
        // The handler waits until it is registered, or a cancellation could miss it, and one that
        // finished first would stay registered.
        registered <- Deferred[F, Unit]
        fiber      <- (registered.get *> body).guarantee(running.update(_ - req.id)).start
        _          <- running.update(_.updated(req.id, fiber))
        _          <- registered.complete(())
        _          <- poll(fiber.join)
      yield ()
    }

  private def cancel(id: RequestId): F[Option[Unit]] =
    running.modify(m => (m - id, m.get(id))).flatMap {
      case Some(fiber) => fiber.cancel.as(Some(()))
      case None        => F.pure(None)
    }

  private def cancelledId(n: JsonRpcNotification): Option[RequestId] =
    n.params.getOrElse(Json.Null).hcursor.get[RequestId]("requestId").toOption

  /** Cancel every running modern request (connection closed). */
  def close: F[Unit] = running.getAndSet(Map.empty).flatMap(_.values.toList.traverse_(_.cancel))

private[transport] object ModernRouter:
  def apply[F[_]: Async](handler: StatelessHandler[F]): F[ModernRouter[F]] =
    Ref
      .of[F, Map[RequestId, Fiber[F, Throwable, Unit]]](Map.empty)
      .map(new ModernRouter(handler, _))
