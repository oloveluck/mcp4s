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

import cats.effect.{Async, Deferred, Ref}
import cats.effect.std.SecureRandom
import cats.syntax.all.*
import io.circe.Json
import mcp4s.protocol.*

import scala.concurrent.duration.FiniteDuration

/** The tasks of the stateless protocol's tasks extension, shared by every client of a server.
  *
  * Task ids are 128 random bits: knowing one is what lets a client read, feed or cancel a task.
  * Expired tasks are dropped (and cancelled if still running) whenever the store is used.
  */
final private[server] class TaskStore[F[_]] private (
    tasks: Ref[F, Map[String, TaskStore.Entry[F]]],
    random: SecureRandom[F],
    ttl: Option[FiniteDuration],
    pollInterval: Option[FiniteDuration],
    maxTasks: Int
)(using F: Async[F]):
  import TaskStore.*

  private def now: F[Long] = F.realTime.map(_.toMillis)

  /** Register a new working task. Fails if the store is full. */
  def create: F[TaskInfo] =
    for
      bytes <- random.nextBytes(16)
      id = bytes.map(b => f"${b & 0xff}%02x").mkString
      at <- now
      _  <- prune(at)
      entry = Entry[F](id, at, at, ttl.map(_.toMillis), Status.Running, Map.empty, Set.empty, None)
      admitted <- tasks.modify { current =>
        if current.size >= maxTasks then (current, false) else (current + (id -> entry), true)
      }
      _ <- F.raiseUnless(admitted)(
        McpError.InternalError("Too many tasks; try again later")
      )
    yield info(entry)

  /** How to stop the task's work when it is cancelled or expires. */
  def attach(id: String, stop: F[Unit]): F[Unit] =
    tasks.modify { current =>
      current.get(id) match
        case Some(e) if !e.isTerminal => (current.updated(id, e.copy(stop = Some(stop))), F.unit)
        case Some(e) if e.status == Status.Cancelled => (current, stop)
        case _                                       => (current, F.unit)
    }.flatten

  /** Record how the task's work ended, unless it already ended (it was cancelled). */
  def settle(id: String, outcome: Either[Throwable, Json]): F[Unit] =
    val status = outcome match
      case Right(result) => Status.Completed(result)
      case Left(err)     => Status.Failed(errorOf(err))
    now.flatMap { at =>
      tasks.update(current =>
        current.get(id) match
          case Some(e) if !e.isTerminal =>
            current.updated(
              id,
              e.copy(status = status, pending = Map.empty, updatedAt = at, stop = None)
            )
          case _ => current
      )
    }

  /** Park the task on `requests` until `tasks/update` answers every one of them. Each request gets
    * a wire key unique within the task; the answers come back under the caller's keys.
    */
  def await(id: String, requests: Map[String, InputRequest]): F[InputResponses] =
    for
      waits <- requests.toList.traverse((key, request) =>
        Deferred[F, Json].map(d => (key, request, d))
      )
      at <- now
      _  <- tasks.update { current =>
        current.get(id) match
          case Some(e) if !e.isTerminal =>
            val (added, nowUsed) = waits.foldLeft((e.pending, e.usedKeys)) {
              case ((acc, taken), (key, request, d)) =>
                val wire = unique(key, taken)
                (acc + (wire -> Pending(request, d)), taken + wire)
            }
            current.updated(id, e.copy(pending = added, usedKeys = nowUsed, updatedAt = at))
          case _ => current
      }
      answers <- waits.traverse((key, _, d) => d.get.map(key -> _))
    yield answers.toMap

  /** Answer some of the task's input requests. Unknown keys and answers that do not fit their
    * request are ignored, leaving the request pending.
    */
  def answer(id: String, responses: Map[String, Json]): F[Unit] =
    for
      at        <- now
      _         <- prune(at)
      delivered <- tasks.modify { current =>
        current.get(id) match
          case None                     => (current, Left(unknown(id)))
          case Some(e) if !e.isTerminal =>
            val accepted = e.pending.collect {
              case (key, p) if responses.get(key).exists(Answers.valid(p.request, _)) =>
                key -> (p, responses(key))
            }
            val next =
              if accepted.isEmpty then e
              else e.copy(pending = e.pending -- accepted.keySet, updatedAt = at)
            (current.updated(id, next), Right(accepted.values.toList))
          case Some(_) => (current, Right(Nil))
      }
      answers <- delivered.liftTo[F]
      _       <- answers.traverse_((p, answer) => p.answer.complete(answer))
    yield ()

  /** Cancel the task. Cancelling a task that already ended changes nothing. */
  def cancel(id: String): F[Unit] =
    for
      at   <- now
      _    <- prune(at)
      stop <- tasks.modify { current =>
        current.get(id) match
          case None                    => (current, Left(unknown(id)))
          case Some(e) if e.isTerminal => (current, Right(None))
          case Some(e)                 =>
            (
              current.updated(
                id,
                e.copy(status = Status.Cancelled, pending = Map.empty, updatedAt = at, stop = None)
              ),
              Right(e.stop)
            )
      }
      _ <- stop.liftTo[F].flatMap(_.sequence_)
    yield ()

  /** The task as `tasks/get` reports it. */
  def get(id: String): F[DetailedTask] =
    now.flatMap(prune) *> tasks.get.flatMap(
      _.get(id).map(detailed).toRight(unknown(id)).liftTo[F]
    )

  /** Cancel every running task: the server is shutting down. */
  def close: F[Unit] =
    tasks.getAndSet(Map.empty).flatMap(_.values.toList.flatMap(_.stop).sequence_)

  private def prune(at: Long): F[Unit] =
    tasks
      .modify { current =>
        val (expired, live) =
          current.partition((_, e) => e.ttlMs.exists(ttl => at - e.createdAt > ttl))
        (live, expired.values.toList.flatMap(_.stop))
      }
      .flatMap(_.sequence_)

  private def info(e: Entry[F]): TaskInfo =
    TaskInfo(
      taskId = e.id,
      status = e.status match
        case Status.Running if e.pending.nonEmpty => TaskStatus.InputRequired
        case Status.Running                       => TaskStatus.Working
        case Status.Completed(_)                  => TaskStatus.Completed
        case Status.Failed(_)                     => TaskStatus.Failed
        case Status.Cancelled                     => TaskStatus.Cancelled
      ,
      createdAt = Iso8601.format(e.createdAt),
      lastUpdatedAt = Iso8601.format(e.updatedAt),
      ttlMs = e.ttlMs,
      pollIntervalMs = pollInterval.map(_.toMillis)
    )

  private def detailed(e: Entry[F]): DetailedTask =
    e.status match
      case Status.Completed(result)             => DetailedTask(info(e), result = Some(result))
      case Status.Failed(error)                 => DetailedTask(info(e), error = Some(error))
      case Status.Running if e.pending.nonEmpty =>
        DetailedTask(info(e), inputRequests = Some(e.pending.view.mapValues(_.request).toMap))
      case _ => DetailedTask(info(e))

private[server] object TaskStore:

  def apply[F[_]: Async](
      ttl: Option[FiniteDuration],
      pollInterval: Option[FiniteDuration],
      maxTasks: Int
  ): F[TaskStore[F]] =
    (Ref.of[F, Map[String, Entry[F]]](Map.empty), SecureRandom.javaSecuritySecureRandom[F])
      .mapN((tasks, random) => new TaskStore(tasks, random, ttl, pollInterval, maxTasks))

  final private case class Pending[F[_]](request: InputRequest, answer: Deferred[F, Json])

  private enum Status:
    case Running
    case Completed(result: Json)
    case Failed(error: JsonRpcError)
    case Cancelled

  final private case class Entry[F[_]](
      id: String,
      createdAt: Long,
      updatedAt: Long,
      ttlMs: Option[Long],
      status: Status,
      pending: Map[String, Pending[F]],
      usedKeys: Set[String],
      stop: Option[F[Unit]]
  ):
    def isTerminal: Boolean = status != Status.Running

  private def unique(key: String, taken: Set[String]): String =
    if !taken.contains(key) then key
    else Iterator.from(2).map(n => s"$key~$n").find(k => !taken.contains(k)).get

  private def unknown(id: String): McpError = McpError.InvalidParams(s"Unknown task: $id")

  private def errorOf(err: Throwable): JsonRpcError = err match
    case e: McpError => McpError.toJsonRpcError(e)
    case e           => JsonRpcError.internalError(Option(e.getMessage).getOrElse(e.toString))

/** Whether an answer has the shape its input request's result type requires. */
private[server] object Answers:
  import Codecs.given

  def valid(request: InputRequest, answer: Json): Boolean = request match
    case InputRequest.Elicit(_) => answer.as[ElicitResult].isRight
    case InputRequest.Sample(_) => answer.as[CreateMessageResult].isRight
    case InputRequest.ListRoots => answer.as[ListRootsResult].isRight
