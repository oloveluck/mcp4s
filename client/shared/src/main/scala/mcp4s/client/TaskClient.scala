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

package mcp4s.client

import cats.effect.Temporal
import io.circe.Encoder
import mcp4s.protocol.*

import scala.concurrent.duration.FiniteDuration

/** The tasks extension (`io.modelcontextprotocol/tasks`) on a 2026-07-28 connection.
  *
  * The client opts in per call: only [[callTool]] declares the extension, so a server answers every
  * other call of the connection as usual. A server may still answer at once, so [[callTool]]
  * returns either the tool result or the task it created.
  *
  * {{{
  * conn.tasks.callTool("render", args).flatMap {
  *   case ToolCallOutcome.Completed(result) => IO.pure(result)
  *   case ToolCallOutcome.Created(task)     => conn.tasks.await(task.taskId)
  * }
  * }}}
  *
  * On a legacy (2025-11-25) session, use `callToolTask` and its companions on the connection.
  */
trait TaskClient[F[_]]:

  /** Whether the server offers the extension (and the connection speaks 2026-07-28). */
  def offered: Boolean

  /** Call a tool, letting the server answer with a task. */
  def callTool[A: Encoder](name: String, arguments: A): F[ToolCallOutcome]

  /** The task's current state, with its result, error or pending input requests (`tasks/get`). */
  def get(taskId: String): F[DetailedTask]

  /** Answer some of the task's pending input requests, keyed as `inputRequests` keys them
    * (`tasks/update`).
    */
  def update(taskId: String, responses: InputResponses): F[Unit]

  /** Cancel the task (`tasks/cancel`). Cancelling a finished task changes nothing. */
  def cancel(taskId: String): F[Unit]

  /** Poll the task until it ends, answering its input requests with the client's handlers.
    *
    * Returns the tool result (which may be a tool error); fails with the task's error if it failed,
    * or if it was cancelled.
    *
    * @param pollInterval
    *   how often to poll; by default as the server suggests, else every second
    */
  def await(taskId: String, pollInterval: Option[FiniteDuration] = None)(using
      Temporal[F]
  ): F[ToolResult]
