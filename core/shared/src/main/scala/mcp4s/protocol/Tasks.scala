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

package mcp4s.protocol

import io.circe.{Decoder, Json}

// The tasks extension (SEP-2663) for the stateless revision (2026-07-28): a server may answer a
// `tools/call` with a task the client polls with `tasks/get`, feeds input with `tasks/update` and
// stops with `tasks/cancel`.
// Spec ref: https://modelcontextprotocol.io/extensions/tasks

/** The tasks extension: its identifier and how each side declares it. */
object TasksExtension:
  val Id: String = "io.modelcontextprotocol/tasks"

  /** Whether a client declares the extension, for this request. */
  def declaredBy(caps: ClientCapabilities): Boolean = caps.extensions.exists(_.contains(Id))

  /** Whether a server offers the extension. */
  def offeredBy(caps: ServerCapabilities): Boolean = caps.extensions.exists(_.contains(Id))

  /** `caps` with the extension declared. */
  def declare(caps: ClientCapabilities): ClientCapabilities =
    caps.copy(extensions = Some(caps.extensions.getOrElse(Map.empty) + (Id -> Json.obj())))

  /** `caps` with the extension offered. */
  def offer(caps: ServerCapabilities): ServerCapabilities =
    caps.copy(extensions = Some(caps.extensions.getOrElse(Map.empty) + (Id -> Json.obj())))

  /** The client capabilities a server reports missing when a tool needs a task. */
  val required: ClientCapabilities = declare(ClientCapabilities())

/** The state of a task: what `tools/call` returns when it creates one (with `resultType: "task"`),
  * and the common part of every `tasks/get` answer.
  *
  * @param ttlMs
  *   how long, in milliseconds from creation, the server keeps the task; `None` (sent as `null`)
  *   means no limit
  * @param pollIntervalMs
  *   how often the server suggests polling `tasks/get`
  */
final case class TaskInfo(
    taskId: String,
    status: TaskStatus,
    createdAt: String,
    lastUpdatedAt: String,
    ttlMs: Option[Long],
    pollIntervalMs: Option[Long] = None,
    statusMessage: Option[String] = None
):
  def isTerminal: Boolean = status match
    case TaskStatus.Completed | TaskStatus.Failed | TaskStatus.Cancelled => true
    case _                                                               => false

/** A `tasks/get` answer: the task's state with whatever its status carries inline.
  *
  * @param result
  *   when `completed`: the request's result (for `tools/call`, the tool result, which may itself be
  *   a tool error)
  * @param error
  *   when `failed`: the JSON-RPC error the request ended with
  * @param inputRequests
  *   when `input_required`: what the server needs, keyed by ids the client answers with
  *   `tasks/update`
  */
final case class DetailedTask(
    task: TaskInfo,
    result: Option[Json] = None,
    error: Option[JsonRpcError] = None,
    inputRequests: Option[Map[String, InputRequest]] = None
):
  def taskId: String     = task.taskId
  def status: TaskStatus = task.status

  /** The tool result of a completed `tools/call` task. */
  def toolResult: Option[Decoder.Result[ToolResult]] =
    import Codecs.given
    result.map(_.as[ToolResult])

/** Whether a `tools/call` made with the tasks extension ended at once or created a task. */
enum ToolCallOutcome:
  case Completed(result: ToolResult)
  case Created(task: TaskInfo)
