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

import cats.{ApplicativeError, MonadThrow}
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given

/** Context passed to tool (and context-aware prompt) handlers.
  *
  * Gives a handler what the protocol lets it ask of the client while it runs: user input
  * (elicitation), LLM completions (sampling), the client's roots, progress reporting and logging.
  *
  * The same handler code works on both protocol eras:
  *
  *   - with a legacy (handshake-based) client, `sampling`, `elicitation`, `listRoots` and `inputs`
  *     send server-to-client requests and wait for the answers;
  *   - with a 2026-07-28 client they use multi round-trip requests: the server answers the call
  *     with an `input_required` result, the client retries with the answers, and the handler runs
  *     again from the start, this time receiving them. Code a handler runs before it asks for input
  *     therefore runs once per round and should be free of side effects that must not repeat.
  *
  * @example
  *   {{{
  * import mcp4s.server.dsl.*
  *
  * Tool("smart-calc").withDescription("Calculate with LLM help").input[Args].handleWith[IO] { (args, ctx) =>
  *   for
  *     _ <- ctx.log(LogLevel.Info, "Starting calculation")
  *     _ <- ctx.progress(0.5, Some(1.0))
  *     result <- ctx.sampling.createMessage(CreateMessageParams(
  *       messages = List(SamplingMessage(Role.User, SamplingTextContent(args.query))),
  *       maxTokens = 100
  *     ))
  *   yield ToolResult.text(result.content match {
  *     case SamplingTextContent(text) => text
  *     case _ => "Unexpected response type"
  *   })
  * }
  *   }}}
  */
trait ToolContext[F[_]]:

  /** Ask the client's LLM for a completion (`sampling/createMessage`). */
  def sampling: SamplingRequester[F]

  /** Ask the user for input (`elicitation/create`). */
  def elicitation: ElicitationRequester[F]

  /** Ask for the client's roots (`roots/list`). Fails when the client does not offer roots. */
  def listRoots: F[ListRootsResult]

  /** Ask for several inputs at once, keyed by names of the handler's choosing.
    *
    * Returns the client's answer to every request, as the raw result object (decode it with the
    * matching codec: `ElicitResult`, `CreateMessageResult` or `ListRootsResult`). With a 2026-07-28
    * client all of them travel in a single `input_required` round; a request the client never
    * answered is asked again.
    */
  def inputs(requests: Map[String, InputRequest]): F[InputResponses]

  /** Report progress for the current request (sent only when the client asked for progress).
    *
    * @param progress
    *   Current progress value
    * @param total
    *   Optional total value (for percentage calculation)
    * @param message
    *   Optional description of what is happening, for the user
    */
  def progress(progress: Double, total: Option[Double], message: Option[String] = None): F[Unit]

  /** Emit a log message to the client. Dropped when the client did not ask for messages at this
    * level (`logging/setLevel` in legacy sessions, the request's `logLevel` in 2026-07-28).
    */
  def log(level: LogLevel, message: String, data: Option[Json] = None): F[Unit]

  /** The id of the request being handled. */
  def requestId: RequestId

  /** The capabilities the client declared: per request in 2026-07-28, at `initialize` before. */
  def clientCapabilities: ClientCapabilities

  /** Continue as a task. For a tool whose tasks start on request ([[TaskStart.OnRequest]]), called
    * with the tasks extension: the call answers with a task at this point, and the rest of the
    * handler runs in the background, asking for further input through the task. Anywhere else this
    * does nothing.
    */
  def startTask: F[Unit]

object ToolContext:

  /** Create a context whose `inputs` are answered one request at a time through the given
    * requesters (how a legacy session reaches its client).
    *
    * @param progressToken
    *   the client's `_meta.progressToken`; without it the client did not ask for progress, and none
    *   is reported
    */
  def apply[F[_]](
      sampler: SamplingRequester[F],
      eliciter: ElicitationRequester[F],
      reqId: RequestId,
      progressToken: Option[RequestId],
      progressFn: (RequestId, Double, Option[Double], Option[String]) => F[Unit],
      loggingFn: (LogLevel, String, Option[Json]) => F[Unit],
      roots: Option[F[ListRootsResult]] = None,
      capabilities: ClientCapabilities = ClientCapabilities()
  )(using F: MonadThrow[F]): ToolContext[F] =
    new ToolContext[F]:
      def sampling: SamplingRequester[F]         = sampler
      def elicitation: ElicitationRequester[F]   = eliciter
      def requestId: RequestId                   = reqId
      def clientCapabilities: ClientCapabilities = capabilities
      def listRoots: F[ListRootsResult]          =
        roots.getOrElse(F.raiseError(McpError.CapabilityNotSupported("roots")))
      def inputs(requests: Map[String, InputRequest]): F[InputResponses] =
        sequentialInputs(this, requests)
      def progress(prog: Double, total: Option[Double], message: Option[String]): F[Unit] =
        progressToken.traverse_(progressFn(_, prog, total, message))
      def log(level: LogLevel, message: String, data: Option[Json]): F[Unit] =
        loggingFn(level, message, data)
      def startTask: F[Unit] = F.unit

  /** Create a minimal tool context without progress/logging/elicitation support */
  def minimal[F[_]](sampler: SamplingRequester[F], reqId: RequestId)(using
      F: ApplicativeError[F, Throwable]
  ): ToolContext[F] =
    MinimalToolContext(sampler, ElicitationRequester.unsupported[F], reqId)

  /** Create a minimal tool context with elicitation support */
  def minimal[F[_]](
      sampler: SamplingRequester[F],
      eliciter: ElicitationRequester[F],
      reqId: RequestId
  )(using F: ApplicativeError[F, Throwable]): ToolContext[F] =
    MinimalToolContext(sampler, eliciter, reqId)

  /** Answer `requests` one at a time through the context's single-request methods. */
  private[server] def sequentialInputs[F[_]](
      ctx: ToolContext[F],
      requests: Map[String, InputRequest]
  )(using
      F: MonadThrow[F]
  ): F[InputResponses] =
    requests.toList
      .traverse { (key, request) =>
        val answer: F[Json] = request match
          case InputRequest.Elicit(p) => ctx.elicitation.elicit(p).map(_.asJson)
          case InputRequest.Sample(p) => ctx.sampling.createMessage(p).map(_.asJson)
          case InputRequest.ListRoots => ctx.listRoots.map(_.asJson)
        answer.tupleLeft(key)
      }
      .map(_.toMap)

  final private class MinimalToolContext[F[_]](
      val sampler: SamplingRequester[F],
      val eliciter: ElicitationRequester[F],
      val reqId: RequestId
  )(using F: ApplicativeError[F, Throwable])
      extends ToolContext[F]:
    def sampling: SamplingRequester[F]         = sampler
    def elicitation: ElicitationRequester[F]   = eliciter
    def requestId: RequestId                   = reqId
    def clientCapabilities: ClientCapabilities = ClientCapabilities()
    def listRoots: F[ListRootsResult] = F.raiseError(McpError.CapabilityNotSupported("roots"))
    def inputs(requests: Map[String, InputRequest]): F[InputResponses] =
      if requests.isEmpty then F.pure(Map.empty)
      else F.raiseError(McpError.CapabilityNotSupported(requests.values.head.method))
    def progress(prog: Double, total: Option[Double], message: Option[String]): F[Unit] = F.unit
    def log(level: LogLevel, message: String, data: Option[Json]): F[Unit]              = F.unit
    def startTask: F[Unit]                                                              = F.unit
