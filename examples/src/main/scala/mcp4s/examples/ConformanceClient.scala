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

import cats.effect.{ExitCode, IO, IOApp}
import cats.syntax.all.*
import io.circe.Json
import io.circe.parser.parse
import io.circe.syntax.*
import org.http4s.ember.client.EmberClientBuilder
import org.typelevel.otel4s.trace.Tracer
import mcp4s.client.*
import mcp4s.client.transport.*
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given

/** Client side of the MCP conformance suite.
  *
  * The suite starts a scenario's mock server and runs this program with the server URL as the last
  * argument. The environment names the scenario (`MCP_CONFORMANCE_SCENARIO`), the protocol revision
  * under test (`MCP_CONFORMANCE_PROTOCOL_VERSION`) and scenario inputs (`MCP_CONFORMANCE_CONTEXT`).
  *
  * {{{
  * npx conformance client --command "sbt -batch 'examples/runMain mcp4s.examples.ConformanceClient'" \
  *   --scenario tools_call --spec-version 2026-07-28
  * }}}
  */
object ConformanceClient extends IOApp:

  def run(args: List[String]): IO[ExitCode] =
    given Tracer[IO] = Tracer.noop[IO]
    val env          = sys.env
    val scenario     = env.getOrElse("MCP_CONFORMANCE_SCENARIO", "tools_call")
    val context      = env.get("MCP_CONFORMANCE_CONTEXT").flatMap(parse(_).toOption)
    // The revision under test decides the era; with none given, discover it.
    val protocol = env.get("MCP_CONFORMANCE_PROTOCOL_VERSION") match
      case Some(v) if McpVersion.isModern(v) => ProtocolPreference.Stateless(v)
      case Some(_)                           => ProtocolPreference.Legacy
      case None                              => ProtocolPreference.Auto

    args.lastOption match
      case None =>
        IO.println("Usage: ConformanceClient <server-url>").as(ExitCode(2))
      case Some(url) =>
        EmberClientBuilder
          .default[IO]
          .build
          .use { http =>
            HttpClientTransport
              .connect[IO](client, HttpTransportConfig[IO](url, protocol = protocol), http)
              .use(conn => runScenario(scenario, conn, context))
          }
          .as(ExitCode.Success)
          .handleErrorWith(err =>
            IO.println(s"[$scenario] failed: ${err.getMessage}").as(ExitCode.Error)
          )

  /** A client with every input capability, answering like a cooperative user and model. */
  val client: McpClient[IO] =
    McpClient
      .builder[IO](ClientInfo("mcp4s-conformance-client", "1.0.0"))
      .withRoots(Roots[IO](Root("file:///test/root", Some("Test Root"))))
      .withSampling(Samplings[IO] { _ =>
        IO.pure(
          CreateMessageResult(Role.Assistant, SamplingTextContent("Hello there!"), "test-model")
        )
      })
      .withElicitation(Elicitations[IO] {
        case form: ElicitFormParams =>
          IO.pure(ElicitResult(ElicitAction.Accept, Some(answers(form))))
        case _ => IO.pure(ElicitResult(ElicitAction.Accept))
      })
      .toClient

  /** Fill a form: each field's default if it has one, otherwise a plausible value of its type. */
  private def answers(form: ElicitFormParams): Map[String, Json] =
    form.requestedSchema.properties.getOrElse(Map.empty).map { (name, p) =>
      name -> p.default.getOrElse(p.`type` match
        case Some("boolean")            => Json.True
        case Some("number" | "integer") => Json.fromInt(1)
        case _ if name == "confirmed"   => Json.True
        case _                          => Json.fromString("conformance"))
    }

  private def runScenario(
      scenario: String,
      conn: McpConnection[IO],
      context: Option[Json]
  ): IO[Unit] =
    scenario match
      case "json-schema-ref-no-deref" | "request-metadata" =>
        conn.listAllTools.void

      case "json-schema-2020-12-preservation" =>
        conn.listAllTools.flatMap { tools =>
          tools.find(_.name == "json_schema_2020_12_tool") match
            case Some(focal) =>
              conn.callTool("json_schema_echo", Json.obj("schema" -> focal.inputSchema.asJson)).void
            case None => IO.raiseError(new RuntimeException("json_schema_2020_12_tool not listed"))
        }

      case "sep-2322-client-request-state" =>
        // The connection answers input-required results and retries on its own; running the
        // unrelated call alongside shows the retry state stays with its own request.
        conn.listAllTools *>
          (
            conn.callTool("test_mrtr_echo_state", Json.obj()),
            conn.callTool("test_mrtr_unrelated", Json.obj())
          ).parTupled *>
          conn.callTool("test_mrtr_no_state", Json.obj()) *>
          conn.callTool("test_mrtr_no_result_type", Json.obj()).void

      case "http-standard-headers" =>
        for
          tools     <- conn.listAllTools
          _         <- tools.traverse_(t => conn.callTool(t.name, Json.obj()).attempt)
          resources <- conn.listAllResources.attempt.map(_.getOrElse(Nil))
          _         <- resources.traverse_(r => conn.readResource(r.uri).attempt)
          prompts   <- conn.listAllPrompts.attempt.map(_.getOrElse(Nil))
          _         <- prompts.traverse_(p => conn.getPrompt(p.name, Json.obj()).attempt)
        yield ()

      case "http-custom-headers" =>
        val calls = context
          .flatMap(_.hcursor.get[List[Json]]("toolCalls").toOption)
          .getOrElse(Nil)
        conn.listAllTools *> calls.traverse_ { call =>
          val c = call.hcursor
          (c.get[String]("name"), c.get[Json]("arguments")).tupled.liftTo[IO].flatMap {
            (name, arguments) => conn.callTool(name, arguments).attempt.void
          }
        }

      case "http-invalid-tool-headers" =>
        // Tools with invalid x-mcp-header annotations are dropped from the list, so only the
        // valid ones get called.
        conn.listAllTools.flatMap(_.traverse_(t => conn.callTool(t.name, Json.obj()).attempt))

      case "elicitation-sep1034-client-defaults" | "elicitation-defaults" =>
        conn.callTool("test_client_elicitation_defaults", Json.obj()).void

      case "sse-retry" =>
        conn.callTool("test_reconnection", Json.obj()).void

      case _ =>
        // initialize, tools_call and anything unrecognised: list tools and call the first one.
        conn.listAllTools.flatMap(
          _.headOption.traverse_(t =>
            conn.callTool(t.name, Json.obj("a" -> Json.fromInt(2), "b" -> Json.fromInt(3)))
          )
        )
