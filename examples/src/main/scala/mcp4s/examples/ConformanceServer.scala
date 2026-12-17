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

import cats.effect.{IO, IOApp, Ref}
import fs2.concurrent.Topic
import io.circe.Json
import cats.syntax.all.*
import mcp4s.protocol.*
import mcp4s.protocol.Codecs.given
import mcp4s.schema.Schema
import mcp4s.server.*
import mcp4s.server.transport.*
import org.typelevel.otel4s.trace.Tracer

import scala.concurrent.duration.*

/** MCP Conformance Test Server
  *
  * Implements all tools, resources, and prompts required by the official MCP Conformance Test
  * Framework.
  *
  * Run with: sbt "examples/runMain mcp4s.examples.ConformanceServer"
  *
  * Then run conformance tests: sbt conformance (or `sbt "conformance --url http://host:port/mcp"`
  * against a server started elsewhere)
  */
object ConformanceServer extends IOApp.Simple:

  import mcp4s.server.dsl.*

  val TestImageBase64: String =
    "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8DwHwAFBQIAX8jx0gAAAABJRU5ErkJggg=="

  val TestAudioBase64: String =
    "UklGRiYAAABXQVZFZm10IBAAAAABAAEAQB8AAAB9AAACABAAZGF0YQIAAAA="

  case class SamplingArgs(prompt: String) derives Schema

  case class ElicitationArgs(message: String) derives Schema

  case class PromptWithArgsInput(
      @description("First test argument") arg1: String,
      @description("Second test argument") arg2: String
  ) derives Schema

  case class EmbeddedResourcePromptInput(
      @description("URI of the resource to embed") resourceUri: String
  ) derives Schema

  val simpleTools: Tools[IO] =
    Tool("test_simple_text").withDescription("Tests simple text content response").handle[IO] { _ =>
      IO.pure(ok("This is a simple text response for testing."))
    } |+|
      Tool("test_image_content")
        .withDescription("Tests image content response")
        .handleWith[IO] { (_, _) =>
          content(imageContent(TestImageBase64, "image/png")).pure[IO]
        } |+|
      Tool("test_audio_content")
        .withDescription("Tests audio content response")
        .handleWith[IO] { (_, _) =>
          content(audioContent(TestAudioBase64, "audio/wav")).pure[IO]
        } |+|
      Tool("test_embedded_resource")
        .withDescription("Tests embedded resource content response")
        .handleWith[IO] { (_, _) =>
          ToolResult(
            List(
              ResourceContentRef(
                uri = "test://embedded-resource",
                mimeType = Some("text/plain"),
                text = Some("This is an embedded resource content.")
              )
            )
          ).pure[IO]
        } |+|
      Tool("test_multiple_content_types")
        .withDescription("Tests response with multiple content types")
        .handleWith[IO] { (_, _) =>
          ToolResult(
            List(
              textContent("Multiple content types test:"),
              imageContent(TestImageBase64, "image/png"),
              ResourceContentRef(
                uri = "test://mixed-content-resource",
                mimeType = Some("application/json"),
                text = Some("""{"test":"data","value":123}""")
              )
            )
          ).pure[IO]
        } |+|
      Tool("test_error_handling")
        .withDescription("Tests error response handling")
        .handleWith[IO] { (_, _) =>
          error("This tool intentionally returns an error for testing").pure[IO]
        } |+|
      Tool("test_reconnection")
        .withDescription("Tests SSE stream disconnection and client reconnection")
        .handle[IO] { _ =>
          IO.pure(
            ok(
              "Reconnection test completed successfully. If you received this, the client properly reconnected after stream closure."
            )
          )
        }

  val contextTools: Tools[IO] =
    Tool("test_tool_with_logging")
      .withDescription("Tests tool that emits log messages during execution")
      .handleWith[IO] { (_, ctx) =>
        for
          _ <- ctx.log(LogLevel.Info, "Starting tool execution")
          _ <- ctx.log(LogLevel.Debug, "Processing...")
          _ <- ctx.log(LogLevel.Info, "Completed")
        yield ok("Tool with logging executed successfully")
      } |+|
      Tool("test_tool_with_progress")
        .withDescription("Tests tool that reports progress notifications")
        .handleWith[IO] { (_, ctx) =>
          for
            _ <- ctx.progress(0, Some(100))
            _ <- IO.sleep(scala.concurrent.duration.Duration(50, "ms"))
            _ <- ctx.progress(50, Some(100))
            _ <- IO.sleep(scala.concurrent.duration.Duration(50, "ms"))
            _ <- ctx.progress(100, Some(100))
          yield ok(ctx.requestId.toString)
        } |+|
      Tool("test_sampling")
        .withDescription("Tests server-initiated sampling")
        .input[SamplingArgs]
        .handleWith[IO] { (args, ctx) =>
          if !ctx.sampling.supportsSampling then ok("Sampling not supported by client").pure[IO]
          else
            ctx.sampling
              .createMessage(
                CreateMessageParams(
                  messages = List(SamplingMessage(Role.User, SamplingTextContent(args.prompt))),
                  maxTokens = 100
                )
              )
              .map: result =>
                val responseText = result.content match
                  case SamplingTextContent(text) => text
                  case _                         => "Unexpected response type"
                ok(s"LLM response: $responseText")
              .handleError { err =>
                ok(s"Sampling error: ${err.getMessage}")
              }
        } |+|
      Tool("test_elicitation")
        .withDescription("Tests server-initiated elicitation")
        .input[ElicitationArgs]
        .handleWith[IO] { (args, ctx) =>
          ctx.elicitation
            .elicit(
              ElicitFormParams(
                message = args.message,
                requestedSchema =
                  JsonSchema.obj("confirmation" -> JsonSchema.boolean("Confirm action"))
              )
            )
            .map: result =>
              result.action match
                case ElicitAction.Accept =>
                  ok(s"User accepted: ${result.content.getOrElse(Map.empty)}")
                case ElicitAction.Decline => ok("User declined")
                case ElicitAction.Cancel  => ok("User cancelled")
            .handleError { err =>
              ok(s"Elicitation error: ${err.getMessage}")
            }
        } |+|
      Tool("test_elicitation_sep1034_defaults")
        .withDescription("Tests elicitation with default values per SEP-1034")
        .handleWith[IO] { (_, ctx) =>
          ctx.elicitation
            .elicit(
              ElicitFormParams(
                message = "Please confirm your details",
                requestedSchema = JsonSchema.obj(
                  Map(
                    "name"   -> JsonSchema.stringWithDefault("Your name", "John Doe"),
                    "age"    -> JsonSchema.integerWithDefault("Your age", 30),
                    "score"  -> JsonSchema.numberWithDefault("Your score", 95.5),
                    "status" -> JsonSchema.stringEnumWithDefault(
                      List("active", "inactive", "pending"),
                      "active",
                      Some("Your status")
                    ),
                    "verified" -> JsonSchema.booleanWithDefault("Verified user", true)
                  )
                )
              )
            )
            .map(result =>
              ok(
                s"Elicitation completed: action=${result.action}, content=${result.content.getOrElse(Map.empty)}"
              )
            )
            .handleError(err => ok(s"Elicitation error: ${err.getMessage}"))
        } |+|
      Tool("test_elicitation_sep1330_enums")
        .withDescription("Tests elicitation with enum schema per SEP-1330")
        .handleWith[IO] { (_, ctx) =>
          ctx.elicitation
            .elicit(
              ElicitFormParams(
                message = "Select your preferences",
                requestedSchema = JsonSchema.obj(
                  Map(
                    "untitledSingle" -> JsonSchema.stringEnum(
                      List("option1", "option2", "option3"),
                      Some("Untitled single-select")
                    ),
                    "titledSingle" -> JsonSchema.titledEnum(
                      List(
                        "value1" -> "First Option",
                        "value2" -> "Second Option",
                        "value3" -> "Third Option"
                      ),
                      Some("Titled single-select")
                    ),
                    "legacyEnum" -> JsonSchema.legacyTitledEnum(
                      List("opt1", "opt2", "opt3"),
                      List("Option One", "Option Two", "Option Three"),
                      Some("Legacy titled enum")
                    ),
                    "untitledMulti" -> JsonSchema.array(
                      JsonSchema.stringEnum(List("option1", "option2", "option3")),
                      Some("Untitled multi-select")
                    ),
                    "titledMulti" -> JsonSchema.titledMultiSelect(
                      List(
                        "value1" -> "First Choice",
                        "value2" -> "Second Choice",
                        "value3" -> "Third Choice"
                      ),
                      Some("Titled multi-select")
                    )
                  )
                )
              )
            )
            .map(result =>
              ok(
                s"Elicitation completed: action=${result.action}, content=${result.content.getOrElse(Map.empty)}"
              )
            )
            .handleError(err => ok(s"Elicitation error: ${err.getMessage}"))
        }

  val allTools: Tools[IO] = simpleTools |+| contextTools

  val staticResources: Resources[IO] =
    Resource.text[IO]("test://static-text", "Static Text Resource") {
      "This is the content of the static text resource."
    } |+|
      Resource.text[IO]("test://watched-resource", "Watched Resource") {
        "Watched resource content"
      }

  val binaryResource: Resources[IO] =
    Resource[IO]("test://static-binary", "Static Binary Resource") {
      IO.pure(ResourceContent.blob("test://static-binary", TestImageBase64, Some("image/png")))
    }

  val templateResource: Resources[IO] =
    Resource.template[IO](
      "test://template/{id}/data",
      "Resource Template",
      "A resource template with parameter substitution"
    ) { uri =>
      val parts = uri.split("/")
      val id    = if parts.length >= 4 then parts(3) else "unknown"
      IO.pure(text(uri, s"""{"id":"$id","templateTest":true,"data":"Data for ID: $id"}"""))
    }

  val allResources: Resources[IO] = staticResources |+| binaryResource |+| templateResource

  val simplePrompts: Prompts[IO] =
    Prompt("test_simple_prompt")
      .withDescription("A simple prompt without arguments")
      .static[IO](
        messages("Simple test prompt")(
          user("This is a simple prompt for testing.")
        )
      ) |+|
      Prompt("test_prompt_with_image")
        .withDescription("A prompt that includes image content")
        .static[IO](
          messages("Prompt with image")(
            user(imageContent(TestImageBase64, "image/png")),
            user("Please analyze the image above.")
          )
        )

  val argPrompts: Prompts[IO] =
    Prompt("test_prompt_with_arguments")
      .withDescription("A prompt with required arguments")
      .input[PromptWithArgsInput]
      .handle[IO] { args =>
        messages("Prompt with arguments")(
          user(s"Prompt with arguments: arg1='${args.arg1}', arg2='${args.arg2}'")
        ).pure[IO]
      } |+|
      Prompt("test_prompt_with_embedded_resource")
        .withDescription("A prompt that includes an embedded resource")
        .input[EmbeddedResourcePromptInput]
        .handle[IO] { args =>
          GetPromptResult(
            description = Some("Prompt with embedded resource"),
            messages = List(
              PromptMessage(
                Role.User,
                ResourceContentRef(
                  uri = args.resourceUri,
                  mimeType = Some("text/plain"),
                  text = Some("Embedded resource content for testing.")
                )
              ),
              PromptMessage(Role.User, textContent("Please process the embedded resource above."))
            )
          ).pure[IO]
        }

  val allPrompts: Prompts[IO] = simplePrompts |+| argPrompts

  val JsonSchema2020Fixture: String =
    """{
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "object",
      "$defs": {
        "address": {
          "$anchor": "addressDef",
          "type": "object",
          "properties": { "street": { "type": "string" }, "city": { "type": "string" } }
        }
      },
      "properties": {
        "name": { "type": "string" },
        "address": { "$ref": "#/$defs/address" },
        "contactMethod": { "type": "string", "enum": ["phone", "email"] },
        "phone": { "type": "string" },
        "email": { "type": "string" }
      },
      "allOf": [{ "anyOf": [{ "required": ["phone"] }, { "required": ["email"] }] }],
      "if": { "properties": { "contactMethod": { "const": "phone" } }, "required": ["contactMethod"] },
      "then": { "required": ["phone"] },
      "else": { "required": ["email"] },
      "additionalProperties": false
    }"""

  val jsonSchemaTool: Tools[IO] =
    Tools.single[IO](
      mcp4s.protocol.Tool(
        "json_schema_2020_12_tool",
        Some("Tool with JSON Schema 2020-12 features for conformance testing"),
        // SEP-1613 / SEP-2106: the dialect, `$defs` with an `$anchor`, a `$ref`, composition
        // (allOf/anyOf), conditionals (if/then/else) and a closed object must all reach the
        // client untouched; decoding through the codec checks that unknown keywords survive.
        io.circe.parser
          .decode[JsonSchema](JsonSchema2020Fixture)
          .fold(err => throw new IllegalStateException(err.getMessage), identity)
      )
    ) { json =>
      ok(s"JSON Schema 2020-12 tool called with: ${json.noSpaces}").pure[IO]
    }

  // === 2026-07-28 fixtures ===

  private def form(message: String, fields: (String, JsonSchemaProperty)*): InputRequest =
    InputRequest.Elicit(
      ElicitFormParams(message, JsonSchema.obj(fields*).required(fields.map(_._1)*))
    )

  private def sample(text: String, maxTokens: Int): InputRequest =
    InputRequest.Sample(
      CreateMessageParams(List(SamplingMessage(Role.User, SamplingTextContent(text))), maxTokens)
    )

  private def field(answer: Json, name: String): String =
    answer.hcursor.downField("content").get[String](name).getOrElse("unknown")

  private def sampledText(answer: Json): String =
    answer.hcursor.downField("content").get[String]("text").getOrElse("")

  private def rootUris(answer: Json): String =
    answer.hcursor
      .downField("roots")
      .as[List[Json]]
      .getOrElse(Nil)
      .flatMap(_.hcursor.get[String]("uri").toOption)
      .mkString(", ")

  private val nameRequest = form("What is your name?", "name" -> JsonSchema.string("Your name"))

  /** Tools exercising multi round-trip requests (SEP-2322). On 2026-07-28 each `ctx.inputs` call
    * that lacks an answer ends the round with an `InputRequiredResult`; on a legacy session the
    * same calls become sequential server-to-client requests.
    */
  val inputRequiredTools: Tools[IO] =
    Tool("test_input_required_result_elicitation")
      .withDescription("Asks for the user's name through an input-required result")
      .handleWith[IO] { (_, ctx) =>
        ctx.inputs(Map("user_name" -> nameRequest)).map { in =>
          ok(s"Hello, ${field(in("user_name"), "name")}!")
        }
      } |+|
      Tool("test_input_required_result_sampling")
        .withDescription("Asks the client's model a question through an input-required result")
        .handleWith[IO] { (_, ctx) =>
          ctx.inputs(Map("capital_question" -> sample("What is the capital of France?", 100))).map {
            in => ok(s"Sampling response: ${sampledText(in("capital_question"))}")
          }
        } |+|
      Tool("test_input_required_result_list_roots")
        .withDescription("Asks for the client's roots through an input-required result")
        .handleWith[IO] { (_, ctx) =>
          ctx.inputs(Map("client_roots" -> InputRequest.ListRoots)).map { in =>
            ok(s"Client roots: ${rootUris(in("client_roots"))}")
          }
        } |+|
      Tool("test_input_required_result_request_state")
        .withDescription("Round-trips signed requestState")
        .handleWith[IO] { (_, ctx) =>
          ctx
            .inputs(Map("confirm" -> form("Please confirm", "ok" -> JsonSchema.boolean("Confirm"))))
            .as(ok("state-ok: request state validated"))
        } |+|
      Tool("test_input_required_result_multiple_inputs")
        .withDescription("Asks for elicitation, sampling and roots in one round")
        .handleWith[IO] { (_, ctx) =>
          ctx
            .inputs(
              Map(
                "user_name"    -> nameRequest,
                "greeting"     -> sample("Generate a greeting", 50),
                "client_roots" -> InputRequest.ListRoots
              )
            )
            .map { in =>
              ok(
                s"name=${field(in("user_name"), "name")}, greeting=${sampledText(in("greeting"))}, " +
                  s"roots=${rootUris(in("client_roots"))}"
              )
            }
        } |+|
      Tool("test_input_required_result_multi_round")
        .withDescription("Asks two questions in two rounds")
        .handleWith[IO] { (_, ctx) =>
          for
            step1 <- ctx.inputs(
              Map(
                "step1" -> form("Step 1: What is your name?", "name" -> JsonSchema.string("Name"))
              )
            )
            step2 <- ctx.inputs(
              Map(
                "step2" -> form(
                  "Step 2: What is your favorite color?",
                  "color" -> JsonSchema.string("Color")
                )
              )
            )
          yield ok(s"${field(step1("step1"), "name")} likes ${field(step2("step2"), "color")}")
        } |+|
      Tool("test_input_required_result_tampered_state")
        .withDescription("Rejects a requestState that fails its integrity check")
        .handleWith[IO] { (_, ctx) =>
          ctx.inputs(Map("user_name" -> nameRequest)).as(ok("state accepted"))
        } |+|
      Tool("test_input_required_result_capabilities")
        .withDescription("Only asks for inputs the client declared it can provide")
        .handleWith[IO] { (_, ctx) =>
          val caps   = ctx.clientCapabilities
          val wanted = Map(
            "user_name"        -> nameRequest,
            "capital_question" -> sample("What is the capital of France?", 100),
            "client_roots"     -> InputRequest.ListRoots
          ).filter((_, request) => request.supportedBy(caps))
          if wanted.isEmpty then ok("client declared no input capabilities").pure[IO]
          else ctx.inputs(wanted).map(in => ok(s"received ${in.keys.toList.sorted.mkString(", ")}"))
        }

  val statelessTools: Tools[IO] =
    Tool("test_missing_capability")
      .withDescription("Requires the client's sampling capability")
      .handleWith[IO] { (_, ctx) =>
        ctx.inputs(Map("answer" -> sample("Say hello", 20))).map { in =>
          ok(s"Sampled: ${sampledText(in("answer"))}")
        }
      } |+|
      Tool("test_streaming_elicitation")
        .withDescription("Reports progress, then asks the user a question")
        .handleWith[IO] { (_, ctx) =>
          ctx.progress(0, Some(1)) *>
            ctx.inputs(Map("user_name" -> nameRequest)).map { in =>
              ok(s"Hello, ${field(in("user_name"), "name")}!")
            }
        } |+|
      Tool("test_logging_tool")
        .withDescription("Logs at every level; delivered only when the request asks for logs")
        .handleWith[IO] { (_, ctx) =>
          ctx.log(LogLevel.Info, "info from test_logging_tool") *>
            ctx
              .log(LogLevel.Error, "error from test_logging_tool")
              .as(ok("logging tool finished"))
        } |+|
      Tools.single[IO](
        mcp4s.protocol.Tool(
          "test_custom_header",
          Some("Mirrors its region argument into the Mcp-Param-Region header (SEP-2243)"),
          JsonSchema
            .obj(
              "region" -> JsonSchema
                .string("Deployment region")
                .copy(extra = Map(McpHeaders.Annotation -> Json.fromString("Region"))),
              "query" -> JsonSchema.string("Free-text query")
            )
            .required("region")
        )
      ) { json =>
        ok(s"region=${json.hcursor.get[String]("region").getOrElse("")}").pure[IO]
      }

  val inputRequiredPrompts: Prompts[IO] =
    Prompt("test_input_required_result_prompt")
      .withDescription("A prompt that asks the user for context first")
      .handleWith[IO] { (_, ctx) =>
        ctx
          .inputs(
            Map(
              "user_context" -> form(
                "What context should the prompt use?",
                "context" -> JsonSchema.string("Context")
              )
            )
          )
          .map { in =>
            messages("Prompt with elicited context")(
              user(s"Use this context: ${field(in("user_context"), "context")}")
            )
          }
      }

  // === Tasks extension fixtures (SEP-2663) ===

  private def taskTool(name: String, description: String, support: TaskSupport)(
      fields: (String, JsonSchemaProperty)*
  )(handler: (Json, ToolContext[IO]) => IO[ToolResult]): Tools[IO] =
    Tools.singleWithContext[IO](
      mcp4s.protocol.Tool(
        name,
        Some(description),
        JsonSchema.obj(fields*),
        execution = Some(ToolExecution(Some(support)))
      )
    )(handler)

  private val confirmRequest =
    form("Please confirm", "confirm" -> JsonSchema.boolean("Confirm"))

  /** Tools the tasks scenarios call. With the tasks extension each task-supporting call answers
    * with a task at once and runs in the background; `test_tool_with_task` first asks for the
    * user's name over multi round-trip requests, then becomes a task.
    */
  val taskTools: Tools[IO] =
    Tools.singleWithContext[IO](
      mcp4s.protocol.Tool(
        "greet",
        Some("Greets synchronously; never runs as a task"),
        JsonSchema.obj("name" -> JsonSchema.string("Name to greet"))
      )
    )((args, _) =>
      ok(s"Hello, ${args.hcursor.get[String]("name").getOrElse("World")}!").pure[IO]
    ) |+|
      taskTool("slow_compute", "Sleeps for `seconds`, then reports `label`", TaskSupport.Optional)(
        "seconds" -> JsonSchema.number("Seconds to work"),
        "label"   -> JsonSchema.string("Label to report")
      ) { (args, _) =>
        val seconds = args.hcursor.get[Double]("seconds").getOrElse(0.0)
        val label   = args.hcursor.get[String]("label").getOrElse("")
        IO.sleep((seconds * 1000).toLong.millis).as(ok(s"Computed $label after ${seconds}s"))
      } |+|
      taskTool("failing_job", "Ends with a tool error", TaskSupport.Required)() { (_, _) =>
        IO.sleep(1.second).as(ToolResult.error("failing_job failed as designed"))
      } |+|
      taskTool("protocol_error_job", "Ends with a protocol error", TaskSupport.Optional)() {
        (_, _) =>
          IO.sleep(200.millis) *>
            IO.raiseError(McpError.InternalError("protocol_error_job failed as designed"))
      } |+|
      taskTool("confirm_delete", "Asks for confirmation before deleting", TaskSupport.Optional)(
        "filename" -> JsonSchema.string("File to delete")
      ) { (args, ctx) =>
        val file = args.hcursor.get[String]("filename").getOrElse("")
        ctx.inputs(Map("confirm" -> confirmRequest)).map { in =>
          val confirmed =
            in("confirm").hcursor.downField("content").get[Boolean]("confirm").getOrElse(false)
          ok(if confirmed then s"Deleted $file" else s"Kept $file")
        }
      } |+|
      taskTool("multi_input", "Asks two questions at once", TaskSupport.Optional)() { (_, ctx) =>
        ctx
          .inputs(Map("first" -> confirmRequest, "second" -> confirmRequest))
          .map(in => ok(s"Received ${in.keys.toList.sorted.mkString(", ")}"))
      } |+|
      Tools.startTasksOnRequest(
        taskTool(
          "test_tool_with_task",
          "Asks for a name, then continues as a task",
          TaskSupport.Required
        )() { (_, ctx) =>
          for
            in <- ctx.inputs(Map("user_name" -> nameRequest))
            _  <- ctx.startTask
            _  <- IO.sleep(200.millis)
          yield ok(s"Hello, ${field(in("user_name"), "name")}!")
        }
      )

  /** Wraps the declarative server with tool and prompt lists that grow when the trigger tools run,
    * so the list-changed notifications describe real changes.
    */
  final class DynamicServer(base: Server[IO], extra: Ref[IO, Int], changes: Topic[IO, ListChange])
      extends Server[IO]:
    def info: ServerInfo                 = base.info
    def capabilities: ServerCapabilities =
      base.capabilities.copy(
        tools = Some(ToolsCapability(listChanged = Some(true))),
        prompts = Some(PromptsCapability(listChanged = Some(true)))
      )
    override def instructions: Option[String] = base.instructions

    private val triggers = Set("test_trigger_tool_change", "test_trigger_prompt_change")

    private def dynamicTool(n: Int) =
      mcp4s.protocol.Tool(
        s"test_dynamic_tool_$n",
        Some("Added by test_trigger_tool_change"),
        JsonSchema.empty
      )

    private def dynamicPrompt(n: Int) =
      mcp4s.protocol.Prompt(s"test_dynamic_prompt_$n", Some("Added by test_trigger_prompt_change"))

    def listTools: IO[List[mcp4s.protocol.Tool]] =
      (base.listTools, extra.get).mapN { (tools, n) =>
        tools ++ triggers.toList.sorted.map(t =>
          mcp4s.protocol.Tool(t, Some("Mutates a list and announces the change"), JsonSchema.empty)
        ) ++ (1 to n).map(dynamicTool)
      }

    private def trigger(name: String): Option[IO[ToolResult]] =
      val change = name match
        case "test_trigger_tool_change"   => Some(ListChange.Tools)
        case "test_trigger_prompt_change" => Some(ListChange.Prompts)
        case _                            => None
      change.map(c => extra.update(_ + 1) *> changes.publish1(c).as(ok(s"$name: list changed")))

    def callTool(name: String, arguments: Json): IO[ToolResult] =
      trigger(name).getOrElse {
        if name.startsWith("test_dynamic_tool_") then ok(name).pure[IO]
        else base.callTool(name, arguments)
      }

    override def taskStart(tool: String): TaskStart = base.taskStart(tool)

    override def callToolWithContext(name: String, arguments: Json, context: ToolContext[IO]) =
      trigger(name).getOrElse {
        if name.startsWith("test_dynamic_tool_") then ok(name).pure[IO]
        else base.callToolWithContext(name, arguments, context)
      }

    def listResources             = base.listResources
    def listResourceTemplates     = base.listResourceTemplates
    def readResource(uri: String) = base.readResource(uri)
    override def resourceChanges  = base.resourceChanges
    override def listChanges      = changes.subscribe(64)
    override def complete(params: CompleteParams)(using cats.Applicative[IO]) =
      base.complete(params)

    def listPrompts: IO[List[mcp4s.protocol.Prompt]] =
      (base.listPrompts, extra.get).mapN((prompts, n) => prompts ++ (1 to n).map(dynamicPrompt))

    def getPrompt(name: String, arguments: Map[String, String]): IO[GetPromptResult] =
      if name.startsWith("test_dynamic_prompt_") then messages(name)(user(name)).pure[IO]
      else base.getPrompt(name, arguments)

    override def getPromptWithContext(
        name: String,
        arguments: Map[String, String],
        context: ToolContext[IO]
    ): IO[GetPromptResult] =
      if name.startsWith("test_dynamic_prompt_") then getPrompt(name, arguments)
      else base.getPromptWithContext(name, arguments, context)

  val baseServer: Server[IO] =
    Server.from[IO](
      ServerInfo("mcp-conformance-test-server", "1.0.0"),
      allTools |+| jsonSchemaTool |+| inputRequiredTools |+| statelessTools |+| taskTools,
      allResources,
      allPrompts |+| inputRequiredPrompts
    )

  val makeServer: IO[Server[IO]] =
    (Ref.of[IO, Int](0), Topic[IO, ListChange]).mapN(DynamicServer(baseServer, _, _))

  def run: IO[Unit] =
    given Tracer[IO] = Tracer.noop[IO]
    val httpConfig   = HttpConfig()
    makeServer.flatMap { server =>
      IO.println("Starting MCP Conformance Test Server on http://localhost:3000") *>
        IO.println("  - MCP endpoint: http://localhost:3000/mcp") *>
        IO.println("  - Health check: http://localhost:3000/health") *>
        HttpTransport.serve[IO](server, httpConfig).useForever
    }
