# Changelog

## 0.5.1 - 2026-12-31

Fixes for servers and clients in production and for working with other MCP implementations. The
client and server were tested against the official TypeScript and Python SDKs.

**Upgrading from 0.5.0.** Some fixes change the API or a default, so recompile, including
libraries built on 0.5.0, and check these:

- `ToolChoice.Specific`, the `result` of `ElicitationCompleteParams` and
  `RequestCorrelator.requestUntimed` are gone.
- Patterns that list every field of `ToolResult`, `ResourceContent`, `ResourceLinkContent` or
  `ResourceContentRef` need the new fields, and matches on `SamplingContent` a case for
  `SamplingContents`.
- Your own implementation of `McpConnection` needs `readResourceContents`.
- A sealed type with a case that has a field named `type` no longer derives a `Schema`.
- `callTool` returns wrong arguments as a result with `isError` instead of raising `-32602`.
- HTTP requests are limited to 4 MB, and WebSocket servers refuse web pages from other hosts.

### Added

- `McpConnection.readResourceContents` returns everything a resource holds, and
  `Resource.collection` serves a resource with several contents. `readResource` returns the first,
  as before, and used to drop the others silently.
- `ctx.progress` takes an optional message for the user.
- `ToolResult`, `ResourceContent`, `ResourceLinkContent` and `ResourceContentRef` have a `_meta`,
  and `ResourceContentRef` has a `blob` for embedded binary files.
- `SamplingContents` holds several blocks in one sampling message, and `content.blocks` lists the
  blocks of any message.
- `WebSocketConfig.allowedOrigins`: origins whose web pages may connect.
- `HttpConfig.allowedHosts`: host names the server answers to besides localhost.
- `shutdownTimeout` in `HttpConfig`, `WebSocketConfig` and `StdioConfig`: how long running requests
  may take to finish when a server stops.
- `HttpConfig.maxRequestSize`: how large an HTTP request may be.
- The HTTP client starts a new session when the server has lost the old one, for example in a
  restart. It restores its subscriptions and log level and repeats the refused request. Every later
  call used to fail.
- `StdioTransportConfig.shutdownTimeout`: how long a server may take to end by itself.
- `WebSocketConfig.keepAliveInterval`: how often clients are pinged.

### Changed

- `ToolChoice` is `Auto`, `Required` or `None`, as in the spec. `ToolChoice.Specific` never existed
  in MCP and is gone.
- `ElicitationCompleteParams` has only the `elicitationId`, which is all the spec sends.
- Progress is reported only to clients that ask for it with a `progressToken`. Session clients that
  did not ask were sent progress under the id of their request.
- **Tool arguments that do not fit the schema are answered with an `isError` result**, as the spec
  asks since 2025-11-25, so that the model can correct them. It used to be the protocol error
  `-32602`. On the client, `callTool` returns that result and typed calls raise
  `ToolExecutionError`.
- A sealed type with a case that has a field named `type` no longer derives a `Schema`. The
  discriminator overwrote the field, so its value was lost.
- A `Json` field is advertised without a type, because it accepts any value, not only objects.
- **HTTP requests of more than 4 MB are refused with `413`.** Raise `HttpConfig.maxRequestSize` if
  your tools take larger arguments.
- A server that has no session left answers `initialize` with `503` and the reason. It used to be an
  empty `500`.
- **WebSocket upgrades with a foreign `Origin` are refused with `403`** when the server is bound to
  localhost or `0.0.0.0` (the default). A browser app served from another host needs its origin in
  `WebSocketConfig.allowedOrigins`. Clients that are not browsers are not affected.
- With `HttpConfig.enableSessions = false`, what needs a session of the client's own is no longer
  offered: resource subscriptions, change notifications, the GET stream (`405`) and `tasks/list`.
  `logging/setLevel` is accepted but changes nothing.
- The client handles notifications beside its receive loop, still one at a time and in order. A
  request's result can now arrive before the handler of an earlier notification has finished.
- The ids of 2025-11-25 tasks are random UUIDs.
- A client request that times out is cancelled on the server, and a tool that gives up on a sampling
  or elicitation request cancels it on the client.
- The stdio client ends a server by closing its stdin, and terminates it only if it is still running
  after 2 seconds. It used to terminate it at once, before it could clean up.
- A change notification that a client has not read yet is not sent again when the same thing changes
  once more.
- A 2026-07-28 HTTP request that takes longer than `HttpConfig.keepAliveInterval` (30 seconds) is
  answered with an SSE stream instead of a JSON object.
- `http(url)` without a `Client` waits as long as `Timeouts` says, not as long as Ember's defaults.

### Removed

- `RequestCorrelator.requestUntimed`, which nothing used.

### Performance

- WebSocket replies are sent at once. TCP held each one back for over 40 ms, so calls per second
  over 8 local connections rise from about 170 to several thousand.

### Fixed

- **The client could not connect over HTTP to servers built on the Python SDK 1.x** with its default
  settings: it waited for 30 seconds and failed. Those servers refuse `server/discover` under an id
  of their own.
- **The client could not connect to older stdio servers that exit or stay silent when they get an
  unknown request.** It now starts the server again, or tries `initialize` after half of
  `Timeouts.init`.
- **A prompt could not ask for input in a 2025 session.** `ctx.inputs`, sampling, elicitation and
  progress worked there only in tools.
- **Waiting for the result of a 2025-11-25 task could hang after its TTL ran out**, now and then, on
  JS above all. A very large TTL could also make the wait fail.
- **`listPrompts` failed on servers that leave out a prompt's `arguments` or an argument's
  `required`**, which the spec allows.
- **`listTools` failed when one tool's schema used an unusual form**, such as
  `"type": ["string", "null"]`, an `enum` of numbers or `true` as a schema. All of them are now read
  and passed on unchanged.
- Binary files embedded in tool results and prompts lost their content.
- Sampling messages with several blocks were refused, and `toolChoice` was sent and read in a form
  no other implementation understands.
- The announcement that a URL elicitation is finished was ignored, and URL elicitations of other
  2026-07-28 servers were refused.
- Error responses without an `id` are read as errors.
- **A `Schema.bijection` that throws, such as `UUID.fromString`, turned a wrong argument into an
  internal error.** It is now refused like any other wrong argument.
- `null` for an argument with a default is taken as the default. Models often send it for what they
  leave out.
- Wrong numbers and booleans are refused with the value and the expected type, not just `Int`.
- Resource templates match what RFC 6570 expands them to: `{+path}` may contain slashes, and
  `{?q}`, `{&q}`, `{#x}`, `{/x}`, `{.x}` and `{;x}` may be absent.
- `listAllTools` and its siblings never ended when a server repeated a page cursor. They now fail.
- **WebSocket connections broke after 60 seconds without messages**, also while a tool was running.
  The server now pings its clients.
- **2026-07-28 tool calls over HTTP failed after 45 seconds**, or 60 without progress, with the
  default Ember client.
- **A single large HTTP request could end a server** by using up its memory.
- **A client call hung until its timeout, 5 minutes by default, when the server closed the HTTP
  response early**, and a 2026-07-28 subscription stayed silent for good. Both now fail at once. On
  session-based revisions, a response the server closed early on purpose is resumed after its last
  event.
- **A server on `0.0.0.0`, the default, answered `403` to every request for its own host name.** Set
  `HttpConfig.allowedHosts`; the error message now says so.
- **Stopping a server took 30 seconds while any client was connected.** Idle connections no longer
  hold it up.
- **A stdio server could keep running after its client was gone**, when a subscription was open, a
  tool was stuck or a tool was waiting for the client.
- On stdio, as many tools waiting for the client as `maxConcurrentRequests` kept its answers from
  being read.
- A client that stopped reading its change notifications held them up for every other client.
- One error in a server's stream of resource or list changes ended the notifications for good. The
  stream is now started again, after a pause of a second that grows to a minute.
- Servers combined with `|+|` hid the right server's resource subscriptions and list changes if the
  left one had resources, tools or prompts without them.
- A `tools/call` refused for its `requestState` left a task behind, which counted towards `maxTasks`
  until it expired.
- The client ignored a server's cancellation of a sampling or elicitation request. Its handler is
  now stopped.
- **Any web page could connect to a local WebSocket server**, because `Origin` was not checked.
- **A failing client handler no longer breaks the connection.** When a notification handler or
  progress callback failed, or an answer to the server could not be delivered, the client stopped
  receiving, and later requests ran into their timeout. Such errors are now printed to stderr.
- A slow sampling, elicitation or notification handler no longer holds up the client's other
  messages, and handlers can use the connection themselves.
- Client requests on a closed connection fail at once instead of after the timeout.
- With `HttpConfig.enableSessions = false`, a client could silence another client's log messages,
  receive messages meant for it on the GET stream, and list or guess its tasks.
- A cancellation that arrived just as a handler started was lost, and the handler ran on (a
  regression in 0.5.0). On stdio and WebSocket, some answered 2026-07-28 requests were also kept in
  memory until the connection closed.
- An HTTP session no longer expires while its client has a stream open.
- A 2026-07-28 HTTP request that is cancelled before its response starts stops its handler.
- A WebSocket request that never completes the upgrade no longer leaves a session running.

## 0.5.0 - 2026-12-30

Tasks on MCP 2026-07-28: the server and client implement the `io.modelcontextprotocol/tasks`
extension (SEP-2663), and every tasks scenario of the 2026-07-28 conformance suite passes.

### Added

- **Tasks extension, server.** A server with task-supporting tools advertises the extension
  under `capabilities.extensions` in `server/discover`. A `tools/call` that declares the
  extension in its `_meta` answers with a task (`resultType: "task"`) and runs the handler in
  the background. `tasks/get` reports the task with its result, error or pending input requests
  inline. `tasks/update` answers input requests, which handlers ask for with the usual
  `ctx.elicitation`, `ctx.sampling`, `ctx.listRoots` and `ctx.inputs`. `tasks/cancel` stops the
  handler. Without the extension, `Optional` tools run as ordinary calls and `Required` ones fail
  with `-32021`. `tasks/*` requests carry `Mcp-Name: <taskId>`. Task ids are 128 random bits;
  `StatelessConfig.taskTtl`, `taskPollInterval` and `maxTasks` bound the task table.
- `Tools.startTasksOnRequest` and `ToolContext.startTask`: a tool gathers input over multi
  round-trip requests first and becomes a task when it calls `startTask`.
  `Server.taskStart` exposes the choice.
- **Tasks extension, client.** `McpConnection.tasks`: `callTool` (returns
  `ToolCallOutcome.Completed` or `Created`), `get`, `update`, `cancel`, and `await`, which polls
  and answers input requests with the client's handlers. The extension is declared only on
  `tasks.callTool`, so other calls are unaffected.
- Core types: `TasksExtension`, `TaskInfo`, `DetailedTask`, `ToolCallOutcome`,
  `ResultType.Task`, `McpMethod.TasksUpdate`.

### Changed

- `ToolContext` has a new abstract method, `startTask`. Custom `ToolContext` implementations
  must add it (`F.unit` keeps the old behaviour).
- The 2026-07-28 conformance suite is pinned to its 0.2.0 release (was 0.2.0-alpha.12).
- With `HttpConfig.enableSessions = false`, `notifications/cancelled` is accepted but ignored:
  nothing says which client's request it means. Disconnecting still cancels a streamed request.
- Requests on 2025-11-25 sessions allocate less: about 30% less for `tools/call`, 38% for
  `tools/list` and 28% for `resources/read`, measured with the in-memory JMH benchmarks.

### Fixed

- **Clients could affect each other when HTTP sessions were disabled**
  (`HttpConfig.enableSessions = false`). Two clients using the same request id at once could
  receive each other's log and progress messages, or cancel each other's requests. The default,
  with sessions, was not affected.
- A handler that fails with an exception that has no message (such as `new RuntimeException()`)
  now gets an error reply naming the exception. Before, encoding the reply threw a
  `NullPointerException`. This affected 2025-11-25 server sessions and the client's handlers.
- `tasks/result` (2025-11-25) fails when the task's TTL runs out. It used to wait forever.
- Closing an HTTP session no longer blocks when its client has stopped reading, and stopping the
  server shuts its sessions down.
- Malformed params on 2025-11-25 sessions are answered with `-32602` (invalid params) instead of
  `-32603` (internal error).
- A JSON-RPC `id` of `{}` or `[]` is rejected. It used to be read as `null`.
- The links in the published metadata point at `oloveluck/mcp4s`.

## 0.4.0 - 2026-12-16

mcp4s now speaks **MCP 2026-07-28**, the stateless revision, as well as 2025-11-25. Both live on
the same server endpoint and in the same client. See the new
[Protocol versions](https://oloveluck.github.io/mcp4s/concepts/protocol-versions.html) page.

### Added

- **Stateless server (2026-07-28).** Requests that carry the request `_meta` (protocol version,
  client capabilities, client info) are answered without a session, on HTTP, stdio and
  WebSocket. `server/discover`, `subscriptions/listen` (filtered by list kind and resource URI,
  acknowledged first, tagged with the subscription id), `resultType` on every result,
  `serverInfo` in result `_meta`, and cache hints (`ttlMs`, `cacheScope`) on list and read
  results. Removed methods (`initialize`, `ping`, `logging/setLevel`, `resources/subscribe`,
  `resources/unsubscribe`) get `-32601`, and logs are sent only when a request asks for them.
  Configure with `HttpConfig.stateless` / `StdioConfig.stateless` / `WebSocketConfig.stateless`
  (`StatelessConfig`).
- **Multi round-trip requests (SEP-2322).** On a stateless request, `ctx.sampling`,
  `ctx.elicitation` and the new `ctx.listRoots` end the round with an `input_required` result,
  and the handler runs again with the client's answers. `ctx.inputs(Map(key -> InputRequest))`
  asks for several at once. The answers travel in a `requestState` token signed with HMAC-SHA-256
  and bound to the call; set `StatelessConfig.requestStateKey` so every instance behind a load
  balancer shares the key. Inputs the client did not declare a capability for fail with
  `-32021`, and malformed answers are asked for again. Prompts get a context too:
  `Prompt(...).handleWith`, `Prompts.getWithContext`, `Server.getPromptWithContext`.
- **Standard and custom HTTP headers (SEP-2243).** The server checks `Mcp-Method`, `Mcp-Name`,
  `MCP-Protocol-Version` against the body and `Mcp-Param-*` against tool arguments annotated
  with `x-mcp-header` (Base64 sentinel values included). Mismatches are `400` with `-32020`.
  `McpHeaders` holds the encoding and validation rules.
- **Stateless client.** `ProtocolPreference` on every client transport config: `Auto` (default)
  probes with `server/discover` and falls back to `initialize`; `Legacy` and `Stateless(version)`
  pin an era. Stateless connections send the request `_meta` on every request. They answer
  `input_required` rounds with the client's sampling, elicitation and roots handlers, and retry
  once with a mutual version on `-32022`. `McpConnection.listen(filter)` streams
  `subscriptions/listen` notifications; `isStateless` reports the era. Over HTTP the client sends
  `Mcp-Method`, `Mcp-Name` and `Mcp-Param-*`, and drops tools whose `x-mcp-header` annotations
  are invalid.
- `Server.listChanges` (`ListChange.Tools` / `Prompts` / `Resources`) feeds list-changed
  notifications to sessions and listen streams alike.
- New protocol types: `RequestMeta`, `ResultType`, `InputRequest`, `InputRequiredResult`,
  `DiscoverResult`, `SubscriptionFilter`, `CacheHints`, `CacheScope`, `McpMeta`, and the error
  codes `HeaderMismatch` (-32020), `MissingRequiredClientCapability` (-32021) and
  `UnsupportedProtocolVersion` (-32022). Capabilities gain `extensions`.
- **Conformance for 2026-07-28.** `sbt conformanceNext` runs the pre-release suite
  (0.2.0-alpha.12, pinned in `conformance-next/`) against the example server and the new
  `ConformanceClient`, in CI too. Every server and client scenario passes except the tasks
  extension and the OAuth client flows, listed in `conformance-next/baseline.yml`.

### Changed

- **The client discovers the protocol era by default.** Against a server that offers 2026-07-28,
  connections are now stateless. Tasks, `subscribeResource` and the session's notification
  stream need a session: set `protocol = ProtocolPreference.Legacy` to keep the 0.3 behaviour.
- `McpVersion.Current` is replaced by `McpVersion.Latest` (`2026-07-28`) and
  `McpVersion.LatestLegacy` (`2025-11-25`, the version `initialize` negotiates);
  `McpVersion.Modern` / `Legacy` / `isModern` / `isLegacy` classify versions.
- **An unknown tool is `-32602`** (invalid params), as both revisions specify, instead of
  `-32601`. A missing resource now carries `data.uri`.
- `JsonSchema` and `JsonSchemaProperty` keep keywords mcp4s does not model (`allOf`, `if`/`then`/`else`,
  `$anchor`, `x-mcp-header`, ...) in `extra`, so schemas round-trip unchanged (SEP-2106). A
  missing `type` no longer fails decoding.
- `ToolContext` gains `listRoots`, `inputs` and `clientCapabilities`; `ToolContext.apply` takes
  the roots request and the client capabilities. `McpChannel` gains `toolsListed`.

### Fixed

- An HTTP reply that completed at the same moment as its first notification could be sent as
  bare JSON, dropping the notification; it now follows the notifications on the stream.
- The HTTP client sends `Last-Event-ID` when it reopens a stream.

## 0.3.1 - 2026-12-16

> Although numbered as a patch, this release removes and reshapes some public API (see **Changed**
> and the removals listed there). Treat the upgrade from 0.3.0 as source-incompatible.

### Fixed

- **Flaky CI: HTTP progress notifications.** The Streamable HTTP server shared one outbound queue across every in-flight request on a session and juggled "foreign" progress events between SSE pollers with re-offers and 1 ms sleeps; under concurrency a notification could surface on the wrong stream and be dropped, failing `[http] progress notifications are delivered to the callback` on `main`. Every request answered with an SSE stream now owns its own queue: the messages a tool emits while handling a request (progress, logging, sampling, elicitation) go to that request's stream and nowhere else, as the spec requires. No polling, no re-offers.
- Server-initiated requests made from a request that has no SSE stream (JSON-mode POST without a GET stream) now fail immediately instead of waiting out the 5-minute request timeout.
- **Composed servers kept their tools' context.** `Server#combine` / `|+|` did not forward `callToolWithContext`, so a tool behind a composed server lost sampling, elicitation, progress and logging; `ComposedServer` now delegates with the context, left first.
- `SamplingRequester.supportsSampling` / `ElicitationRequester.supportsElicitation` now reflect the client's advertised capabilities instead of always returning `true`.
- `initialize` performs version negotiation: a supported requested version (`2025-11-25`, `2025-06-18`, `2025-03-26`, `2024-11-05`) is echoed back; anything else gets the latest. The client disconnects (`McpError.ProtocolVersionMismatch`) if the server picks a version it cannot speak.

### Added

- **Streamable HTTP, complete** (spec 2025-11-25): standalone `GET` SSE stream per session for unsolicited server messages (`409` for a second one, `406` without `Accept: text/event-stream`); `DELETE` terminates a session; `404` for unknown/expired session ids, `400` for a missing id or an unsupported `MCP-Protocol-Version`, `202 Accepted` (no body) for notifications and client responses, `403` for a foreign `Origin` as well as `Host` on localhost bindings (`HttpConfig.allowedOrigins`); SSE priming events with ids and periodic keep-alive comments (`HttpConfig.keepAliveInterval`); invalid JSON/JSON-RPC bodies are `400`. The stateless mode (`enableSessions = false`) is now the same code path with a single shared session that accepts `initialize` repeatedly.
- **Client:** sends the negotiated `MCP-Protocol-Version` on every request, opens the standalone `GET` stream after initialization (`HttpTransportConfig.listen`, reconnecting when it drops), tolerates priming events and comments, forgets the session on `404`, and `DELETE`s the session when the connection is released.
- **Tasks (SEP-1686, experimental in 2025-11-25).** `ToolEndpoint.withTaskSupport(TaskSupport.Optional | Required)` marks a tool task-capable and the server derives the `tasks` capability. The dispatcher runs task-augmented `tools/call`s in the background and implements `tasks/get`, `tasks/result`, `tasks/cancel`, `tasks/list` with TTL-based retention (`Dispatcher.Config.tasks`); `required` tools refuse plain calls and `forbidden` tools refuse task calls with `-32601`. Client: `callToolTask`, `getTask`, `taskResult`, `cancelTask`, `listTasks`, `supportsToolTasks`. New protocol types `Task`, `TaskStatus`, `TaskMetadata`, `CreateTaskResult`, `ListTasksResult`.
- **Resource subscriptions delivered.** `resources/subscribe` / `unsubscribe` are tracked per session and `Server.resourceChanges` (the merged change stream of subscribable resources) is forwarded as `notifications/resources/updated` to subscribed clients over HTTP (GET stream), WebSocket and stdio. Client: `conn.subscribeResource` / `unsubscribeResource`.
- **Server notification handler on the client.** `McpClientBuilder.withNotifications(Notifications[F] { ... })` receives a typed `ServerNotification` (`ResourceUpdated`, `ResourcesListChanged`, `ToolsListChanged`, `PromptsListChanged`, `Log`, `TaskStatusChanged`, `Other`); `McpClient.onNotification` is the underlying hook.
- **Logging level.** `logging/setLevel` is honoured: `ctx.log` messages below the session's level are not sent. Client: `conn.setLogLevel`.
- **Completions.** `completion/complete` is implemented: prompts built from a typed input complete enum (and boolean) arguments automatically (`Prompts.complete`, `Server.complete`, `PromptCodec.candidates`); client: `conn.complete`. New types `CompleteParams`, `CompletionRef`, `CompletionArgument`, `Completion`, `CompleteResult`.
- **Stdio is bidirectional.** The stdio server runs on the same session engine as HTTP and WebSocket: tools get a full `ToolContext` (progress, logging, sampling, elicitation) and client responses are correlated back. `StdioTransport.runWith(server, input, output)` runs the protocol over arbitrary byte streams (sockets, in-memory pipes in tests); `StdioConfig` sets the request timeout and concurrency.
- `instructions` at initialize: `McpServer.withInstructions(...)` / `Server.from(..., instructions = ...)`; `conn.instructions` and `conn.protocolVersion` on the client. `ToolEndpoint.withTitle`.
- `McpVersion.Supported`, `McpVersion.negotiate`, `Tool.taskSupport`, `ServerTasksCapability.toolCalls`.
- **JSON Schema 2020-12 keywords (SEP-1613).** `JsonSchema` gains `$defs`, `JsonSchemaProperty` gains `$ref` (`JsonSchema.ref("name")`), and `additionalProperties` is now raw `Json` on both so `additionalProperties: false` can be expressed; helpers `.closed`, `.withDialect` (`JsonSchema.Dialect2020_12`) and `.withDefs(...)`. The conformance server's `json_schema_2020_12_tool` now passes the upstream keyword-preservation scenario.

### Changed

- `Dispatcher` is now explicitly the per-session protocol state machine: it exposes `protocolVersion`, `clientCapabilities`, `logLevel`, `subscriptions` and `close`, and takes a `Dispatcher.Config` (re-initialization policy for stateless HTTP, task settings). `Dispatcher.withContext`'s factory is effectful (`(RequestId, Option[RequestId]) => F[ToolContext[F]]`) and `Dispatcher` requires `Temporal` rather than `Concurrent`.
- `McpChannel` gains `negotiated(protocolVersion)`, called by the connection runner after the handshake.
- `McpConnection.progressHandlers` is no longer part of the public trait (the runner owns the registry); `McpConnection.apply` takes the `InitializeResult`.
- **Simpler connection API.** `McpConnection` takes plain `String` names and URIs: the `ToolName`, `ResourceUri`, `PromptName` and `Cursor` opaque types and the overloads that used them are gone, as are `callToolIfSupported` / `readResourceIfSupported` / `getPromptIfSupported` (branch on `conn.supportsTools` and friends instead).
- `HttpConfig` no longer carries a phantom type parameter: write `HttpConfig(port = …)` instead of `HttpConfig[IO](port = …)`.
- **Documentation rewritten** around the architecture: concept pages (architecture, schema, transports, server-to-client traffic), task guides (server, client, security, testing) and a short reference, instead of per-feature API listings.
- **`shutdown` is gone.** `McpConnection.shutdown`, `McpMethod.Shutdown` and the dispatcher's `shutdown` handler implemented a method that is not part of MCP (it came from LSP). Releasing the connection `Resource` is how a client ends a session: the HTTP transport `DELETE`s it, the others close their connection.
- `HttpSession` no longer exposes `outQueue` / `activeProgressTokens` / `queueSize`; it owns per-request streams and the standalone stream (`hasStandaloneStream`).
- **Removed redundant API surfaces** (pre-1.0 cleanup): `McpResult`, `PromptResult` and the `String#asResource` / `asToolResult` extensions (use `ToolResult.text`, `ResourceContent.text` and the `mcp4s.server.dsl` builders `ok`/`messages`/`user`/`assistant`); `McpLifecycle`, `Server#asResource` and `ServerLifecycle` (a `Resource[F, Tools[F]]` lifts with `.map(Server.fromTools(info, _))`; `McpLifecycleTool` stays); and `ResourceSubscriptionManager`, superseded by the per-session subscription delivery built into every transport.
- `JsonSchema.additionalProperties` / `JsonSchemaProperty.additionalProperties` are `Option[Json]` instead of `Option[JsonSchemaProperty]` (JSON Schema allows a boolean there too); derived `Map[String, V]` schemas render the same JSON as before.

### Build

- **Dependency updates** — Scala 3.8.4 → 3.9.0, cats-effect 3.7.0 → 3.7.1, fs2 3.13.0 → 3.14.0, circe 0.14.15 → 0.14.16, otel4s 1.0.1 → 1.1.0, munit-scalacheck 1.3.0 → 1.3.1, weaver 0.10.1 → 0.13.0; sbt-typelevel 0.8.6 → 0.8.7, sbt-jmh 0.4.7 → 0.4.8. All three platforms (JVM/JS/Native) compile and the full test + MCP conformance suites pass.
- **http4s held at 0.23.34.** 0.23.35 regressed ember's parallel request throughput (concurrent calls serialize — the parallel-vs-sequential perf test flips), so http4s is pinned to 0.23.34 in both `build.sbt` and `.scala-steward.conf` until a fixed 0.23.x ships. (circe and http4s also remain on their pre-1.0/0.15 stable lines, whose milestone successors have no Scala Native build.)
- **CI now builds and tests on JDK 25** (temurin 25, up from 17) across the main matrix and the conformance / validate-steward / deploy-site jobs. `tlJdkRelease` stays at **17**, so the published artifacts remain runnable on **JVM 17+** — only the build toolchain moved.
- **CI / conformance** — MCP conformance suite bumped to v0.1.16 (server passes all 40 scenarios); generated-workflow actions `setup-node` → v7 and `coursier/setup-action` → v3. Dropped the `github-actions` ecosystem from Dependabot: the workflows are sbt-typelevel–generated and verified by `githubWorkflowCheck`, so Dependabot's YAML edits could never merge — action versions are managed via `build.sbt` and the sbt-typelevel plugin instead.

## 0.3.0 - 2026-07-21

### Changed (breaking) — smithy4s-style redesign

- **Unified `Schema` typeclass** (`mcp4s.schema.Schema`, exported by `mcp4s.server.dsl`) — a single `derives Schema` replaces `derives ToolInput`, `derives PromptInput`, and `derives ToolOutput, Encoder.AsObject`. The JSON Schema, circe encoder/decoder, and prompt-argument metadata are all interpreters over the same value, so they can never disagree. Supports nested case classes (full nested schemas), Scala 3 enums (string enums), sealed traits with payloads (`oneOf` + `"type"` discriminator), `Map[String, V]` (`additionalProperties`), `Option` and constructor defaults (not required; defaults rendered in the schema and applied on decode), `@description` on classes and fields, and recursive types via `Schema.defer`.
- **Endpoint DSL** — `import mcp4s.server.dsl.*` replaces `import mcp4s.server.mcp.*`. The 16-overload `Tool` object is gone: build an endpoint fluently (`Tool("name").withDescription(...).input[Args].output[Out].withAnnotations(...)`), then attach exactly one of four handlers: `.handle[F]`, `.handleWith[F]` (with `ToolContext`), `.stream[F]`, `.streamWith[F]`. `Tool.from[Args]` / `Prompt.from[Args]` derive name (snake_case, `Args`/`Input`/`Params`/`Request` stripped) and description from the input type. Prompts gain `.messages`, `.static`, and `.input[Args].handle`. Result/message builders (`ok`/`error`/`content`/`messages`/`user`/`assistant`/…) and the `Resource` constructors are unchanged.
- **Typed tool output** — `.output[B]` advertises `outputSchema` and encodes handler results as `structuredContent`; primitive outputs wrap as `{"result": ...}` on the wire.
- **Server assembly** — `McpServer[F](info).withTools(...).withResources(...).withPrompts(...)` then bind a transport: `.stdio.run`, `.http(config).resource` (or `.routes` for embedding in an existing http4s app), `.webSocket(config).resource`. The same verbs work on any `Server[F]` with no import. `import mcp4s.server.syntax.*` and `serveHttp` / `serveWebSocket` / `runStdio` are **removed**. `Server.from` remains as the low-level constructor.
- **Derived capabilities** — server capabilities now reflect what is actually registered: a tools-only server advertises only tools (plus logging/completions), and `resources.subscribe` is `true` only when a subscribable resource is registered. Client capabilities likewise derive from which handlers are present.
- **Client assembly** — `McpClientBuilder[F](info).withRoots(...).withSampling(...).withElicitation(...)` then `.stdio(config)` / `.http(config, httpClient)`; the JVM adds `.webSocket(...)` and an auto-Ember `.http(uri)` via `import mcp4s.client.syntax.*`. `connectStdio` / `connectHttp` / `connectWebSocket` are **removed**. `McpClient.from` remains.
- **Transport config unification** — configs take the **full URI including path** (`.../mcp`, `.../ws`); the separate baseUrl/endpoint and url/path fields are gone. All three client configs carry `timeouts: Timeouts(request = 5.minutes, init = 30.seconds)` (`mcp4s.transport.Timeouts`), so stdio now has request/init timeouts too. HTTP and WebSocket carry `auth: Option[McpAuth[F]]` — `McpAuth` (`Bearer` / `TokenProvider`) replaces `HttpAuth` and now also authenticates the WebSocket upgrade request.
- **`SessionId` opaque type** — `SessionManager.get`/`remove` and `HttpSession.id` use `mcp4s.server.transport.SessionId` (an opaque wrapper over the `Mcp-Session-Id` header value) instead of raw `String`; construct with `SessionId(...)`, unwrap with `.value`.
- **`Server#withInfo` now preserves context-aware tool dispatch** — it previously routed `callToolWithContext` through the plain `callTool`, so a wrapped server silently lost sampling/elicitation context on tool calls.

### Added

- **Service algebra + typed client** — define endpoints once in an `object MyService extends McpService(name, version)` and share them: on the server, `ServiceRoutes(MyService)(handlers*)` verifies at construction time that handlers cover the declared endpoints exactly (missing/duplicate/undeclared handlers throw `IllegalArgumentException`); on the client, `import mcp4s.client.TypedClient.*` gives `conn.call(MyService.add)(AddArgs(1, 2)): F[AddResult]` — typed both ways, with `isError` results raised as `McpError.ToolExecutionError` — and `conn.getPrompt(endpoint)(input)` for prompts.
- Prompt inputs now support `Int` / `Long` / `Double` / `Boolean` and Scala 3 enum fields (parsed from their string form), plus defaults — not just `String` / `Option[String]`.
- **`mcp4s-testkit`** — a new cross-platform (JVM/JS/Native), published module with reusable test fixtures (`TestServers` configurable/chaotic/counting servers, `DeterministicClients`) for testing MCP servers and clients. Extracted from the examples' internal fixtures so downstream users can depend on it too.
- **`benchmarks`** module (JVM-only, not published) — JMH microbenchmarks for the in-memory request hot path (`DispatcherBench`: dispatch, decode, encode), tool lookup vs N tools (`ToolLookupBench`), and the resource-template regex hotspot (`ResourceTemplateBench`); plus an end-to-end throughput/latency driver (`ThroughputDriver`, a thin CLI over the testkit's `McpBenchmark`). A committed `benchmarks/results/baseline.json` and a documented **allocations-per-op** (`gc.alloc.rate.norm`) comparison workflow make this a reliable cross-version regression measure. See `benchmarks/README.md`.
- **Compliance + performance harness in `mcp4s-testkit`** (JVM, built on [weaver](https://github.com/typelevel/weaver-test)) — point it at any `Server[IO]` to get a profile:
  - `McpComplianceSuite` — a capability-parameterized suite (via `ComplianceProfile` + `ToolProbe`/`ResourceProbe`/`PromptProbe`) that checks protocol correctness over live HTTP **and** WebSocket, skipping checks for capabilities a server doesn't declare
  - `McpBenchmark.run` (returns a `PerfReport`) and `McpPerformanceSuite` — a concurrent load run that reports throughput/latency (HdrHistogram) and asserts `PerfProfile` SLOs (failure rate / throughput / p99); a one-liner against any `Server[IO]`
  - The weaver code is **JVM-only** (`testkit/.jvm`); the cross-platform fixtures are unchanged. `weaver-cats` becomes a JVM compile-scope dependency of the published `mcp4s-testkit`. See the Testing guide in the docs (`docs/content/testing/README.md`).

### Fixed

- **Bidirectional flows now work over Streamable HTTP, not just WebSocket** — server-initiated sampling/elicitation requests ride the SSE response stream and the client answers them on every network transport (a single shared `ConnectionRunner` drives stdio, HTTP, and WebSocket). Stdio remains plain request/response.
- **WebSocket client no longer stalls under sustained load.** Reimplemented the JVM WebSocket client transport on http4s `JdkWSClient` (high-level `WSConnectionHighLevel`) instead of sttp's `HttpClientFs2Backend`. A 4,000-call / concurrency-8 run that previously hung indefinitely now completes with 0 failures at ~4,100 calls/sec (p50 1.5 ms, p99 7.6 ms) — faster than HTTP. The `sttp-client4` dependency is dropped; WebSocket remains JVM-only.

### Performance

- **List responses are no longer re-encoded on every call.** The dispatcher caches the encoded `tools/list` / `resources/list` / `resources/templates/list` / `prompts/list` JSON, keyed by the source list (re-encoded only when it changes, e.g. on `list_changed`). Measured **−80%** allocations on `tools/list` (28.9 KB → 5.7 KB per call).
- **URI-template resource matching compiles its regex once** per template instead of on every `resources/read` — **−28%** allocations on a templated read (10.8 KB → 7.8 KB). Guarded by `benchmarks/results/baseline.json`.

## 0.2.0 - 2026-06-20

### Build
- Migrated from Mill to **sbt + sbt-typelevel**; now cross-built for **JVM, Scala.js (Node), and Scala Native**
- Upgraded to Scala **3.8.4** and the latest cats-effect 3.7 / fs2 3.13 / otel4s 1.0 / http4s 0.23.34 stack

### Changed (breaking)
- Removed `Server.builder` and `McpClient.builder`; the composable DSL (`Server.from` / `McpClient.from` + `import mcp4s.{server,client}.mcp.*`) is now canonical
- Removed the `<+>` operator in favor of `|+|` (cats `Semigroup`)
- `McpError` is now an `enum`; no-argument cases (`NotInitialized`, etc.) are singletons (drop the `()`)
- `runStdio` / `serveHttp` now default `Tracer` to noop (removed the `*NoTrace` variants); `serveHttp` takes an `HttpConfig`

### Improved
- Stricter lint (`-Wnonunit-statement`, `-Wshadow:all`, `-Wimplausible-patterns`) and full scalafmt + license-header enforcement
- Extracted a shared `RequestCorrelator` for request/response correlation across all duplex transports
- The stdio client uses a bounded queue with resource-managed reader fibers; reduced Codecs boilerplate

## 0.1.8 - 2026-05-10

### Improved
- Centralized JSON-RPC error code constants (`JsonRpcErrorCode.RequestCancelled`, `JsonRpcErrorCode.ServerError`)
- Fixed O(n²) list accumulation in `drainQueue` and client `paginate`
- Extracted shared HTTP header builder in `HttpClientTransport`
- Deduplicated initialization request construction across all client transports
- Pre-compiled URI template regexes in `BuiltServer` (avoids per-call recompilation)
- Extracted shared session infrastructure (`SessionSupport`) between HTTP and WebSocket transports
- Simplified `ServerBuilder` composition with `combineOpt` helper
- Deduplicated response parsing in HTTP client transport
- Lazy allocation in `BuiltServer.listTools`/`listResources`/`listPrompts`

### Fixed
- Removed non-existent API documentation (Tasks, `readResourceStreaming`)
- Fixed WebSocket config documentation to show correct type-safe types
- Clarified `Tracer` is optional (use `Tracer.noop` to disable)

## 0.1.7 - 2026-04-11

### Fixed
- `ToolOutput` schema derivation: optional fields now emit correct JSON Schema instead of wrapping in an extra `Option` layer
- `Dispatcher` initialization: server capabilities are now sent in `initialize` response before any tool/resource requests
- `PromptInput` error messages: validation failures now include the prompt name and argument details
- Landing page "Get Started" button rendering (was unstyled text link)

### Added
- WebSocket client: configurable connect/request timeouts and bounded message queues
- WebSocket server: graceful disconnect cleanup on client departure
- `ResourceSubscription`: bounded update queue to prevent unbounded memory growth
- `SessionManager`: configurable maximum session limit
- Client pagination support for `listTools`, `listResources`, and `listPrompts`

## 0.1.6 - 2026-04-05

### Added
- Fluent builder methods on `ResilienceConfig` (`withRetry`, `withTimeout`, `withoutTimeout`)
- WebSocket transport resilience integration tests
- Resilient client example (`ResilientClient`)
- Docs site badge in README

### Fixed
- Stale docstrings in `RetryPolicy` referencing removed `connection.withRetry()` API

## 0.1.5 - 2026-04-05

### Removed
- Agent module
- Auth module (use standard http4s middleware for authentication)
- Server middleware (use standard error handling patterns)
- CircuitBreaker and ResilientConnection (resilience simplified to RetryPolicy + timeout at transport connect time)

### Changed
- Resilience applied at transport connect time via `ResilienceConfig` instead of post-connection wrapping
- Cross-build for Scala 3.3.4 and 3.6.4
- Publish to Maven Central
- Simplified type names (dropped `Mcp` prefix from most types)
- Unified `StreamingTools` into `Tools`
- Unified `McpSubscribableResource` into `McpResources`

## 0.1.4

### Added
- Production auth with JWKS validation and token expiration
- Client-side progress notification routing
- Stdio transport (contributed by @pityka)

### Changed
- MCP protocol version 2025-03-26 → 2025-11-25
- Improved auth API design

### Fixed
- Progress notification via `_meta.progressToken`
- SSE event formatting

## 0.1.3

### Added
- Server middleware (logging, timing, error handling)
- Streaming tools and `McpStreamingConnection`
- Resource subscriptions
- Server testing utilities
- RetryPolicy, ResilienceConfig (transport-level retry + timeout)
- MCP conformance testing in CI
- Dependabot and Scala Steward configuration

### Removed
- PostgreSQL module

### Fixed
- HttpSession shutdown handling
- SessionManager pruning

## 0.1.2 - 2025-01-29

### Added
- Unified DSL for MCP server construction (`mcp.Tool`, `mcp.Resource`, `mcp.Prompt`)
- `McpServer.from()` for compositional server building
- Monoid-based combining of tools, resources, and prompts with `|+|`

### Changed
- Client handler types renamed for consistency with server API:
  - `McpSampling[F]` → `McpSamplings[F]`
  - `McpElicitation[F]` → `McpElicitations[F]`

### Fixed
- HTTP client now requests JSON only instead of SSE for non-streaming endpoints

## 0.1.1

### Added
- Conformance testing infrastructure
- Property-based tests for protocol types
- HTTP session management for stateful transport

## 0.1.0 - Initial Release

- MCP protocol implementation for Scala 3
- Server and client modules
- HTTP and stdio transports
- PostgreSQL server module
