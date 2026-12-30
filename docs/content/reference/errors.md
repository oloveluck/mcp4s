# Errors

There are three kinds of failure, and they deliberately travel through different channels.

**Tool errors are results.** A tool that cannot do what was asked returns `error("…")`, a result
with `isError` set. The model can read it and react, for example by retrying with better
arguments or asking the user. The spec asks for input validation failures to be reported this
way rather than as protocol errors, so that the model can correct itself.

**Protocol errors are `McpError` values.** Examples are an unknown tool, prompt arguments that
failed schema decoding, a method the server does not support, and a request that was cancelled or timed
out. On the server, they become JSON-RPC error responses with the standard codes. On the client,
they are raised.

| Code | Meaning | Typical `McpError` |
|---|---|---|
| -32700 | Parse error | Malformed JSON |
| -32600 | Invalid request | `NotInitialized`, `ProtocolVersionMismatch`, `SamplingNotSupported` |
| -32601 | Method not found | `MethodNotFound`, task support violations |
| -32602 | Invalid params | `InvalidPromptArguments`, `ToolNotFound`, `ResourceNotFound`, `PromptNotFound`, unknown task |
| -32603 | Internal error | `InternalError`, uncaught exceptions from handlers |
| -32800 | Request cancelled | `RequestCancelled` |

**Transport errors** are whatever the transport raised: a refused connection, a closed socket,
or an HTTP status without a JSON-RPC body. They are not `McpError`s.

On the client, this leads to a simple pattern:

```scala
import io.circe.Json
import mcp4s.protocol.McpError

conn.callTool("tool", Json.obj()).attempt.flatMap:
  case Right(r) if r.isError.contains(true) => IO.println(s"tool: ${r.textContent}")
  case Right(r)                             => IO.println(s"ok: ${r.textContent}")
  case Left(e: McpError)                    => IO.println(s"protocol: ${e.message}")
  case Left(e)                              => IO.println(s"other: ${e.getMessage}")
```

Typed calls (`conn.call(endpoint)(input)`) merge the first two cases: a result with `isError`
set is raised as `McpError.ToolExecutionError`, so a typed call either returns the decoded value
or fails.

Timeouts are set per transport with `Timeouts(request, init)`. For retries, add http4s
middleware to the client you supply, or acquire the connection `Resource` again.
