# Running in production

The defaults suit a small server. Check these points before you put one in front of real users.

## Set the limits

```scala
import scala.concurrent.duration.*
import mcp4s.server.transport.{HttpConfig, SessionConfig}

val production = HttpConfig(
  allowedHosts = Set("mcp.example.com"),
  maxRequestSize = 1024 * 1024, // bytes
  shutdownTimeout = 20.seconds,
  sessionConfig = SessionConfig(maxSessions = 5000, timeout = 10.minutes)
)
```

| Setting | Default | What it limits |
|---|---|---|
| `allowedHosts` | localhost only | The host names the server answers to. Others get `403`. |
| `maxRequestSize` | 4 MB | The size of one HTTP request. Larger ones get `413`. |
| `sessionConfig.maxSessions` | 1,000 | Clients on session-based revisions. More get `503`. |
| `sessionConfig.timeout` | 30 minutes | How long an idle session is kept. |
| `stateless.maxTasks` | 10,000 | Tasks on 2026-07-28, finished ones included until they expire. |
| `shutdownTimeout` | 30 seconds | How long running requests may take when the server stops. |

mcp4s does not limit how many requests run at once over HTTP. If your tools are expensive, limit them
with http4s middleware or a `Semaphore` in the handler. [Security](security.md) shows how to add
middleware and authentication.

## Allow for slow tools

Proxies close connections that carry nothing, often after 60 seconds. mcp4s therefore sends a sign of
life every 30 seconds (`keepAliveInterval` in `HttpConfig` and `WebSocketConfig`), so a tool may run
for minutes. If your proxy is less patient, choose a shorter interval. If it buffers responses, turn
that off for the MCP path. For work that takes much longer, use
[tasks](../concepts/server-to-client.md#tasks).

## Plan for restarts

- **Give the server time to stop.** Make the grace period of your platform longer than
  `shutdownTimeout`, or running calls are cut off.
- **Sessions and tasks live in memory.** A restart loses both. The mcp4s client starts a new session
  by itself; tasks are gone.
- **Behind a load balancer,** a session must keep reaching the same instance. Requests on 2026-07-28
  have no session and can go to any instance, except for calls about a task.
- **Health checks** can use `GET /health`.

## Turn off fiber tracing

Cats Effect records where each fiber came from, to make stack traces more useful. In our HTTP load
test, turning that off gave 7% and 25% more calls per second in two runs:

```bash
java -Dcats.effect.tracing.mode=none -jar server.jar
```

Leave it on while you are looking for a bug. Beyond that, most of the time of a small call goes to
HTTP itself, so look at your own handlers first.
