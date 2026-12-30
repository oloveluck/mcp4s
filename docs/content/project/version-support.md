# Version support

The Scala and JVM versions, dependencies and MCP revisions this release of mcp4s supports.

## Scala and platforms

- **Scala 3.9.0.** mcp4s is Scala 3 only; there is no Scala 2 build.
- Cross-built for the **JVM**, **Scala.js** (on Node) and **Scala Native**.

## JVM

- **Java 17 or later.** The build targets JDK 17 through `tlJdkRelease`.
- Tested with Eclipse Temurin.

## Dependencies

| Dependency | Version | Purpose |
|---|---|---|
| cats-effect | 3.7.1 | Effect system |
| http4s | 0.23.34 | HTTP client and server |
| fs2 | 3.14.0 | Streaming |
| circe | 0.14.16 | JSON encoding and decoding |
| otel4s | 1.1.0 | OpenTelemetry tracing |

## MCP revisions

mcp4s implements **MCP 2026-07-28** (the stateless revision) and **2025-11-25**, and negotiates
down to 2024-11-05 with older peers (`McpVersion.Supported`). A server answers both kinds of
revision on the same endpoint. A client discovers which one a server speaks, and falls back to an
`initialize` session. See [Protocol versions](../concepts/protocol-versions.md).

| Revision | Server | Client |
|---|---|---|
| 2026-07-28 | Yes, with the tasks extension | Yes, with the tasks extension but without OAuth flows |
| 2025-11-25 | Yes | Yes |
| 2025-06-18, 2025-03-26, 2024-11-05 | Negotiated at `initialize` | Accepted from the server |

CI checks conformance against the official suites: the stable 0.1.16 release
(`sbt conformance`), and the 0.2.0 release that covers 2026-07-28 (`sbt conformanceNext`, for both
server and client).

## Build tool

mcp4s builds with **sbt** and [sbt-typelevel](https://typelevel.org/sbt-typelevel/). See
[Contributing](contributing.md) for setup.
