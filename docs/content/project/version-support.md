# Version Support

Scala versions, JVM requirements, and dependency versions for mcp4s.

## Scala and Platforms

- **Scala 3.9.0** (Scala 3 only — no Scala 2 support)
- Cross-built for **JVM**, **Scala.js** (Node), and **Scala Native**

## JVM Requirements

- **Java 17+** (the build targets JDK 17 via `tlJdkRelease`)
- Tested with Eclipse Temurin

## Dependencies

| Dependency | Version | Purpose |
|-----------|---------|---------|
| cats-effect | 3.7.1 | Async effect system |
| http4s | 0.23.34 | HTTP client and server |
| fs2 | 3.14.0 | Streaming |
| circe | 0.14.16 | JSON encoding/decoding |
| otel4s | 1.1.0 | OpenTelemetry observability |

## MCP Protocol Version

mcp4s implements **MCP 2026-07-28** (the stateless revision) and **2025-11-25**, and negotiates down to 2024-11-05 with older peers (`McpVersion.Supported`). Servers answer both eras on the same endpoint; clients discover which one a server speaks and fall back to an `initialize` session. See [Protocol versions](../concepts/protocol-versions.md).

| Revision | Server | Client |
|---|---|---|
| 2026-07-28 | yes, with the tasks extension | yes, with the tasks extension (OAuth flows not implemented) |
| 2025-11-25 | yes | yes |
| 2025-06-18, 2025-03-26, 2024-11-05 | negotiated at `initialize` | accepted from the server |

Conformance is checked in CI against the official suite: the stable 0.1.16 release (`sbt conformance`) and the 0.2.0 release that covers 2026-07-28 (`sbt conformanceNext`, server and client).

## Build Tool

mcp4s builds with **sbt** and [sbt-typelevel](https://typelevel.org/sbt-typelevel/). See [Contributing](contributing.md) for setup.
