# Contributing

How to set up a development environment and contribute to mcp4s.

## Development setup

### Prerequisites

- **Java 17 or later** (Temurin recommended).
- **sbt**.
- **Node.js 18 or later**, for the Scala.js target.
- **A C toolchain and the Scala Native libraries** (for example `clang` and `libgc`), to build
  the Native target locally.

### Clone and build

```bash
git clone https://github.com/oloveluck/mcp4s.git
cd mcp4s
git submodule update --init # fetch the conformance suite
sbt compile                 # JVM, JS and Native
```

### Run the tests

```bash
sbt test          # all platforms
sbt rootJVM/test  # one platform: rootJVM, rootJS or rootNative
```

### Build the docs site

```bash
sbt docs/run
```

The site is written to `docs/target/site/`. Open `index.html` in a browser.

### Keep the doc snippets compiling

Every Scala code block in `docs/content` is extracted at build time and compiled against the real
API, so CI fails if the documentation drifts. The extraction is a source generator for the
`examples` module, in `project/DocSnippets.scala`. After editing the docs, check them with:

```bash
sbt examples/Test/compile
```

Snippets on the same page share one scope, so later blocks can use earlier definitions. To change
that, put a marker on the line above a code block:

- `<!-- doc-snippet: skip -->` for a listing that should not be compiled;
- `<!-- doc-snippet: reset -->` to start a fresh scope, when a page redefines an earlier name.

The docs are written for people. They explain the architecture and the design decisions, and
leave exact signatures to the Scaladoc. Keep code lines under about 85 characters, so that they
fit the site's content column without scrolling.

## Code style

mcp4s uses strict compiler settings:

- **`-Werror`**: warnings are errors. sbt-typelevel enforces this in CI.
- **`-Wunused:all`**: unused imports, parameters and local values are reported.

Make sure your code compiles cleanly before you open a pull request.

### Formatting

The project uses scalafmt. Format your code before committing:

```bash
sbt scalafmtAll scalafmtSbt
```

## Cross-compilation

mcp4s targets one Scala 3 version on three platforms:

| Platform | Notes |
|---|---|
| JVM | The reference platform. The `examples`, `benchmarks` and `docs` modules are JVM-only. |
| Scala.js (Node) | Full server and client support, through http4s Ember. |
| Scala Native | Server and client. The WebSocket *client* transport is JVM-only, because it uses `JdkWSClient`. |

Your code must compile on **all three** platforms. Platform-specific code lives in
`<module>/{jvm,js,native}/src`, and shared code in `<module>/shared/src`.

See [Version support](version-support.md) for dependency versions.

## Project structure

```
mcp4s/
├── core/          Protocol types, Schema, endpoints, codecs (JVM, JS, Native)
├── server/        Server DSL, runtime and transports (JVM, JS, Native)
├── client/        Client connection and transports (JVM, JS, Native)
├── testkit/       Test fixtures, compliance and performance suites (JVM, JS, Native)
├── benchmarks/    JMH microbenchmarks (JVM only, not published)
├── examples/      Example servers and clients (JVM only)
├── conformance/   MCP conformance suite (git submodule)
├── docs/          Documentation site, pages in docs/content (JVM only)
└── build.sbt      Build definition (sbt and sbt-typelevel)
```

## Pull requests

1. **Fork** the repository and create a branch from `main`.
2. **Write tests** for new behaviour.
3. **Run the tests** with `sbt test`, and make sure they pass.
4. **Check that the code compiles cleanly** on all three platforms.
5. **Keep commits focused**: one logical change per commit.
6. **Describe the change** in the pull request: what it does and why.

### Checklist

- The code compiles without warnings (CI enforces `-Werror`).
- The tests pass.
- New behaviour has tests.
- There are no unused imports or variables.

## Reporting issues

- Report bugs in [GitHub Issues](https://github.com/oloveluck/mcp4s/issues).
- Include the Scala version, the JVM version and a minimal example that reproduces the problem.
- Check the existing issues first, to avoid duplicates.
