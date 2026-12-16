# Concepts

These pages describe how mcp4s is put together and why. Read them to form a mental model; read
the code for the details.

- [Architecture](architecture.md): the layers, the request path on each side, and the design
  decisions that shape the API.
- [Schema](schema.md): one description of a type, interpreted as JSON Schema, codecs and prompt
  arguments.
- [Transports](transports.md): what stdio, Streamable HTTP and WebSocket each map the protocol
  onto, and how to choose.
- [Protocol versions](protocol-versions.md): the session-based revisions and the stateless
  2026-07-28 one, and how one server and one client speak both.
- [Server-to-client traffic](server-to-client.md): sampling, elicitation, progress, logging,
  subscriptions and tasks, and how they reach the client on every transport.
