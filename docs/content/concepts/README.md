# Concepts

These pages describe how mcp4s is put together and why. Read them to build a mental model, and
read the code for the details.

- [Architecture](architecture.md): the layers, the path a request takes on each side, and the
  decisions that shape the API.
- [Schema](schema.md): one description of a type, turned into JSON Schema, codecs and prompt
  arguments.
- [Transports](transports.md): how stdio, Streamable HTTP and WebSocket each carry the protocol,
  and how to choose between them.
- [Protocol versions](protocol-versions.md): the session-based revisions, the stateless
  2026-07-28 revision, and how one server and one client speak both.
- [Server-to-client traffic](server-to-client.md): sampling, elicitation, progress, logging,
  subscriptions and tasks, and how they reach the client on every transport.
