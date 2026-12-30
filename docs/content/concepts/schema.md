# Schema

Every argument a model passes to a tool crosses three boundaries: the JSON Schema that tells the
model what to send, the decoder that validates what arrives, and, for prompts, the argument list
in `prompts/list`. Most libraries describe these separately and let them drift apart. mcp4s
describes the type once, as a `Schema[A]`, and derives the rest.

```
Schema[A] ─┬─→ JSON Schema        what tools/list advertises
           ├─→ Encoder / Decoder  what moves on the wire
           └─→ prompt arguments   names, descriptions, required flags
```

`Schema[A]` is a small data type with one case per shape: struct, enumeration, union, collection,
map, optional and primitive. Each output above is an interpreter over that value, so the
advertised schema can never disagree with the decoder that enforces it. The idea comes from
smithy4s.

## Deriving a schema

```scala
import mcp4s.server.dsl.*

enum TempUnit derives Schema:
  case Celsius, Fahrenheit

case class Coordinates(lat: Double, lon: Double) // nested types derive automatically

@description("Get a weather forecast")
case class ForecastArgs(
  @description("City to look up") city: String,
  where: Option[Coordinates],
  days: Int = 3,
  unit: TempUnit = TempUnit.Celsius
) derives Schema
```

`derives Schema` handles:

- case classes;
- Scala 3 enums, as string enums;
- sealed hierarchies with payloads, as `oneOf` with a `type` discriminator, so that no case can
  have a field named `type`;
- `Option`, constructor defaults, the standard collections and `Map[String, V]`.

Nested types do not need their own `derives` clause. The `@description` annotation is read at
compile time. On the class, it becomes the tool or prompt description; on a field, it documents
that property. Write them: they are what the model reads.

A field is optional when its type is an `Option` or it has a default. A default is also shown in
the schema and applied when the field is missing or `null`, because models often send `null` for
what they leave out.

For recursive types, break the cycle with `Schema.defer`. For wrapper types, map an existing
schema with `Schema.bijection`, for example `Schema.bijection[String, UUID](UUID.fromString, _.toString)`.
When the conversion throws, the argument is refused with the exception's message. A `Json` field
accepts any value. A field whose type has neither a `Schema` nor a `Mirror` is a
compile error, not a surprise at runtime.

## Where it is used

- **Tool input:** `Tool.from[ForecastArgs]` or `Tool("forecast").input[ForecastArgs]`. The
  schema is advertised as `inputSchema`, and the handler receives a decoded `ForecastArgs`. A
  malformed call never reaches your code: it gets an `isError` result that names the argument and
  the problem, so that the model can correct it.
- **Tool output:** `.output[B]` advertises `outputSchema` and encodes the handler's `B` as
  `structuredContent`. Primitive outputs are wrapped as `{"result": …}`, because the spec
  requires an object. The typed client decodes the value back.
- **Prompt input:** prompt arguments arrive as strings, so the same schema parses each field
  from its string form, including numbers, booleans and enums. Enum fields also drive argument
  completion: `completion/complete` suggests their values.

The older `ToolInput`, `ToolOutput` and `PromptInput` type classes still exist as thin views over
`Schema`, for compatibility. New code should not need them.

## Names

`Tool.from[A]` and `Prompt.from[A]` derive the endpoint name from the class name. The suffixes
`Args`, `Input`, `Params` and `Request` are dropped, and the rest becomes snake_case:
`SmartCalcArgs` becomes `smart_calc`. Use `Tool("name").input[A]` when you want a different name.
