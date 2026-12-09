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

package mcp4s.client

import mcp4s.protocol.McpVersion

/** Which protocol era a client speaks.
  *
  * MCP 2026-07-28 is stateless: there is no `initialize` handshake, and every request carries the
  * protocol version, client capabilities and client info in its `_meta`. Older revisions open a
  * session with `initialize`. A client can discover which one a server speaks.
  */
enum ProtocolPreference:

  /** Probe with `server/discover`; use 2026-07-28 when the server offers it, and fall back to an
    * `initialize` session otherwise. The default.
    */
  case Auto

  /** Always open an `initialize` session (2025-11-25 and earlier). */
  case Legacy

  /** Speak only the stateless protocol, starting at `version`; fail if the server does not. */
  case Stateless(version: String = McpVersion.Latest)

object ProtocolPreference:
  val default: ProtocolPreference = Auto
