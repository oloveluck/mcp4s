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

package mcp4s.server.transport

import com.comcast.ip4s.Host
import org.http4s.{Request, Uri}
import org.typelevel.ci.CIString

/** Keeps web pages away from a server on the same machine. A page may send requests to localhost,
  * directly or by rebinding its own DNS name, but the browser names the page in `Origin` and the
  * rebound name in `Host`.
  */
private[transport] object LocalBinding:

  private val LocalNames = Set("localhost", "127.0.0.1", "[::1]", "::1")

  /** Whether `host` is reachable as localhost; `0.0.0.0` is. */
  private def isLocal(host: Host): Boolean =
    val name = host.toString
    LocalNames.contains(name) || name == "0.0.0.0"

  private def hostnameOf(hostHeader: String): String =
    // "[::1]:3000" keeps its brackets; "localhost:3000" drops the port.
    if hostHeader.startsWith("[") then hostHeader.takeWhile(_ != ']') + "]"
    else hostHeader.takeWhile(_ != ':').toLowerCase

  /** The `Host` header, if the server must not answer to it: on a localhost binding it must name
    * localhost or one of the `allowed` host names, which are compared without their port. `*`
    * allows any.
    */
  def refusedHost[F[_]](req: Request[F], binding: Host, allowed: Set[String]): Option[String] =
    if !isLocal(binding) || allowed.contains("*") then None
    else
      req.headers.get(CIString("Host")).map(_.head.value).filterNot { header =>
        val name = hostnameOf(header)
        LocalNames.contains(name) || allowed.exists(hostnameOf(_) == name)
      }

  /** Origin validation (spec: MUST validate; invalid Origin → 403). Explicitly allowed origins
    * always pass; on a localhost binding, localhost origins pass too; elsewhere, without an
    * allowlist, any Origin passes (the deployment is expected to front this with its own policy).
    * Requests without an `Origin` do not come from a web page.
    */
  def isValidOrigin[F[_]](req: Request[F], binding: Host, allowed: Set[String]): Boolean =
    req.headers.get(CIString("Origin")).map(_.head.value).forall { origin =>
      allowed.contains(origin) || {
        val originHost = Uri
          .fromString(origin)
          .toOption
          .flatMap(_.host)
          .map(h => hostnameOf(h.value.toLowerCase))
        if isLocal(binding) then originHost.exists(LocalNames.contains)
        else allowed.isEmpty
      }
    }
