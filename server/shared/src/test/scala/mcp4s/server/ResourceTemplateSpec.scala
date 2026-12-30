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

package mcp4s.server

import cats.effect.IO
import mcp4s.server.dsl.{Resource, *}
import munit.CatsEffectSuite

/** Which URIs a resource template answers to: those that RFC 6570 expands it to. */
class ResourceTemplateSpec extends CatsEffectSuite:

  private def matches(template: String, uri: String): IO[Boolean] =
    Resource.template[IO](template, "t")(u => IO.pure(text(u, ""))).read(uri).isDefined

  List(
    ("user://{id}", "user://7", true),
    ("user://{id}", "user://7/posts", false),
    ("user://{id}/posts", "user://7/posts", true),
    ("a://{x}/{y}", "a://1/2", true),
    ("a://x.y/{id}", "a://xzy/1", false),
    ("file:///{+path}", "file:///notes.txt", true),
    ("file:///{+path}", "file:///docs/2026/notes.txt", true),
    ("file:///{path*}", "file:///a,b", true),
    ("page://p{#section}", "page://p#intro", true),
    ("page://p{#section}", "page://p", true),
    ("repo://r{/path*}", "repo://r/src/main", true),
    ("repo://r{/path*}", "repo://rsrc", false),
    ("doc://d{.format}", "doc://d.json", true),
    ("doc://d{.format}", "doc://djson", false),
    ("api://search{?q,limit}", "api://search?q=a&limit=3", true),
    ("api://search{?q,limit}", "api://search?limit=3", true),
    ("api://search{?q,limit}", "api://search", true),
    ("api://search{?q,limit}", "api://searching", false),
    ("api://search?v=1{&q}", "api://search?v=1&q=a", true),
    ("api://search?v=1{&q}", "api://search?v=1", true),
    ("api://m{;x,y}", "api://m;x=1;y=2", true)
  ).foreach { (template, uri, expected) =>
    test(s"$template ${if expected then "matches" else "does not match"} $uri") {
      matches(template, uri).assertEquals(expected)
    }
  }
