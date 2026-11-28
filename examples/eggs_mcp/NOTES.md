________________________________________________________________________

This file is part of Logtalk <https://logtalk.org/>  
SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>  
SPDX-License-Identifier: Apache-2.0

Licensed under the Apache License, Version 2.0 (the "License");
you may not use this file except in compliance with the License.
You may obtain a copy of the License at

    http://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License.
________________________________________________________________________


`eggs_mcp`
==========

This example demonstrates the `mcp_server` library **Skills** extension
(`io.modelcontextprotocol/skills`) on protocol revision **2026-07-28**.

The server publishes two Agent Skills for cooking eggs:

| Skill URI | Name | Purpose |
|-----------|------|---------|
| `skill://sunny-side-up/SKILL.md` | `sunny-side-up` | Sunny-side-up eggs with a runny yolk |
| `skill://scrambled/SKILL.md` | `scrambled` | Soft, creamy scrambled eggs |

Each skill has a `SKILL.md` plus a short reference file under `references/`.
Directory listing is enabled (`skills_directory_read`). Skill files are
served through `resources/read` and are **not** listed in the ordinary
resource catalog.

There are no tools; this example only implements the skills and resource
protocols.


Loading
-------

	| ?- logtalk_load(eggs_mcp(loader)).


Testing
-------

	| ?- logtalk_load(eggs_mcp(tester)).


Starting the server (stdio, 2026-07-28)
---------------------------------------

Clients that launch stdio MCP servers should load:

	eggs_mcp(server_2026_07_28)

Example client configuration (SWI-Prolog backend; adjust paths):

	{
		"mcpServers": {
			"eggs-skills": {
				"command": "swilgt",
				"args": [
					"-q",
					"-g", "logtalk_load(eggs_mcp(server_2026_07_28))",
					"-t", "halt"
				],
				"env": {
					"LOGTALKHOME": "/usr/local/share/logtalk",
					"LOGTALKUSER": "/Users/jdoe/logtalk"
				}
			}
		}
	}


Trying the Skills API
---------------------

After the client connects and discovers capabilities (look for
`extensions["io.modelcontextprotocol/skills"]` with `directoryRead: true`):

1. `skills/list` — returns both skill entries with frontmatter and manifests.
2. `skills/get` with `uri: "skill://sunny-side-up/SKILL.md"` — single skill entry.
3. `resources/read` with the same URI — `SKILL.md` body (markdown + frontmatter).
4. `resources/directory/read` with `uri: "skill://sunny-side-up"` — direct children
   (`SKILL.md` and the `references` directory).
5. `resources/read` on `skill://sunny-side-up/references/timing.md` — supporting file.

Hosts that implement skill loading should verify digests against the manifest
before placing skill content into model context.
