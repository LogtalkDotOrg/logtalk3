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


`diagrams_mcp`
==============

This example demonstrates the `mcp_server` library **Tasks** extension
(`io.modelcontextprotocol/tasks`) on protocol revision **2026-07-28**.

The application exposes one tool, `generate_diagrams`, and implements the
`mcp_tool_protocol`, `mcp_multiround_protocol`, and `mcp_task_protocol`
protocols. Its `task_policy/4` selects tasks only for `generate_diagrams`.

Generating diagrams is deliberately a two-stage workflow:

1. The first `tools/call` round loads the requested source directory loader
   file and runs the `diagrams` tool generating the Graphviz DOT sources in
   that directory's `dot_dias/` subdirectory.
2. The task moves to `input_required` and asks the client to choose `svg`,
   `png`, or `pdf`.
3. A `tasks/update` resumes the task with the selected format. The task
   converts each DOT file and completes with the output directory and file
   paths in `structuredContent`.

The `.dot` files are useful intermediate artifacts. Cancelling after the
`input_required` state leaves them in `dot_dias/`; the client or user can
inspect or convert them later. Cancellation does not delete generated files.
Task results report absolute paths to this directory and its generated files.

The Graphviz `dot` command must be available on the executable search path
to run the conversion stage. DOT generation itself does not require invoking
Graphviz.

Loading
-------

	| ?- logtalk_load(diagrams_mcp(loader)).


Testing
-------

	| ?- logtalk_load(diagrams_mcp(tester)).


Starting the server (stdio, 2026-07-28)
---------------------------------------

Clients that launch stdio MCP servers should load:

	diagrams_mcp(server_2026_07_28)

Example client configuration (SWI-Prolog backend; adjust paths):

	{
		"mcpServers": {
			"diagrams-tasks": {
				"command": "swilgt",
				"args": [
					"-q",
					"-g", "logtalk_load(diagrams_mcp(server_2026_07_28))",
					"-t", "halt"
				],
				"env": {
					"LOGTALKHOME": "/usr/local/share/logtalk",
					"LOGTALKUSER": "/Users/jdoe/logtalk"
				}
			}
		}
	}


Trying the Tasks API
---------------------

After the client connects and discovers capabilities (look for
`extensions["io.modelcontextprotocol/tasks"]`):

1. Call the tool:

	{
	  "jsonrpc": "2.0",
	  "id": 1,
	  "method": "tools/call",
	  "params": {
	    "name": "generate_diagrams",
	    "arguments": {
	      "Source": "."
	    },
	    "_meta": {
	      "io.modelcontextprotocol/protocolVersion": "2026-07-28",
	      "io.modelcontextprotocol/clientCapabilities": {
	        "extensions": {
	          "io.modelcontextprotocol/tasks": {}
	        }
	      }
	    }
	  }
	}

The response is a `CreateTaskResult` (`resultType: "task"`), with a `taskId`.
The task is created before the response is sent.

2. Poll using `tasks/get` with that `taskId`, including the same
   `2026-07-28` metadata and Tasks extension capability. The task first moves
   to `working`, then to `input_required`:

	{
	  "resultType": "complete",
	  "taskId": "...",
	  "status": "input_required",
	  "inputRequests": {
	    "format": {
	      "method": "elicitation/create",
	      "params": {
	        "mode": "form",
	        "message": "Choose the final format for the generated DOT diagrams.",
	        "requestedSchema": {
	          "type": "object",
	          "properties": {
	            "format": {
	              "type": "string",
	              "enum": ["svg", "png", "pdf"]
	            }
	          },
	          "required": ["format"]
	        }
	      }
	    }
	  }
	}

At this point the DOT files already exist in the `dot_dias/` directory.

3. Submit the elicitation response:

	{
	  "jsonrpc": "2.0",
	  "id": 3,
	  "method": "tasks/update",
	  "params": {
	    "taskId": "...",
	    "inputResponses": {
	      "format": {
	        "action": "accept",
	        "content": {
	          "format": "svg"
	        }
	      }
	    },
	    "_meta": {
	      "io.modelcontextprotocol/protocolVersion": "2026-07-28",
	      "io.modelcontextprotocol/clientCapabilities": {
	        "extensions": {
	          "io.modelcontextprotocol/tasks": {}
	        }
	      }
	    }
	  }
	}

The `tasks/update` response acknowledges the input. Continue polling.

4. When conversion finishes, `tasks/get` returns `completed` with the
   ordinary tool result:

	{
	  "resultType": "complete",
	  "taskId": "...",
	  "status": "completed",
	  "result": {
	    "resultType": "complete",
	    "content": [
	      {
	        "type": "text",
	        "text": "Generated 8 svg diagrams in /path/to/diagrams_mcp/dot_dias."
	      }
	    ],
	    "structuredContent": {
	      "directory": "/path/to/diagrams_mcp/dot_dias",
	      "format": "svg",
	      "dotFiles": [
	        "/path/to/diagrams_mcp/dot_dias/diagrams_mcp_entity_diagram.dot"
	      ],
	      "files": [
	        "/path/to/diagrams_mcp/dot_dias/diagrams_mcp_entity_diagram.svg"
	      ]
	    }
	  }
	}

The exact diagram names and count depend on the `diagrams` tool and the
loaded source directory. The response lists every DOT source and converted
file it generated using absolute paths.


Tested behavior
---------------

The tests exercise the advertised capability and policy and the complete
Tasks lifecycle:

- task creation through `tools/call`
- polling until `input_required`
- checking that DOT files exist in `dot_dias/`
- submitting `svg` through `tasks/update`
- polling until `completed`
- checking both the DOT and SVG files reported in `structuredContent`
- cancellation preserving the intermediate DOT files

The workflow tests are skipped when the `diagrams` tool is unavailable on
the selected backend. The conversion test is also skipped when Graphviz
`dot` is not available.
