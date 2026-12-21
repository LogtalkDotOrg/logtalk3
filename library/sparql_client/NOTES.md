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


`sparql_client`
===============

This library provides an HTTP client for submitting SPARQL queries to remote
endpoints and returning decoded SPARQL Results JSON. The endpoint parses and
evaluates the query. The separate `sparql_engine` library provides local query
and update evaluation.


API documentation
-----------------

Open the [../../apis/library_index.html#sparql-client](../../apis/library_index.html#sparql-client)
link in a web browser after generating the API documentation.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(sparql_client(loader)).


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(sparql_client(tester)).

The tests use mock responses and do not require a network connection. On
backends without the HTTP client, they test the client using a mock transport.


Usage
-----

The `sparql_client::query(Endpoint, Query, JSON)` predicate posts a form-encoded
query to an endpoint and returns its decoded JSON response. You can pass the
whole query as one text or write it as a list of lines. The default
`sparql_client` object uses atoms. The `sparql_client(Representation)` object
accepts the following forms of query text.

| Representation | Whole query                     | List of lines                |
|----------------|---------------------------------|------------------------------|
| `atom`         | Atom                            | List of atoms                |
| `chars`        | List of characters              | List of character lists      |
| `codes`        | List of backend character codes | List of character code lists |

For example, the following query checks whether Wikidata has a label for
Douglas Adams.

	| ?- Lines = [
	         'PREFIX wd: <http://www.wikidata.org/entity/>',
	         'PREFIX rdfs: <http://www.w3.org/2000/01/rdf-schema#>',
	         'ASK {',
	         '    wd:Q42 rdfs:label ?label .',
	         '}'
	     ],
	     sparql_client::query('https://query.wikidata.org/sparql', Lines, JSON).

The client inserts one newline (LF) between consecutive lines. This preserves
indentation and blank lines and lets a `#` comment end at the line boundary.
The client adds no newline after the last line. An empty list denotes empty
query text. All lines must use the selected representation.

The HTTP form encoder converts the query text to UTF-8. See the
`examples/wikidata_sparql` example for a SELECT query written as a list of atoms.


Limitations
-----------

- The client requires a backend supported by `http_client` for network requests.
- On backends without Unicode support, use ASCII for native atom and
  character-list queries and responses. Non-ASCII text is subject to the
  backend and HTTP libraries' character representation limitations.
- Responses must be successful HTTP responses decoded as JSON. RDF graph result
  formats and remote update requests are not currently supported.


Standards
---------

- SPARQL 1.1 Protocol
- SPARQL 1.1 Query Results JSON Format
