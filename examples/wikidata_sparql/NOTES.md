---
jupyter:
  jupytext:
    text_representation:
      extension: .md
      format_name: markdown
      format_version: '1.3'
      jupytext_version: 1.16.7
  kernelspec:
    display_name: Logtalk
    language: logtalk
    name: logtalk_kernel
---

<!--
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
-->

# `wikidata_sparql`

This example uses the `sparql_client` library to ask Wikidata for the English
label of Douglas Adams (item Q42). If the item has no English (`en`) label,
the query selects the multilingual (`mul`) label. If neither label is present,
the decoded JSON response contains an empty list of bindings.

The `wikidata_sparql::douglas_adams_label/1` predicate passes the query to
`sparql_client::query/3` as a list of atoms, one per line. The client joins
the lines with newlines before encoding the HTTP form.

The example requires network access and the HTTPS transport dependencies
documented by the `http_client` and `http_process_transport` libraries.
Only the offline tests use `sparql_engine`. They evaluate the same query
against a local RDF store and can be run with the query
`logtalk_load(wikidata_sparql(tester))`.

Print Logtalk, Prolog backend, and kernel versions (if running as a notebook):

```logtalk
%versions
```

Start by loading the example:

```logtalk
logtalk_load(wikidata_sparql(loader)).
```

<!--
true.
-->

Query Wikidata and inspect the decoded JSON result:

```logtalk
wikidata_sparql::douglas_adams_label(JSON).
```

<!--
JSON = {head-{vars-[label]},results-{bindings-[{label-{'xml:lang'-mul,type-literal,value-'Douglas Adams'}}]}}
-->
