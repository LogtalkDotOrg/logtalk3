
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


`make`
======

Logtalk provides a make tool supporting several targets using the
`logtalk_make/0-1` built-in predicates. Top-level shortcuts for the
targets are also provided.


API documentation
-----------------

To consult the documentation of the `logtalk_make/0-1` built-in
predicates, open in a web browser the links:

- [../refman/predicates/logtalk_make_0.html](../refman/predicates/logtalk_make_0.html)
- [../refman/predicates/logtalk_make_1.html](../refman/predicates/logtalk_make_1.html)

There is also a user-defined hook predicate that supports defining additional
actions for the make targets (e.g., running tests automatically on make check
or regenerating API documentation on make documentation):

- [../refman/predicates/logtalk_make_target_action_1.html](../refman/predicates/logtalk_make_target_action_1.html)


Help with warnings
------------------

Load the `tutor` tool to get help with selected warnings printed
by the `make` tool.


File loading order
------------------

`logtalk_make` and `logtalk_make(all)` reload modified files in the
order recorded when their loaders ran. For example, if a loader calls
`logtalk_load([model, view])` and both files change, `make` reloads
`model` before `view` without running the unchanged loader again.
If the loader also changes, `make` reloads it first so that any changes
to the loading order or compiler options take effect.

To check the loading order when dependencies change, use the
`logtalk::loaded_files_topological_sort/1` or
`logtalk::loaded_files_topological_sort/2` predicate and update your
loader files as needed.
