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


`cuid2`
=======

This library generates random Cuid2 identifiers:

https://github.com/paralleldrive/cuid2

By default, identifiers are represented as atoms with 24 symbols and use
a lowercase alphanumeric alphabet:

    abcdefghijklmnopqrstuvwxyz0123456789

Custom size, alphabet, and representation (atoms, lists of characters,
or lists of character codes) are supported using a parametric object.

Identifier generation uses `crypto::random_bytes/2`. When the
[`secure_random` library](../secure_random/NOTES.md) cannot supply bytes,
[`crypto`](../crypto/NOTES.md) uses a generator seeded from CPU time and,
when available, the process ID and wall time. This fallback is not
cryptographically secure.

See also the `ids`, `nanoid`, `ksuid`, `snowflakeid`, `sqids`, `typeid`,
`uuid`, and `ulid` libraries.


API documentation
-----------------

Open the [../../apis/library_index.html#cuid2](../../apis/library_index.html#cuid2)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(cuid2(loader)).


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(cuid2(tester)).


Usage
-----

To generate an identifier using the default configuration:

	| ?- cuid2::generate(Cuid2).
	Cuid2 = 'k4f9mdd51t2r9y53i8h4j1bz'
	yes

To generate a 10-symbol identifier represented as a list of characters:

	| ?- cuid2(chars, 10, 'abcdef012345')::generate(Cuid2).
	Cuid2 = ['a','2','f','e','5','c','1','d','0','b']
	yes
