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


`ksuid`
=======

This library generates random KSUID identifiers:

https://github.com/segmentio/ksuid

**This library requires a backend supporting unbounded integer arithmetic.**

By default, identifiers are represented as atoms and encoded using the
canonical Base62 alphabet:

    0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz

Identifier generation uses `crypto::random_bytes/2`. When the
[`secure_random` library](../secure_random/NOTES.md) cannot supply bytes,
[`crypto`](../crypto/NOTES.md) uses a generator seeded from CPU time and,
when available, the process ID and wall time. This fallback is not
cryptographically secure.

Identifiers can be generated as atoms, lists of characters, or lists of
character codes.

See also the `cuid2`, `ids`, `nanoid`, `snowflakeid`, `sqids`, `typeid`,
`uuid`, and `ulid` libraries.


API documentation
-----------------

Open the [../../apis/library_index.html#ksuid](../../apis/library_index.html#ksuid)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(ksuid(loader)).


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(ksuid(tester)).


Usage
-----

To generate a KSUID using the default configuration:

	| ?- ksuid::generate(KSUID).
	KSUID = '2YBXxVf8R5A1x6Yx5Y1AL7bEmel'
	yes

To generate a KSUID represented as a list of characters:

	| ?- ksuid(chars, '0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz')::generate(KSUID).
	KSUID = ['2','Y','B','X','x','V','f','8','R','5','A','1','x','6','Y','x','5','Y','1','A','L','7','b','E','m','e','l']
	yes
