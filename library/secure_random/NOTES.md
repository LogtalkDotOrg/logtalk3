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

`secure_random`
===============

The `secure_random` library provides cryptographically secure random bytes
for key generation, salts, and tokens. It uses the operating system or a
trusted backend provider.


API documentation
-----------------

Open the [../../apis/library_index.html#secure_random](../../apis/library_index.html#secure_random)
link in a web browser.


Loading
-------

The library can be loaded independently of `random` and `crypto`.

	| ?- logtalk_load(secure_random(loader)).


Testing
-------

Load the tester to run the library's unit tests.

	| ?- logtalk_load(secure_random(tester)).


Usage
-----

The `secure_random::bytes(Count, Bytes)` predicate returns a list of exactly
`Count` integers in the range 0 through 255. A zero count returns the empty
list without accessing a random source.

	| ?- secure_random::bytes(32, Bytes), list::length(Bytes, 32).
	Bytes = [...]

The object selects a provider according to the host and Prolog backend.

| Host and backend | Source | Implementation |
|------------------|--------|----------------|
| Unix-like systems | `dev_urandom` | Read `/dev/urandom` as a binary stream |
| Windows with SWI-Prolog | `crypto_n_random_bytes` | SWI-Prolog's `library(crypto)` |
| Windows with Trealla Prolog | `crypto_n_random_bytes` | Trealla's built-in predicate |
| Windows with other backends supported by the `process` library | `powershell` | PowerShell and the .NET `RandomNumberGenerator` class |

On Windows, backends without built-in support for secure random bytes
require PowerShell 7.3.x or later with `pwsh.exe` on the system `PATH`.

The PowerShell provider uses `os::resolve_command_path/2` to locate
`pwsh.exe` by its exact file name. The resolver searches the current
directory before the directories in `PATH`. Ensure that this search
selects a trusted copy of PowerShell.

The provider passes the absolute path of the bundled
[`scripts/secure_random.ps1`](scripts/secure_random.ps1) script. Keep the
script with the library and ensure that the PowerShell execution policy
allows it to run.

The script takes the requested byte count and writes a list of bytes
to standard output. The provider checks the exit status, list length,
and byte values. Each request starts a new process, so request all the
bytes needed for an operation in a single call where possible.

Use `secure_random::available/0` to check availability or
`secure_random::source(Source)` to identify the provider. Both predicates
try to obtain one byte and fail if the probe fails. A successful probe
cannot guarantee that a later request will succeed.

If the provider cannot supply the requested bytes, `bytes/2` raises an
exception. It never substitutes output from a seedable generator.
