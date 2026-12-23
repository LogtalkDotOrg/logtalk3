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


`grammars`
==========

This library provides Definite Clause Grammars (DCGs) for common parsing
tasks. The DCGs support parsing both lists of characters (aka chars) and
lists of character codes (aka codes).

Currently, four groups of DCGs are available, each defined in its own
file:

- blanks       (`blank_grammars.lgt`)
- numbers      (`number_grammars.lgt`)
- sequences    (`sequence_grammars.lgt`)
- IP addresses (`ip_grammars.lgt`; depends on `number_grammars.lgt`)


API documentation
-----------------

Open the [../../apis/library_index.html#grammars](../../apis/library_index.html#grammars)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(grammars(loader)).


Testing
-------

Minimal tests for this library predicates can be run by loading the
`tester.lgt` file:

	| ?- logtalk_load(grammars(tester)).


Usage
-----

The library uses (when necessary) parametric objects where the single
parameter can be either `chars` or `codes`. The parameter must be bound
when using the DCGs. For example, when using implicit message-sending:

	:- uses(blank_grammars(chars), [
		white_spaces//0, new_lines//0
	]).


IP addresses
------------

Use `ip_grammars(Format)::ipv4//1` for four decimal octets and
`ip_grammars(Format)::ipv6//1` for eight 16-bit integers. IPv6 groups
accept one to four hexadecimal digits. A single `::` stands for one or
more zero groups. A dotted decimal IPv4 address can occupy the final
two groups. At the Prolog top level, use `logtalk <<` to run `phrase/2`
in a Logtalk context. For example:

	| ?- atom_chars('2001:db8::1', Chars),
	     logtalk << phrase(ip_grammars(chars)::ipv6(Groups), Chars).
	Groups = [8193,3512,0,0,0,0,0,1]
	yes

Use `ip_address//1` to parse either family into bytes in network order.
The result has four bytes for IPv4 and sixteen for IPv6, including
IPv4-mapped IPv6 addresses. For example:

	| ?- atom_codes('::ffff:192.0.2.1', Codes),
	     logtalk << phrase(ip_grammars(codes)::ip_address(Bytes), Codes).
	Bytes = [0,0,0,0,0,0,0,0,0,0,255,255,192,0,2,1]
	yes

For `ip_grammars(Format)::ip_address//1` and IPv6 dotted decimal endings,
each decimal octet must be in the range 0 to 255 without leading zeros.
Use `phrase/2` to require a complete address. Brackets, ports, prefix
lengths, and zone identifiers are outside the address grammar.
