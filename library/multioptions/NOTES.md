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


`multioptions`
==============

This library manages multiple named sets of options in a single object.
For objects that use a single set of options, see the `options` library.


API documentation
-----------------

Open the [../../apis/library_index.html#multioptions](../../apis/library_index.html#multioptions)
file in a web browser.


Loading
-------

To load the library, load the `loader.lgt` file:

	| ?- logtalk_load(multioptions(loader)).


Testing
-------

To test this library, load the `tester.lgt` file:

	| ?- logtalk_load(multioptions(tester)).


Usage
-----

Import the `multioptions` category and pass the set name as the first
argument to each predicate. Set names are instantiated atoms. Define the
`default_option/2` predicate to enumerate the defaults for each set and
the `valid_option/2` predicate to validate options. Each option is must
be a compound term such as `limit(10)` or `bounds(0,100)`.

The `default_options/2` predicate collects the defaults for one set in
enumeration order. A set can have no defaults and still accept user options.
The `valid_options/2` predicate succeeds for a proper list of valid options,
and the `check_option/2` and `check_options/2` predicates throw on invalid
options. The `merge_options/3` predicate keeps the user options in order,
appends the defaults whose functor and arity are absent, and applies the
`fix_options/3` predicate. Define the optional `fix_option/3` predicate to
preprocess options after merging. If the hook fails, the original option
is kept.

The `option/3` and `option/4` predicates search the supplied list for the
first entry with the same functor and arity and try to unify it with the
requested option. The `option/4` predicate uses the caller's explicit
fallback only when the options list has no option with that functor and
arity.

The following object uses two sets with different rules for the same
option.

	:- object(example,
		imports(multioptions)).

		:- public([
            foo/2, bar/2
        ]).

		foo(UserOptions, Limit) :-
			^^check_options(foo, UserOptions),
			^^merge_options(foo, UserOptions, Options),
			^^option(foo, limit(Limit), Options).

		bar(UserOptions, Limit) :-
			^^check_options(bar, UserOptions),
			^^merge_options(bar, UserOptions, Options),
			^^option(bar, limit(Limit), Options).

		default_option(foo, limit(10)).
		default_option(bar, limit(unlimited)).

		valid_option(foo, limit(Limit)) :-
			integer(Limit),
			Limit > 0.
		valid_option(bar, limit(Limit)) :-
			Limit == unlimited.

	:- end_object.

Use protected or private import of the category to keep its public
predicates out of the importing object's public protocol.
