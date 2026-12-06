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


`tptp`
======

This library parses and generates the TPTP language used to exchange problems
and proofs with automated theorem provers:

https://tptp.org/TPTP/SyntaxBNF.html

It supports higher-order formulas (`thf`), typed first-order formulas (`tff`,
including TFF1 polymorphic types), typed clause form (`tcf`), first-order
formulas (`fof`), clauses (`cnf`), and TPTP command formulas (`tpi`), plus
`include` directives, comments, annotations (sources and useful information),
and the SZS status lines in prover output. The TSTP proofs (derivations)
written by provers such as Vampire can be read using the same representation.

The library also provides process-backed solving through the Vampire and E
theorem-prover CLIs. It prepares a TPTP source, runs the selected prover in
an isolated workspace, collects the SZS status and optional TSTP proof, and
cleans all owned files before returning. For information about the provers,
see:

- https://vprover.github.io
- https://wwwlehre.dhbw-stuttgart.de/~sschulz/E/E.html

Support for other provers can be added by defining an object that implements
`tptp_prover_protocol`. See the `tptp_vampire.lgt` and `tptp_eprover.lgt` for
guidance.

On POSIX systems, solving requires `/bin/sh` and `mktemp` on the system
`PATH`. On Windows, PowerShell 7.3 or later (`pwsh`) is required. The
`scripts/tptp_process.sh` and `scripts/tptp_process.ps1` files must remain
alongside the library source.


API documentation
-----------------

Open the [../../apis/library_index.html#tptp](../../apis/library_index.html#tptp)
file in a web browser.


Loading
-------

To load all entities in this library, load the `loader.lgt` file:

	| ?- logtalk_load(tptp(loader)).


Testing
-------

To test this library predicates, load the `tester.lgt` file:

	| ?- logtalk_load(tptp(tester)).

The tests that run external theorem provers are conditional on the
corresponding executable being available in the system path. Process
and output-decoder tests do not require external theorem provers.

The prover integration tests have been run with Vampire 5.1.2 and E 3.5.14
"Countess Grey". The exit codes and the output of Vampire when it reaches a
limit may differ in other versions.


Usage
-----

The `tptp` main object implements the `tptp_protocol` protocol using the
`tptp_lexer`, `tptp_parser`, `tptp_writer`, `tptp_process`, `tptp_output`,
`tptp_vampire`, and `tptp_eprover` objects.

### Parsing and generating TPTP documents

Parsing is done from the same sources as the `json` library (`atom(Atom)`,
`codes(Codes)`, `chars(Chars)`, `file(Path)`, or `stream(Stream)`) and
generating to the same sinks:

	| ?- tptp::parse(atom('fof(all_men_mortal, axiom, ![X]: (man(X) => mortal(X))).'), Items).
	Items = [annotated(fof, all_men_mortal, axiom, forall([var('X')], implies(atom(man, [var('X')]), atom(mortal, [var('X')]))), none)].

	| ?- tptp::generate(atom(Atom), [annotated(fof, goal, conjecture, atom(mortal, [fun(socrates, [])]), none)]).
	Atom = 'fof(goal,conjecture,(mortal(socrates))).\n'.

The `parse/3` predicate accepts the `comments(true)` option to also return
the comments between statements. Syntax errors are reported using
`syntax_error(tptp(Line, Column, Description))` terms.

Individual formulas can also be parsed and generated using the
`parse_formula/3` and `generate_formula/2` predicates. For example:

	| ?- tptp::parse_formula(fof, atom('p(X) & ~ q'), Formula).
	Formula = and([atom(p, [var('X')]), not(atom(q, []))]).

The `generate_formula/2` predicate accepts individual formulas, clauses,
terms, and TFF types using the abstract syntax described below.

### Term representation of TPTP text

The library represents a TPTP document as a list of ground terms. Here,
"TPTP document" means problem or proof text such as a `.p` file, but the
same text can be supplied through `atom/1`, `codes/1`, `chars/1`, `file/1`,
or `stream/1`. This is not a Logtalk `.lgt` source file representation.

`parse/2-3` converts TPTP text into this term representation, while
`generate/2` performs the reverse conversion. The same representation is used
by the `items/1` solve source. Objects loaded with `hook(tptp_expansion)` use
the shorter bare facts documented below; the hook expands them into these
terms.

A TPTP document is represented as a list of these top-level items:

- `annotated(Language, Name, Role, Formula, Annotations)`, where `Language`
  is `thf`, `tff`, `tcf`, `fof`, `cnf`, or `tpi`, `Name` is an atom or a
  non-negative integer,
  `Role` is an atom (e.g., `axiom`, `conjecture`, `plain`, `type`), and
  `Annotations` is `none`, `source(Source)`, or `source(Source, UsefulInfo)`
- `include(File, Names)`, where `Names` is `all` or a list of names
- `comment(Kind, Text)`, where `Kind` is `line` or `block`

Terms:

- `var(Name)`: variables (`Name` is an atom such as `'X'`)
- `fun(Symbol, Arguments)`: function terms (constants have an empty list of
  arguments); defined and system words keep their dollar signs, e.g.,
  `fun('$sum', [integer(1), integer(2)])`
- `integer(Integer)`, `rational(Numerator, Denominator)`, `real(Text)` (the
  lexical form is kept as an atom), and `distinct_object(Text)`
- `tuple(Items)`, `conditional(Condition, Then, Else)`, and
  `let(Declarations, Definitions, Body)` for TXF/TFF and THF terms
- let declarations use `typing(Atom, Type)` and definitions use
  `assignment(Left, Right)`

Formulas and clauses:

- `atom(Predicate, Arguments)`, `equal(Left, Right)`, `not_equal(Left, Right)`
- `not(Formula)`
- `and(Formulas)` and `or(Formulas)` with two or more formulas (as in
  `A & B & C`)
- `implies(Left, Right)` (`=>`), `implied_by(Left, Right)` (`<=`),
  `equiv(Left, Right)` (`<=>`), `xor(Left, Right)` (`<~>`),
  `nor(Left, Right)` (`~|`), and `nand(Left, Right)` (`~&`)
- `forall(Variables, Formula)` and `exists(Variables, Formula)`, where
  variables are `var(Name)` or, in TFF formulas, `var(Name, Type)`
- THF `apply(Function, Argument)`, `lambda(Variables, Body)`,
  `choice(Variables, Body)`, `description(Variables, Body)`,
  `typing(Atom, Type)`, `subtype(Left, Right)`, `definition(Left, Right)`,
  `sequent(Left, Right)`, and `connective(Symbol)`

A clause (`cnf`) is a literal or an `or(Literals)` term. Types (TFF) are
`fun(Name, Arguments)` terms (e.g., `fun('$int', [])`), `var(Name)`,
`tuple_type(Types)`, `mapping(ArgumentTypes, ResultType)`, `product(Types)`,
`union(Left, Right)`, `apply(Type, Argument)`,
`forall_type(Variables, Type)`, and `exists_type(Variables, Type)`. The
formula of an annotated formula with the `type` role is
`type(Symbol, Type)`. Application nesting is preserved so THF associativity is
not lost during a round trip.

The source and the useful information of an annotated formula are general
terms: terms, lists, `colon(Left, Right)` for `Left:Right`, and
`formula_data(Language, Formula)` for `$thf(...)`, `$tff(...)`, `$fof(...)`,
`$cnf(...)`, and `$fot(...)` (with `Language` equal to `fot` for terms).

For example, the derivation step

	fof(f10,plain,(
	  mortal(socrates)),
	  inference(resolution,[],[f7,f8])).

is parsed as

	annotated(fof, f10, plain, atom(mortal, [fun(socrates, [])]),
		source(fun(inference, [fun(resolution, []), [], [fun(f7, []), fun(f8, [])]])))

The abstract syntax is ground and unambiguous: predicate and function
symbols are always wrapped, thus symbols named like connectives or
quantifiers cannot be confused with them.

### Syntax details

- The parser follows the TPTP grammar strictly: a formula cannot mix binary
  connectives without parentheses (e.g., `a & b | c` is a syntax error) and
  the body of a quantifier is a unitary formula (`! [X] : p(X) & q` is
  `(! [X] : p(X)) & q`). In THF, the body of a quantifier or lambda does not
  include an application: `! [X:$i] : p @ X` is `(! [X:$i] : p) @ X`.
  Parentheses are not kept in the abstract syntax except as the nesting of
  formulas, which is never flattened.
- TFF subtype declarations (`Type << Type`) are represented as
  `subtype(Left, Right)` with atomic types and can have any role (as in THF).
  In TFF, a parenthesized formula can be an operand of an equality, e.g.,
  `(p & q) = c`.
- A quoted atom whose text is a valid lower word is the same atom as the
  unquoted word. The writer quotes atoms when necessary.
- The writer usually encloses the formula of an annotated formula in
  parentheses, as in the TSTP format, and generates one annotated formula per
  line. TCF quantified/type formulas and type declarations are emitted
  without an extra wrapper when the grammar does not allow one.
- Real numbers keep their lexical form except for the exponent, which is
  normalized (`1E+5` is read as `1e+5`). Integers and the numerator and
  denominator of rationals are read as integers, thus a plus sign is not
  preserved (`+7` is read as `integer(7)`). Following the TPTP grammar,
  integers, rationals, and the integer part of decimal fractions cannot have
  leading zeros (`007` is a syntax error). The empty quoted atom (`''`), the
  empty distinct object (`""`), and rationals with a zero denominator are
  also syntax errors.
- Quoted atoms and defined or system words with the same text (e.g., `'$sum'`
  and `$sum`) have the same representation. The writer generates the plain
  form except for names, roles, and type symbols, which are quoted when they
  start with a dollar sign.

### Solving TPTP problems

Solving uses the `solve/2-3` predicates. Sources can be `items(Items)`,
`object(Object)`, or the same `atom/1`, `codes/1`, `chars/1`, `file/1`, and
`stream/1` envelopes accepted by parsing. For example:

	| ?- tptp::solve(file('test_files/socrates.p'), Result, [time_limit(2)]).
	Result = tptp_result('Theorem', socrates, Proof, Properties).

The default backend is `vampire`; `prover(eprover)` selects E. The `solve/3`
predicate accepts `prover(Prover)`, `executable(Path)`, `time_limit(Seconds)`,
`memory_limit(Megabytes)`, `proof(Boolean)`, and `arguments(Arguments)`
options. The `time_limit(0)` option requests unlimited prover runtime. The
`proof(true)` option (default) parses TSTP output into the result while 
`proof(false)` returns `none` as the proof.

Vampire maps the options to `--time_limit`, `--memory_limit`, and `--proof`.
E maps them to `--cpu-limit`, `--memory-limit`, and `--proof-object`, using
TSTP input/output and automatic strategy scheduling. The time limit is
wall-clock time for Vampire and CPU time per E worker process.

The proof is the derivation in the `Proof`, `Derivation`, `Refutation`, and
`CNFRefutation` blocks of the prover output (delimited by the `% SZS output
start` and `% SZS output end` lines). Other blocks, such as the saturations
and the models printed for satisfiable problems, are not proofs and are not
parsed; in that case, the proof is `none`. When the output has no blocks, all
the output is parsed as TSTP.

The prover exit code is checked against the SZS status. Besides the zero exit
code, Vampire exits with code 1 when it fails to find a proof or reaches a
limit, and E exits with code 1 for satisfiable problems and with codes 8 and 9
when it reaches a resource limit or gives up. Vampire does not print an SZS
status line when it reaches a time or memory limit; in that case, the status
is `Timeout` or `MemoryOut` (with problem name `none`) and the termination
reason is `resource_limit`. Other combinations are reported as
`tptp_prover_error(domain_error(tptp_process_status, Status), ...)`. The
`executable(Command)` option is looked up in the system path unless it
contains a directory part (e.g., `./vampire`).

The collected result properties include the prover, SZS class, raw/process
status, termination reason, diagnostics, source map, and raw output. Use
the `proof(Result, Item)` predicate to enumerate proof items and the
`result_property(Result, Property)` predicate to query the metadata.

An `object(Object)` source must implement `tptp_problem_protocol`. For example:

    :- object(tptp_socrates_problem,
        implements(tptp_problem_protocol)).

        fof(
            all_men_mortal, axiom,
            forall(
                [var('X')],
                implies(atom(man, [var('X')]), atom(mortal, [var('X')]))
            )
        ).
        fof(socrates_man, axiom, atom(man, [fun(socrates, [])])).
        fof(goal, conjecture, atom(mortal, [fun(socrates, [])])).

    :- end_object.

Problem objects contain bare `fof/3-5`, `cnf/3-5`, `tff/3-5`, `tcf/3-5`,
`thf/3-5`, and `tpi/3-5` facts, plus `include/1-2` and `comment/2` facts.

The files defining the objects must be loaded with `hook(tptp_expansion)`.
For example:

    | ?- logtalk_load(tptp_socrates_problem, [hook(tptp_expansion)]),
         tptp::solve(object(tptp_socrates_problem), Result).

The hook expands the objects into the internal protocol data and records
`object(Object)` as their origin. Each prover runs in an isolated workspace,
with stdout/stderr captured to files to avoid pipe deadlocks. Generated
inputs and captures are removed before the `solve/2-3` predicates return;
a native `file/1` source is never modified or deleted.

Prover output can be checked for the SZS status, and the TSTP proof that it
contains (the `%` lines are comments) can be parsed directly:

	| ?- tptp::szs_status(file('output.txt'), Status, Problem).
	Status = 'Theorem',
	Problem = socrates.

	| ?- tptp::parse(file('output.txt'), Items).

The `inference/4` predicate decomposes the source of a derived formula
(`inference(Rule, Info, Parents)`). Parents that are not names (e.g.,
`theory(equality)`) are returned as general terms. The `szs_class/2` predicate
classifies SZS statuses as `success` or `no_success`.


Limitations
-----------

- Non-classical NTF, NHF, and NXF constructs are not supported.
- Integers are limited by the integer range of the backend.
