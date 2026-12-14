%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%  Licensed under the Apache License, Version 2.0 (the "License");
%  you may not use this file except in compliance with the License.
%  You may obtain a copy of the License at
%
%      http://www.apache.org/licenses/LICENSE-2.0
%
%  Unless required by applicable law or agreed to in writing, software
%  distributed under the License is distributed on an "AS IS" BASIS,
%  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%  See the License for the specific language governing permissions and
%  limitations under the License.
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(turtle(_Representation_),
	imports((rdf_parser_common(_Representation_), rdf_serializer_common(_Representation_), turtle_grammar))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		parameters is ['Representation' - 'Literal lexical form representation.'],
		comment is 'Turtle parser and serializer supporting RDF 1.1 and RDF 1.2 (version directives, triple terms, reifying triples, annotations, and directional language-tagged strings). Statements are triples ``t(Subject, Predicate, Object)``.',
		remarks is [
			'Protocols' - 'Implements the ``rdf_parser_protocol`` and ``rdf_serializer_protocol`` protocols.',
			'Parser' - 'Supports ``@prefix``, ``@base``, and ``@version`` directives and their SPARQL-style forms, prefixed names (including percent-encoded and escaped local names), the ``a`` keyword, predicate lists, object lists, blank node property lists, collections, numeric and boolean literals, all string forms, triple terms, reifying triples, and annotations. Relative IRIs are resolved against the base IRI as per RFC 3986 section 5.2 (without normalization).',
			'Plain serializer' - 'By default, statements are written one per line using full IRIs, in the given order (or sorted using the ``order(sorted)`` option). If the ``prefixes/1`` option is used, the prefix declarations are written and IRIs are abbreviated whenever the local name does not require escaping. If the ``base/1`` option is used, the base declaration is written and IRIs are relativized when possible.',
			'Pretty serializer' - 'With the ``pretty(true)`` option, statements are grouped by subject and predicate (``;`` and ``,``), ``rdf:type`` is written as ``a``, numeric and boolean literals are abbreviated, strings with line breaks are written as long strings, blank nodes that occur exactly once as an object, and not in a triple term, are written as ``[ ... ]`` property lists, and well-formed collections are written as ``( ... )``. Reifying statements of asserted triples are written using the annotation syntax (``~ Reifier`` and ``{| ... |}``); the first reifying statement of a reifier that is not written as an annotation and that has other statements is written using the reifying triple syntax (``<< s p o ~ Reifier >>`` as the subject, omitting the reifier when it is a blank node used nowhere else); other reifying statements are written as explicit ``rdf:reifies`` triples.',
			'Directive style' - 'The ``directive_style(Style)`` option selects the style of the prefix and base declarations: ``turtle`` (default; ``@prefix`` and ``@base``), ``sparql`` (``PREFIX`` and ``BASE``), or ``none`` (no declarations; the prefixes and base IRI are still used to abbreviate IRIs).'
		],
		see_also is [n_triples, n_quads, rdf_parser_protocol, rdf_serializer_protocol]
	]).

	:- uses(avltree, [
		as_dictionary/2, insert/4 as dictionary_insert/4, lookup/3 as dictionary_lookup/3,
		new/1 as dictionary_new/1, update/4 as dictionary_update/4
	]).

	:- uses(list, [
		append/3, memberchk/2, reverse/2
	]).

	:- uses(rdf_lexical, [
		digit/1, hex_value/2, pn_chars/1, pn_chars_u/1
	]).

	syntax(turtle).

	parse_document(Codes, Config, Out0, Out) :-
		^^parse_turtle(Codes, Config, Out0, Out).

	normalize_statement(Statement, Triple) :-
		(	Statement = q(Subject, Predicate, Object, default) ->
			Triple = t(Subject, Predicate, Object)
		;	Triple = Statement
		),
		rdf(_Representation_)::well_formed_triple(Triple).

	document_codes(Triples, config(_, _, Announce, Base, Prefixes0, Pretty, Style), Codes) :-
		sort_prefixes(Prefixes0, Prefixes),
		Context = context(Base, Prefixes, Pretty),
		(	Pretty == true ->
			pretty_document(Triples, Context, Body)
		;	Body = plain(Triples)
		),
		phrase(document(Announce, Base, Prefixes0, Style, Context, Body), Codes).

	% the plain serializer writes one statement at a time
	incremental(config(_, _, _, _, _, Pretty, _)) :-
		Pretty \== true.

	chunk_codes(first, Triples, Config, Codes) :-
		document_codes(Triples, Config, Codes).
	chunk_codes(rest, Triples, config(_, _, _, Base, Prefixes0, _, _), Codes) :-
		sort_prefixes(Prefixes0, Prefixes),
		phrase(plain_triples(Triples, context(Base, Prefixes, false)), Codes).

	% prefixes sorted by decreasing namespace length for finding the longest match
	sort_prefixes(Prefixes0, Prefixes) :-
		length_keyed(Prefixes0, Keyed),
		keysort(Keyed, Sorted),
		reverse(Sorted, Reversed),
		values_of(Reversed, Prefixes).

	length_keyed([], []).
	length_keyed([Prefix-Namespace| Prefixes], [Length-(Prefix-Namespace)| Keyed]) :-
		atom_length(Namespace, Length),
		length_keyed(Prefixes, Keyed).

	values_of([], []).
	values_of([_-Value| Pairs], [Value| Values]) :-
		values_of(Pairs, Values).

	document(Announce, Base, Prefixes, Style, Context, Body) -->
		(	{Announce == true} ->
			[0'V, 0'E, 0'R, 0'S, 0'I, 0'O, 0'N, 32, 0'", 0'1, 0'., 0'2, 0'", 0'\n]
		;	[]
		),
		prefix_declarations(Prefixes, Style),
		base_declaration(Base, Style),
		(	{Style \== none, (Prefixes \== [] ; Base \== none)} ->
			[0'\n]
		;	[]
		),
		body(Body, Context).

	prefix_declarations([], _) -->
		!,
		[].
	prefix_declarations(_, none) -->
		!,
		[].
	prefix_declarations([Prefix-Namespace| Prefixes], Style) -->
		(	{Style == sparql} ->
			[0'P, 0'R, 0'E, 0'F, 0'I, 0'X, 32],
			^^atom_text(Prefix),
			[0':, 32, 0'<],
			^^atom_text(Namespace),
			[0'>, 0'\n]
		;	[0'@, 0'p, 0'r, 0'e, 0'f, 0'i, 0'x, 32],
			^^atom_text(Prefix),
			[0':, 32, 0'<],
			^^atom_text(Namespace),
			[0'>, 32, 0'., 0'\n]
		),
		prefix_declarations(Prefixes, Style).

	base_declaration(none, _) -->
		!,
		[].
	base_declaration(_, none) -->
		!,
		[].
	base_declaration(Base, Style) -->
		(	{Style == sparql} ->
			[0'B, 0'A, 0'S, 0'E, 32, 0'<],
			^^atom_text(Base),
			[0'>, 0'\n]
		;	[0'@, 0'b, 0'a, 0's, 0'e, 32, 0'<],
			^^atom_text(Base),
			[0'>, 32, 0'., 0'\n]
		).

	body(plain(Triples), Context) -->
		plain_triples(Triples, Context).
	body(pretty(Blocks, Environment), _) -->
		pretty_blocks(Blocks, Environment).

	% plain serialization: one statement per line

	plain_triples([], _) -->
		[].
	plain_triples([t(Subject, Predicate, Object)| Triples], Context) -->
		ttl_term(Subject, Context),
		[32],
		ttl_predicate(Predicate, Context),
		[32],
		ttl_term(Object, Context),
		[32, 0'., 0'\n],
		plain_triples(Triples, Context).

	% terms

	ttl_predicate(iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), _) -->
		!,
		[0'a].
	ttl_predicate(Predicate, Context) -->
		ttl_term(Predicate, Context).

	ttl_term(iri(IRI), Context) -->
		ttl_iri(IRI, Context).
	ttl_term(bnode(Label), _) -->
		[0'_, 0':],
		^^atom_text(Label).
	ttl_term(literal(Lexical, Datatype), Context) -->
		ttl_literal(Lexical, Datatype, Context).
	ttl_term(lang_literal(Lexical, Tag), Context) -->
		string_form(Lexical, Context),
		[0'@],
		^^atom_text(Tag).
	ttl_term(dir_lang_literal(Lexical, Tag, Direction), Context) -->
		string_form(Lexical, Context),
		[0'@],
		^^atom_text(Tag),
		[0'-, 0'-],
		^^atom_text(Direction).
	ttl_term(triple_term(Subject, Predicate, Object), Context) -->
		[0'<, 0'<, 0'(, 32],
		ttl_term(Subject, Context),
		[32],
		ttl_term(Predicate, Context),
		[32],
		ttl_term(Object, Context),
		[32, 0'), 0'>, 0'>].

	ttl_iri(IRI, context(Base, Prefixes, _)) -->
		(	{prefixed_name(Prefixes, IRI, Prefix, Local)} ->
			^^atom_text(Prefix),
			[0':],
			^^atom_text(Local)
		;	{Base \== none, catch(iri(atom)::relativize(Base, IRI, Relative), _, fail)} ->
			^^nt_term(iri(Relative))
		;	^^nt_term(iri(IRI))
		).

	prefixed_name([Prefix-Namespace| Prefixes], IRI, Prefix1, Local) :-
		(	atom_length(Namespace, Length),
			sub_atom(IRI, 0, Length, _, Namespace),
			sub_atom(IRI, Length, _, 0, Local0),
			escaped_local_name(Local0, Local1) ->
			Prefix1 = Prefix,
			Local = Local1
		;	prefixed_name(Prefixes, IRI, Prefix1, Local)
		).

	% the local name written using the escapes of the PN_LOCAL production; fails if it cannot be written
	escaped_local_name(Local0, Local) :-
		atom_codes(Local0, Codes),
		local_codes(Codes, first, Escaped),
		atom_codes(Local, Escaped).

	local_codes([], _, []).
	local_codes([Code| Codes], Position, Escaped) :-
		(	Code == 0'%,
			Codes = [Hex1, Hex2| Rest],
			hex_value(Hex1, _),
			hex_value(Hex2, _) ->
			Escaped = [Code, Hex1, Hex2| Escaped1],
			Remaining = Rest
		;	plain_local_code(Position, Codes, Code) ->
			Escaped = [Code| Escaped1],
			Remaining = Codes
		;	local_escape(Code) ->
			Escaped = [0'\\, Code| Escaped1],
			Remaining = Codes
		;	fail
		),
		local_codes(Remaining, middle, Escaped1).

	% code points that can be written as they are in the first position and in the other positions
	plain_local_code(first, _, Code) :-
		(	pn_chars_u(Code) ->
			true
		;	Code == 0':
		;	digit(Code)
		).
	plain_local_code(middle, Rest, Code) :-
		(	pn_chars(Code) ->
			true
		;	Code == 0':
		;	Code == 0'.,
			Rest \== []
		).

	local_escape(Code) :-
		memberchk(Code, [0'_, 0'~, 0'., 0'-, 0'!, 0'$, 0'&, 0'\', 0'(, 0'), 0'*, 0'+, 0',, 0';, 0'=, 0'/, 0'?, 0'#, 0'@, 0'%]).

	ttl_literal(Lexical, Datatype, Context) -->
		(	{shorthand(Datatype, Lexical)} ->
			^^atom_text(Lexical)
		;	{Datatype == 'http://www.w3.org/2001/XMLSchema#string'} ->
			string_form(Lexical, Context)
		;	string_form(Lexical, Context),
			[0'^, 0'^],
			ttl_iri(Datatype, Context)
		).

	% strings with line breaks are written as long strings in pretty mode
	string_form(Lexical, context(_, _, Pretty)) -->
		(	{Pretty == true, rdf_text(_Representation_)::to_native_codes(Lexical, Codes), memberchk(10, Codes)} ->
			[0'", 0'", 0'"],
			long_codes(Codes),
			[0'", 0'", 0'"]
		;	^^nt_literal(Lexical)
		).

	long_codes([]) -->
		[].
	long_codes([Code| Codes]) -->
		(	{Code == 10} ->
			[10]
		;	^^literal_code(Code)
		),
		long_codes(Codes).

	% numeric and boolean literals that can be written without quotes
	shorthand('http://www.w3.org/2001/XMLSchema#integer', Lexical) :-
		atom(Lexical),
		atom_codes(Lexical, Codes),
		phrase(integer_lexical, Codes).
	shorthand('http://www.w3.org/2001/XMLSchema#decimal', Lexical) :-
		atom(Lexical),
		atom_codes(Lexical, Codes),
		phrase(decimal_lexical, Codes).
	shorthand('http://www.w3.org/2001/XMLSchema#double', Lexical) :-
		atom(Lexical),
		atom_codes(Lexical, Codes),
		phrase(double_lexical, Codes).
	shorthand('http://www.w3.org/2001/XMLSchema#boolean', Lexical) :-
		(	Lexical == true
		;	Lexical == false
		),
		!.

	integer_lexical -->
		sign,
		digits1.

	decimal_lexical -->
		sign,
		digits0,
		[0'.],
		digits1.

	double_lexical -->
		sign,
		(	digits1,
			(	[0'.],
				digits0
			;	[]
			)
		;	[0'.],
			digits1
		),
		exponent.

	exponent -->
		[Code],
		{Code == 0'e ; Code == 0'E},
		sign,
		digits1.

	sign -->
		(	[0'+]
		;	[0'-]
		;	[]
		),
		!.

	digits0 -->
		[Code],
		{digit(Code)},
		!,
		digits0.
	digits0 -->
		[].

	digits1 -->
		[Code],
		{digit(Code)},
		digits0.

	% pretty serialization

	pretty_document(Triples0, Context, pretty(Blocks, Environment)) :-
		annotation_candidates(Triples0, Triples, Candidates0),
		triple_pairs(Triples, Pairs),
		group_keyed(Pairs, Groups0),
		as_dictionary(Groups0, Groups),
		count_occurrences(Triples, Counts0),
		annotations(Candidates0, Counts0, Annotations, Counts, Blocked),
		candidates(Groups0, Counts, Candidates),
		inline_nodes(Groups0, Groups, Candidates, Inline0),
		block_reifiers(Blocked, Inline0, Inline),
		Environment = env(Context, Groups, Inline, Annotations, Counts),
		blocks(Groups0, Inline, Blocks).

	% reifying statements of asserted triples (other than the collection triples) that can be written as annotations
	annotation_candidates(Triples0, Triples, Candidates) :-
		dictionary_new(Asserted0),
		asserted_triples(Triples0, Asserted0, Asserted),
		split_reifications(Triples0, Asserted, Triples, Candidates).

	asserted_triples([], Asserted, Asserted).
	asserted_triples([Triple| Triples], Asserted0, Asserted) :-
		dictionary_insert(Asserted0, Triple, true, Asserted1),
		asserted_triples(Triples, Asserted1, Asserted).

	split_reifications([], _, [], []).
	split_reifications([Triple| Triples0], Asserted, Triples, Candidates) :-
		(	Triple = t(Reifier, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(Subject, Predicate, Object)),
			Predicate \== iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'),
			Predicate \== iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'),
			dictionary_lookup(t(Subject, Predicate, Object), _, Asserted) ->
			Triples = Triples1,
			Candidates = [t(Subject, Predicate, Object)-Reifier| Candidates1]
		;	Triples = [Triple| Triples1],
			Candidates = Candidates1
		),
		split_reifications(Triples0, Asserted, Triples1, Candidates1).

	% annotations of triples as a dictionary of lists of reifier(Reifier) and block(Reifier) items; a blank node that
	% reifies a single triple and occurs nowhere else has its statements written in an annotation block
	annotations(Candidates, Counts0, Annotations, Counts, Blocked) :-
		dictionary_new(Reifications0),
		reification_counts(Candidates, Reifications0, Reifications),
		dictionary_new(Annotations0),
		annotation_items(Candidates, Reifications, Counts0, Annotations0, Annotations, Counts0, Counts, [], Blocked).

	reification_counts([], Reifications, Reifications).
	reification_counts([_-Reifier| Candidates], Reifications0, Reifications) :-
		(	dictionary_lookup(Reifier, Count0, Reifications0) ->
			Count is Count0 + 1,
			dictionary_update(Reifications0, Reifier, Count, Reifications1)
		;	dictionary_insert(Reifications0, Reifier, 1, Reifications1)
		),
		reification_counts(Candidates, Reifications1, Reifications).

	annotation_items([], _, _, Annotations, Annotations, Counts, Counts, Blocked, Blocked).
	annotation_items([Triple-Reifier| Candidates], Reifications, Counts0, Annotations0, Annotations, Counts1, Counts, Blocked0, Blocked) :-
		(	Reifier = bnode(_),
			dictionary_lookup(Reifier, 1, Reifications),
			\+ dictionary_lookup(Reifier, _, Counts0) ->
			Item = block(Reifier),
			Counts2 = Counts1,
			Blocked1 = [Reifier| Blocked0]
		;	Item = reifier(Reifier),
			count_term(Reifier, 100, Counts1, Counts2),
			Blocked1 = Blocked0
		),
		(	dictionary_lookup(Triple, Items0, Annotations0) ->
			append(Items0, [Item], Items),
			dictionary_update(Annotations0, Triple, Items, Annotations1)
		;	dictionary_insert(Annotations0, Triple, [Item], Annotations1)
		),
		annotation_items(Candidates, Reifications, Counts0, Annotations1, Annotations, Counts2, Counts, Blocked1, Blocked).

	% the statements of these blank nodes are written inside annotation blocks
	block_reifiers([], Inline, Inline).
	block_reifiers([Reifier| Reifiers], Inline0, Inline) :-
		(	dictionary_lookup(Reifier, _, Inline0) ->
			Inline1 = Inline0
		;	dictionary_insert(Inline0, Reifier, true, Inline1)
		),
		block_reifiers(Reifiers, Inline1, Inline).

	triple_pairs([], []).
	triple_pairs([t(Subject, Predicate, Object)| Triples], [Subject-(Predicate-Object)| Pairs]) :-
		triple_pairs(Triples, Pairs).

	% the keys of a list of pairs with their values in order of appearance
	group_keyed(Pairs, Groups) :-
		dictionary_new(Dictionary),
		group_keyed(Pairs, Dictionary, [], Dictionary1, Order0),
		reverse(Order0, Order),
		ordered_groups(Order, Dictionary1, Groups).

	group_keyed([], Dictionary, Order, Dictionary, Order).
	group_keyed([Key-Value| Pairs], Dictionary0, Order0, Dictionary, Order) :-
		(	dictionary_lookup(Key, Values, Dictionary0) ->
			dictionary_update(Dictionary0, Key, [Value| Values], Dictionary1),
			Order1 = Order0
		;	dictionary_insert(Dictionary0, Key, [Value], Dictionary1),
			Order1 = [Key| Order0]
		),
		group_keyed(Pairs, Dictionary1, Order1, Dictionary, Order).

	ordered_groups([], _, []).
	ordered_groups([Subject| Subjects], Dictionary, [Subject-Pairs| Groups]) :-
		dictionary_lookup(Subject, Reversed, Dictionary),
		reverse(Reversed, Pairs),
		ordered_groups(Subjects, Dictionary, Groups).

	% number of occurrences of blank nodes as objects (inside triple terms, they are counted as many)
	count_occurrences(Triples, Counts) :-
		dictionary_new(Counts0),
		count_objects(Triples, Counts0, Counts).

	count_objects([], Counts, Counts).
	count_objects([t(Subject, _, Object)| Triples], Counts0, Counts) :-
		count_term(Subject, 0, Counts0, Counts1),
		count_term(Object, 1, Counts1, Counts2),
		count_objects(Triples, Counts2, Counts).

	% subjects are not counted
	count_term(bnode(Label), Weight, Counts0, Counts) :-
		!,
		(	Weight =:= 0 ->
			Counts = Counts0
		;	add_count(bnode(Label), Weight, Counts0, Counts)
		).
	count_term(triple_term(Subject, Predicate, Object), _, Counts0, Counts) :-
		!,
		count_term(Subject, 100, Counts0, Counts1),
		count_term(Predicate, 100, Counts1, Counts2),
		count_term(Object, 100, Counts2, Counts).
	count_term(_, _, Counts, Counts).

	add_count(Node, Weight, Counts0, Counts) :-
		(	dictionary_lookup(Node, Count0, Counts0) ->
			Count is Count0 + Weight,
			dictionary_update(Counts0, Node, Count, Counts)
		;	dictionary_insert(Counts0, Node, Weight, Counts)
		).

	% blank nodes occurring exactly once as the object of a statement (and nowhere else)
	candidates(Groups, Counts, Candidates) :-
		dictionary_new(Candidates0),
		candidate_nodes(Groups, Counts, Candidates0, Candidates).

	candidate_nodes([], _, Candidates, Candidates).
	candidate_nodes([_-Pairs| Groups], Counts, Candidates0, Candidates) :-
		pair_candidates(Pairs, Counts, Candidates0, Candidates1),
		candidate_nodes(Groups, Counts, Candidates1, Candidates).

	pair_candidates([], _, Candidates, Candidates).
	pair_candidates([_-Object| Pairs], Counts, Candidates0, Candidates) :-
		(	Object = bnode(_),
			dictionary_lookup(Object, 1, Counts),
			\+ dictionary_lookup(Object, _, Candidates0) ->
			dictionary_insert(Candidates0, Object, true, Candidates1)
		;	Candidates1 = Candidates0
		),
		pair_candidates(Pairs, Counts, Candidates1, Candidates).

	% candidates reachable from the subjects that are not candidates (this excludes cycles)
	inline_nodes(Groups0, Groups, Candidates, Inline) :-
		dictionary_new(Inline0),
		roots(Groups0, Candidates, Roots),
		reach(Roots, Groups, Candidates, Inline0, Inline).

	roots([], _, []).
	roots([Subject-_| Groups], Candidates, Roots) :-
		(	dictionary_lookup(Subject, _, Candidates) ->
			Roots = Roots1
		;	Roots = [Subject| Roots1]
		),
		roots(Groups, Candidates, Roots1).

	reach([], _, _, Inline, Inline).
	reach([Subject| Subjects], Groups, Candidates, Inline0, Inline) :-
		(	dictionary_lookup(Subject, Pairs, Groups) ->
			children(Pairs, Candidates, Inline0, Children, Inline1)
		;	Children = [],
			Inline1 = Inline0
		),
		append(Children, Subjects, Pending),
		reach(Pending, Groups, Candidates, Inline1, Inline).

	% new inlined children of a subject
	children([], _, Inline, [], Inline).
	children([_-Object| Pairs], Candidates, Inline0, Children, Inline) :-
		(	Object = bnode(_),
			dictionary_lookup(Object, _, Candidates),
			\+ dictionary_lookup(Object, _, Inline0) ->
			dictionary_insert(Inline0, Object, true, Inline1),
			Children = [Object| Children1]
		;	Inline1 = Inline0,
			Children = Children1
		),
		children(Pairs, Candidates, Inline1, Children1, Inline).

	blocks([], _, []).
	blocks([Subject-Pairs| Groups], Inline, Blocks) :-
		(	dictionary_lookup(Subject, _, Inline) ->
			Blocks = Blocks1
		;	Blocks = [block(Subject, Pairs)| Blocks1]
		),
		blocks(Groups, Inline, Blocks1).

	pretty_blocks([], _) -->
		[].
	pretty_blocks([block(Subject, Pairs)], Environment) -->
		!,
		pretty_block(Subject, Pairs, Environment).
	pretty_blocks([block(Subject, Pairs)| Blocks], Environment) -->
		pretty_block(Subject, Pairs, Environment),
		[0'\n],
		pretty_blocks(Blocks, Environment).

	pretty_block(Subject, Pairs, Environment) -->
		{Environment = env(Context, _, _, _, Counts)},
		(	{reifying_pair(Pairs, Triple, Remaining)} ->
			[0'<, 0'<, 32],
			reified_triple(Triple, Context),
			(	{Subject = bnode(_), \+ dictionary_lookup(Subject, _, Counts)} ->
				[]
			;	[32, 0'~, 32],
				ttl_term(Subject, Context)
			),
			[32, 0'>, 0'>, 32],
			predicate_object_list(Subject, Remaining, [32, 0';, 0'\n, 32, 32, 32, 32], Environment)
		;	ttl_term(Subject, Context),
			[32],
			predicate_object_list(Subject, Pairs, [32, 0';, 0'\n, 32, 32, 32, 32], Environment)
		),
		[32, 0'., 0'\n].

	% the first rdf:reifies statement of a reifier that has other statements: the reifying triple is the subject
	reifying_pair(Pairs, Triple, Remaining) :-
		append(Before, [iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies')-triple_term(Subject, Predicate, Object)| After], Pairs),
		!,
		append(Before, After, Remaining),
		Remaining \== [],
		Triple = t(Subject, Predicate, Object).

	reified_triple(t(Subject, Predicate, Object), Context) -->
		ttl_term(Subject, Context),
		[32],
		ttl_term(Predicate, Context),
		[32],
		ttl_term(Object, Context).

	% predicates are grouped in order of appearance
	predicate_object_list(Subject, Pairs, Separator, Environment) -->
		{group_keyed(Pairs, Groups)},
		predicate_groups(Groups, Subject, Separator, Environment).

	predicate_groups([Predicate-Objects], Subject, _, Environment) -->
		!,
		predicate_group(Predicate, Objects, Subject, Environment).
	predicate_groups([Predicate-Objects| Groups], Subject, Separator, Environment) -->
		predicate_group(Predicate, Objects, Subject, Environment),
		codes_text(Separator),
		predicate_groups(Groups, Subject, Separator, Environment).

	predicate_group(Predicate, Objects, Subject, Environment) -->
		{Environment = env(Context, _, _, _, _)},
		ttl_predicate(Predicate, Context),
		[32],
		objects(Objects, Subject, Predicate, Environment).

	objects([Object], Subject, Predicate, Environment) -->
		!,
		object(Object, Environment),
		annotation_text(Subject, Predicate, Object, Environment).
	objects([Object| Objects], Subject, Predicate, Environment) -->
		object(Object, Environment),
		annotation_text(Subject, Predicate, Object, Environment),
		[0',, 32],
		objects(Objects, Subject, Predicate, Environment).

	% reifiers and annotation blocks (RDF 1.2)
	annotation_text(Subject, Predicate, Object, Environment) -->
		{	Environment = env(_, _, _, Annotations, _),
			dictionary_lookup(t(Subject, Predicate, Object), Items, Annotations)
		},
		!,
		annotation_items_text(Items, Environment).
	annotation_text(_, _, _, _) -->
		[].

	annotation_items_text([], _) -->
		[].
	annotation_items_text([Item| Items], Environment) -->
		annotation_item_text(Item, Environment),
		annotation_items_text(Items, Environment).

	annotation_item_text(reifier(Reifier), Environment) -->
		{Environment = env(Context, _, _, _, _)},
		[32, 0'~, 32],
		ttl_term(Reifier, Context).
	annotation_item_text(block(Reifier), Environment) -->
		{	Environment = env(_, Groups, _, _, _),
			(	dictionary_lookup(Reifier, Pairs, Groups) ->
				true
			;	Pairs = []
			)
		},
		(	{Pairs == []} ->
			[32, 0'~]
		;	[32, 0'{, 0'|, 32],
			predicate_object_list(Reifier, Pairs, [32, 0';, 32], Environment),
			[32, 0'|, 0'}]
		).

	object(iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil'), _) -->
		!,
		[0'(, 0')].
	object(Object, Environment) -->
		{	Environment = env(_, _, Inline, _, _),
			Object = bnode(_),
			dictionary_lookup(Object, _, Inline)
		},
		!,
		inline_node(Object, Environment).
	object(Object, env(Context, _, _, _, _)) -->
		ttl_term(Object, Context).

	% a blank node written as a collection or as a property list
	inline_node(Node, Environment) -->
		{list_items(Node, Environment, Items)},
		!,
		[0'(],
		list_objects(Items, Environment),
		[32, 0')].
	inline_node(Node, Environment) -->
		{	Environment = env(_, Groups, _, _, _),
			dictionary_lookup(Node, Pairs, Groups)
		},
		!,
		[0'[, 32],
		predicate_object_list(Node, Pairs, [32, 0';, 32], Environment),
		[32, 0']].
	inline_node(_, _) -->
		[0'[, 0']].

	list_objects([], _) -->
		[].
	list_objects([Item| Items], Environment) -->
		[32],
		object(Item, Environment),
		list_objects(Items, Environment).

	% blank nodes with exactly an rdf:first and an rdf:rest statement ending with rdf:nil
	list_items(Node, Environment, [First| Items]) :-
		Environment = env(_, Groups, Inline, _, _),
		dictionary_lookup(Node, _, Inline),
		dictionary_lookup(Node, Pairs, Groups),
		list_node(Pairs, First, Rest),
		(	Rest == iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil') ->
			Items = []
		;	Rest = bnode(_),
			list_items(Rest, Environment, Items)
		).

	list_node([Predicate1-Object1, Predicate2-Object2], First, Rest) :-
		(	Predicate1 == iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'),
			Predicate2 == iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest') ->
			First = Object1,
			Rest = Object2
		;	Predicate1 == iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'),
			Predicate2 == iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'),
			First = Object2,
			Rest = Object1
		).

	codes_text([]) -->
		[].
	codes_text([Code| Codes]) -->
		[Code],
		codes_text(Codes).

:- end_object.


:- object(turtle,
	extends(turtle(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'RDF syntax using atom lexical forms.'
	]).

:- end_object.
