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


:- category(turtle_grammar).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-07,
		comment is 'Document grammar of the Turtle parser (RDF 1.1 and RDF 1.2). The importing object must also import the ``rdf_parser_common`` category. The parser is a deterministic recursive descent parser over the list of code points of the document with one or two code points of lookahead. The grammar productions that are specific to RDF 1.2 (version directives, triple terms, reifying triples, annotations, and directional language-tagged strings) are checked against the effective version.',
		remarks is [
			'Parser state' - 'The state ``s(Version, Base, Prefixes, BNodes, Out)`` is threaded through the grammar rules, where ``Version`` is the effective version (see the ``version/1`` option), ``Base`` is the current base IRI (or ``none``), ``Prefixes`` is a dictionary mapping prefixes to namespace IRIs, ``BNodes`` is the blank node scope state, and ``Out`` is the output state.',
			'Emission order' - 'Statements are emitted as soon as their last term is parsed. For nested constructs (blank node property lists, collections, reifiers, and annotations), the statements of the nested constructs are emitted before the statement that contains them, except for the ``rdf:reifies`` statements of annotations, which are emitted right after the annotated statement.',
			'Reifiers' - 'Reifying triples and annotations are expanded into explicit ``rdf:reifies`` statements whose object is a triple term.'
		]
	]).

	:- protected(parse_turtle/4).
	:- mode(parse_turtle(+list(integer), +compound, +compound, -compound), one).
	:- info(parse_turtle/4, [
		comment is 'Parses a Turtle document using the given parser configuration and output state.',
		argnames is ['Codes', 'Config', 'Out0', 'Out']
	]).

	:- uses(rdf_lexical, [
		bad//1, blank_node_label//1, iriref//1, lang_dir//2, long_string_literal//2, name_run//1,
		pn_chars/1, pn_chars_base/1, pn_chars_u/1, push_back//1, skip_to_eol//0, string_literal//2,
		hex_value/2, digit/1
	]).

	:- uses(avltree, [
		insert/4 as dictionary_insert/4, lookup/3 as dictionary_lookup/3, new/1 as dictionary_new/1
	]).

	:- uses(list, [
		append/3, memberchk/2, reverse/2
	]).

	:- protected(peek//1).
	:- mode_non_terminal(peek(-integer), one).
	:- info(peek//1, [
		comment is 'Returns the next code point without consuming it (-1 at the end of the document).',
		argnames is ['Code']
	]).

	:- protected(ws//0).
	:- mode_non_terminal(ws, one).
	:- info(ws//0, [
		comment is 'Skips white space and comments.'
	]).

	:- protected(check_version//2).
	:- mode_non_terminal(check_version(+atom, +compound), one).
	:- info(check_version//2, [
		comment is 'Checks that a syntax feature is allowed by the parser version. Throws an internal syntax error when it is not.',
		argnames is ['Feature', 'State']
	]).

	:- protected(triples//3).
	:- mode_non_terminal(triples(+compound, +compound, -compound), one).
	:- info(triples//3, [
		comment is 'Parses a triples statement (a subject followed by its predicate-object list, a blank node property list, a collection, or a reifying triple) without the terminating full stop.',
		argnames is ['Config', 'State0', 'State']
	]).

	:- protected(predicate_object_list//4).
	:- mode_non_terminal(predicate_object_list(+compound, +compound, +compound, -compound), one).
	:- info(predicate_object_list//4, [
		comment is 'Parses a non-empty predicate-object list for a subject.',
		argnames is ['Config', 'Subject', 'State0', 'State']
	]).

	:- protected(iri_term//3).
	:- mode_non_terminal(iri_term(+compound, +compound, -compound), one).
	:- info(iri_term//3, [
		comment is 'Parses an IRI reference or a prefixed name and constructs an IRI term (reporting errors at the start of the token).',
		argnames is ['Config', 'State', 'Term']
	]).

	:- protected(directive//3).
	:- mode_non_terminal(directive(+compound, +compound, -compound), zero_or_one).
	:- info(directive//3, [
		comment is 'Parses a prefix, base, or version directive (in the Turtle or SPARQL styles). Fails if the next token is not a directive.',
		argnames is ['Config', 'State0', 'State']
	]).

	:- protected(keyword//1).
	:- mode_non_terminal(keyword(+list(integer)), zero_or_one).
	:- info(keyword//1, [
		comment is 'Parses a case-insensitive keyword (given as a list of uppercase code points) followed by white space, a less-than sign, or a quote.',
		argnames is ['Word']
	]).

	:- private(iri_token//3).
	:- mode_non_terminal(iri_token(+compound, +compound, -compound), one).
	:- info(iri_token//3, [
		comment is 'Parses an IRI reference or a prefixed name and constructs an IRI term.',
		argnames is ['Config', 'State', 'Term']
	]).

	:- protected(bnode_node//4).
	:- mode_non_terminal(bnode_node(+compound, +compound, -compound, -compound), one).
	:- info(bnode_node//4, [
		comment is 'Parses a blank node label and constructs a blank node term, updating the blank node scope state.',
		argnames is ['Config', 'State0', 'State', 'Term']
	]).

	:- private(string_object//3).
	:- mode_non_terminal(string_object(+compound, +compound, -compound), one).
	:- info(string_object//3, [
		comment is 'Parses a string and its optional language tag or datatype and constructs a literal term.',
		argnames is ['Config', 'State', 'Literal']
	]).

	:- private(numeric_literal//2).
	:- mode_non_terminal(numeric_literal(+compound, -compound), one).
	:- info(numeric_literal//2, [
		comment is 'Parses a number and constructs a literal term.',
		argnames is ['Config', 'Literal']
	]).

	:- private(boolean_literal//2).
	:- mode_non_terminal(boolean_literal(+compound, -compound), zero_or_one).
	:- info(boolean_literal//2, [
		comment is 'Parses a boolean and constructs a literal term. Fails if the next token is not a boolean.',
		argnames is ['Config', 'Literal']
	]).

	parse_turtle(Codes, Config, Out0, Out) :-
		Config = config(Version, Base, _, _, _, _),
		::new_bnode_state(BN),
		dictionary_new(Prefixes),
		(	Version == auto ->
			Out1 = Out0
		;	::emit_version(Version, Out0, Out1)
		),
		(	phrase(document(Config, s(Version, Base, Prefixes, BN, Out1), s(_, _, _, _, Out)), Codes) ->
			true
		;	throw(rdf_syntax_error('syntax error', Codes))
		).

	% auxiliary non-terminals

	% the next code point (or -1 at the end of the document) without consuming it
	peek(Code) -->
		call(lookahead(Code)).

	lookahead(Code, [Code| Codes], [Code| Codes]).
	lookahead(-1, [], []).

	ws -->
		[Code],
		{Code == 32 ; Code == 9 ; Code == 10 ; Code == 13},
		!,
		ws.
	ws -->
		[0'#],
		!,
		skip_to_eol,
		ws.
	ws -->
		[].

	check_version(Feature, State) -->
		call(version_check(Feature, State)).

	version_check(Feature, s(Version, _, _, _, _), Rest, Rest) :-
		(	Version == auto ->
			true
		;	Version == '1.2' ->
			true
		;	Feature == dir_lang,
			Version == '1.2-basic' ->
			true
		;	feature_message(Feature, Version, Message),
			throw(rdf_syntax_error(Message, Rest))
		).

	feature_message(dir_lang, _, 'directional language-tagged strings require RDF 1.2').
	feature_message(triple_term, '1.1', 'triple terms require RDF 1.2').
	feature_message(triple_term, '1.2-basic', 'triple terms are not allowed in RDF 1.2 basic').
	feature_message(reifier, '1.1', 'reifiers and annotations require RDF 1.2').
	feature_message(reifier, '1.2-basic', 'reifiers and annotations are not allowed in RDF 1.2 basic').

	% document

	document(Config, State0, State) -->
		ws,
		(	eos ->
			{State = State0}
		;	statement(Config, State0, State1),
			document(Config, State1, State)
		).

	statement(Config, State0, State) -->
		(	directive(Config, State0, State1) ->
			{State = State1}
		;	triples(Config, State0, State1),
			ws,
			(	[0'.] ->
				{State = State1}
			;	bad('expected a full stop')
			)
		).

	% directives

	directive(Config, State0, State) -->
		[0'@],
		!,
		(	[0'p, 0'r, 0'e, 0'f, 0'i, 0'x] ->
			prefix_directive(Config, State0, State)
		;	[0'b, 0'a, 0's, 0'e] ->
			base_directive(Config, State0, State)
		;	[0'v, 0'e, 0'r, 0's, 0'i, 0'o, 0'n] ->
			version_directive(Config, State0, State)
		;	bad('invalid directive')
		),
		ws,
		(	[0'.] ->
			[]
		;	bad('expected a full stop')
		).
	directive(Config, State0, State) -->
		keyword([0'P, 0'R, 0'E, 0'F, 0'I, 0'X]),
		!,
		prefix_directive(Config, State0, State).
	directive(Config, State0, State) -->
		keyword([0'B, 0'A, 0'S, 0'E]),
		!,
		base_directive(Config, State0, State).
	directive(Config, State0, State) -->
		keyword([0'V, 0'E, 0'R, 0'S, 0'I, 0'O, 0'N]),
		!,
		version_directive(Config, State0, State).

	% case-insensitive keyword followed by white space, a less-than sign, or a quote
	keyword(Word) -->
		keyword_(Word),
		peek(Code),
		{Code == 32 ; Code == 9 ; Code == 10 ; Code == 13 ; Code == 0'< ; Code == 0'" ; Code == 39},
		!.

	keyword_([]) -->
		[].
	keyword_([Letter| Letters]) -->
		[Code],
		{upcase(Code, Letter)},
		keyword_(Letters).

	upcase(Code, Upcase) :-
		(	Code >= 0'a, Code =< 0'z ->
			Upcase is Code - 32
		;	Upcase = Code
		).

	prefix_directive(Config, s(Version, Base, Prefixes0, BN, Out0), s(Version, Base, Prefixes, BN, Out)) -->
		ws,
		prefix_name(Prefix),
		ws,
		iriref(Reference),
		call(resolve_iri(Reference, Config, Base, iri(Namespace))),
		{	dictionary_insert(Prefixes0, Prefix, Namespace, Prefixes),
			::emit_prefix(Prefix, Namespace, Out0, Out)
		}.

	base_directive(Config, s(Version, Base0, Prefixes, BN, Out0), s(Version, Base, Prefixes, BN, Out)) -->
		ws,
		iriref(Reference),
		call(resolve_iri(Reference, Config, Base0, iri(Base))),
		{::emit_base(Base, Out0, Out)}.

	version_directive(Config, s(Version0, Base, Prefixes, BN, Out0), s(Version, Base, Prefixes, BN, Out)) -->
		ws,
		(	[0'"] ->
			string_literal(0'", Label)
		;	[0'\'] ->
			string_literal(39, Label)
		;	bad('invalid version directive')
		),
		(	{memberchk(Label, ['1.1', '1.2', '1.2-basic'])} ->
			{	Config = config(ConfigVersion, _, _, _, _, _),
				(	ConfigVersion == auto ->
					Version = Label
				;	Version = Version0
				),
				::emit_version(Label, Out0, Out)
			}
		;	bad('unsupported RDF version')
		).

	prefix_name(Prefix) -->
		(	pn_prefix(Codes) ->
			{atom_codes(Prefix, Codes)}
		;	{Prefix = ''}
		),
		(	[0':] ->
			[]
		;	bad('expected a colon in a prefix declaration')
		).

	% IRIs

	resolve_iri(Reference, config(_, _, _, _, ValidateIRIs, _), Base, Term, Rest, Rest) :-
		(	ValidateIRIs == false ->
			(	Base \== none,
				catch(iri(atom)::resolve(Base, Reference, Resolved), _, fail) ->
				Term = iri(Resolved)
			;	Term = iri(Reference)
			)
		;	iri(atom)::valid(Reference) ->
			Term = iri(Reference)
		;	Base \== none,
			iri(atom)::resolve(Base, Reference, Resolved) ->
			Term = iri(Resolved)
		;	throw(rdf_syntax_error('invalid IRI', Rest))
		).

	iri_term(Config, State, Term) -->
		::token(iri_token(Config, State, Term)).

	iri_token(Config, State, Term) -->
		peek(Code),
		iri_term(Code, Config, State, Term).

	bnode_node(Config, State0, State, Term) -->
		blank_node_label(Label),
		{::labeled_bnode(Label, Config, State0, State, Term)}.

	iri_term(0'<, Config, s(_, Base, _, _, _), Term) -->
		!,
		iriref(Reference),
		call(resolve_iri(Reference, Config, Base, Term)).
	iri_term(_, Config, s(_, _, Prefixes, _, _), Term) -->
		prefixed_name(Prefix, Local),
		call(expand_name(Prefix, Local, Config, Prefixes, Term)).

	expand_name(Prefix, Local, Config, Prefixes, Term, Rest, Rest) :-
		(	dictionary_lookup(Prefix, Namespace, Prefixes) ->
			atom_codes(Namespace, NamespaceCodes),
			append(NamespaceCodes, Local, Codes),
			atom_codes(IRI, Codes),
			::make_iri(IRI, Config, Term, Rest, Rest)
		;	throw(rdf_syntax_error('undefined prefix', Rest))
		).

	% prefixed names: the prefix is an atom and the local name a list of code points (with the escapes resolved)
	prefixed_name(Prefix, Local) -->
		(	pn_prefix(Codes) ->
			{atom_codes(Prefix, Codes)}
		;	{Prefix = ''}
		),
		(	[0':] ->
			pn_local(Local)
		;	bad('expected a prefixed name')
		).

	% PN_PREFIX: trailing full stops are not part of the prefix
	pn_prefix([Code| Codes]) -->
		peek(Code),
		{pn_chars_base(Code)},
		[Code],
		name_run(Codes0),
		{trailing_dots(Codes0, Codes, Dots)},
		push_back(Dots).

	% PN_LOCAL: a possibly empty list of code points; trailing full stops are not part of the local name
	pn_local(Codes) -->
		peek(Code),
		{local_start(Code)},
		!,
		local_items(Items0),
		{trailing_plain_dots(Items0, Items, Dots)},
		push_back(Dots),
		{local_codes(Items, Codes)}.
	pn_local([]) -->
		[].

	local_start(Code) :-
		(	pn_chars_u(Code) ->
			true
		;	Code == 58 ->
			true
		;	digit(Code) ->
			true
		;	Code == 37 ->
			true
		;	Code == 92
		).

	local_items([Item| Items]) -->
		local_item(Item),
		!,
		local_items(Items).
	local_items([]) -->
		[].

	% items are plain code points, percent-encoded sequences (kept as is), or escaped code points
	local_item(percent(High, Low)) -->
		[37, High, Low],
		{hex_value(High, _), hex_value(Low, _)},
		!.
	local_item(escaped(Code)) -->
		[92, Code],
		{local_escape(Code)},
		!.
	local_item(Code) -->
		[Code],
		{	pn_chars(Code)
		;	Code == 46
		;	Code == 58
		},
		!.

	local_escape(Code) :-
		memberchk(Code, [0'_, 0'~, 0'., 0'-, 0'!, 0'$, 0'&, 39, 0'(, 0'), 0'*, 0'+, 0',, 0';, 0'=, 0'/, 0'?, 0'#, 0'@, 0'%]).

	trailing_plain_dots(Items0, Items, Dots) :-
		reverse(Items0, Reversed0),
		leading_plain_dots(Reversed0, Dots, Reversed),
		reverse(Reversed, Items).

	leading_plain_dots([Item| Items0], [46| Dots], Items) :-
		Item == 46,
		!,
		leading_plain_dots(Items0, Dots, Items).
	leading_plain_dots(Items, [], Items).

	local_codes([], []).
	local_codes([Item| Items], Codes) :-
		(	Item = percent(High, Low) ->
			Codes = [37, High, Low| Codes1]
		;	Item = escaped(Code) ->
			Codes = [Code| Codes1]
		;	Codes = [Item| Codes1]
		),
		local_codes(Items, Codes1).

	trailing_dots(Codes0, Codes, Dots) :-
		reverse(Codes0, Reversed0),
		leading_plain_dots(Reversed0, Dots, Reversed),
		reverse(Reversed, Codes).

	% triples

	triples(Config, State0, State) -->
		peek(Code),
		triples(Code, Config, State0, State).

	triples(0'[, Config, State0, State) -->
		!,
		[0'[],
		ws,
		{::fresh_bnode(Config, State0, State1, Subject)},
		(	[0']] ->
			ws,
			predicate_object_list(Config, Subject, State1, State)
		;	predicate_object_list(Config, Subject, State1, State2),
			ws,
			(	[0']] ->
				[]
			;	bad('expected a right square bracket')
			),
			ws,
			optional_predicate_object_list(Config, Subject, State2, State)
		).
	triples(0'(, Config, State0, State) -->
		!,
		collection(Config, State0, State1, Subject),
		ws,
		predicate_object_list(Config, Subject, State1, State).
	triples(0'<, Config, State0, State) -->
		!,
		(	[0'<, 0'<, 0'(] ->
			bad('a triple term cannot be a subject')
		;	[0'<, 0'<] ->
			check_version(reifier, State0),
			reified_triple(Config, State0, State1, Subject),
			ws,
			optional_predicate_object_list(Config, Subject, State1, State)
		;	iri_term(Config, State0, Subject),
			ws,
			predicate_object_list(Config, Subject, State0, State)
		).
	triples(Code, Config, State0, State) -->
		(	{Code == 0'_} ->
			::token(bnode_node(Config, State0, State1, Subject))
		;	iri_term(Config, State0, Subject),
			{State1 = State0}
		),
		ws,
		predicate_object_list(Config, Subject, State1, State).

	optional_predicate_object_list(Config, Subject, State0, State) -->
		peek(Code),
		(	{Code == 46 ; Code == 93 ; Code == 124 ; Code == 125 ; Code == -1} ->
			{State = State0}
		;	predicate_object_list(Config, Subject, State0, State)
		).

	predicate_object_list(Config, Subject, State0, State) -->
		verb(Config, State0, Predicate),
		ws,
		object_list(Config, Subject, Predicate, State0, State1),
		predicate_object_list_rest(Config, Subject, State1, State).

	predicate_object_list_rest(Config, Subject, State0, State) -->
		ws,
		(	[0';] ->
			ws,
			skip_semicolons,
			peek(Code),
			(	{Code == 46 ; Code == 93 ; Code == 124 ; Code == 125 ; Code == -1} ->
				{State = State0}
			;	predicate_object_list(Config, Subject, State0, State)
			)
		;	{State = State0}
		).

	skip_semicolons -->
		[0';],
		!,
		ws,
		skip_semicolons.
	skip_semicolons -->
		[].

	verb(Config, State, Predicate) -->
		(	call(keyword_a) ->
			[0'a],
			{Predicate = iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type')}
		;	iri_term(Config, State, Predicate)
		).

	% the letter a not followed by a code point that can continue a name
	keyword_a([97, Code| Codes], [97, Code| Codes]) :-
		!,
		\+ pn_chars(Code),
		Code \== 58,
		(	Code == 46 ->
			\+ name_continues(Codes)
		;	true
		).
	keyword_a([97], [97]).

	% a name can contain full stops if followed by a code point that can be part of a name
	name_continues([Code| _]) :-
		(	pn_chars(Code)
		;	Code == 58
		),
		!.

	object_list(Config, Subject, Predicate, State0, State) -->
		object(Config, State0, State1, Object),
		{emit_triple(t(Subject, Predicate, Object), State1, State2)},
		annotations(Config, t(Subject, Predicate, Object), State2, State3),
		ws,
		(	[0',] ->
			ws,
			object_list(Config, Subject, Predicate, State3, State)
		;	{State = State3}
		).

	% annotations (RDF 1.2): reifiers and annotation blocks
	annotations(Config, Triple, State0, State) -->
		ws,
		peek(Code),
		(	{Code == 0'~} ->
			[0'~],
			check_version(reifier, State0),
			ws,
			optional_reifier(Config, State0, State1, Reifier),
			{emit_reifies(Reifier, Triple, State1, State2)},
			annotations_after_reifier(Config, Triple, Reifier, State2, State)
		;	{Code == 0'{} ->
			(	[0'{, 0'|] ->
				[]
			;	bad('expected {|')
			),
			check_version(reifier, State0),
			{::fresh_bnode(Config, State0, State1, Reifier)},
			{emit_reifies(Reifier, Triple, State1, State2)},
			annotation_block(Config, Reifier, State2, State3),
			annotations(Config, Triple, State3, State)
		;	{State = State0}
		).

	annotations_after_reifier(Config, Triple, Reifier, State0, State) -->
		ws,
		(	[0'{, 0'|] ->
			annotation_block(Config, Reifier, State0, State1),
			annotations(Config, Triple, State1, State)
		;	annotations(Config, Triple, State0, State)
		).

	annotation_block(Config, Reifier, State0, State) -->
		ws,
		predicate_object_list(Config, Reifier, State0, State1),
		ws,
		(	[0'|, 0'}] ->
			{State = State1}
		;	bad('expected |}')
		).

	% the reifier term after a tilde: an IRI, a blank node, or a fresh blank node
	optional_reifier(Config, State0, State, Reifier) -->
		peek(Code),
		(	{Code == 0'_ ; Code == 0'[} ->
			blank_node(Config, State0, State, Reifier)
		;	{Code == 0'< ; Code == 58 ; pn_chars_base(Code)} ->
			{State = State0},
			iri_term(Config, State0, Reifier)
		;	{::fresh_bnode(Config, State0, State, Reifier)}
		).

	emit_reifies(Reifier, t(Subject, Predicate, Object), State0, State) :-
		emit_triple(t(Reifier, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(Subject, Predicate, Object)), State0, State).

	emit_triple(Triple, s(Version, Base, Prefixes, BN, Out0), s(Version, Base, Prefixes, BN, Out)) :-
		::emit_statement(Triple, Out0, Out).

	% objects

	object(Config, State0, State, Object) -->
		peek(Code),
		object(Code, Config, State0, State, Object).

	object(0'<, Config, State0, State, Object) -->
		!,
		(	[0'<, 0'<, 0'(] ->
			check_version(triple_term, State0),
			triple_term(Config, State0, State, Object)
		;	[0'<, 0'<] ->
			check_version(reifier, State0),
			reified_triple(Config, State0, State, Object)
		;	{State = State0},
			iri_term(Config, State0, Object)
		).
	object(0'_, Config, State0, State, Object) -->
		!,
		::token(bnode_node(Config, State0, State, Object)).
	object(0'[, Config, State0, State, Object) -->
		!,
		[0'[],
		ws,
		{::fresh_bnode(Config, State0, State1, Object)},
		(	[0']] ->
			{State = State1}
		;	predicate_object_list(Config, Object, State1, State2),
			ws,
			(	[0']] ->
				{State = State2}
			;	bad('expected a right square bracket')
			)
		).
	object(0'(, Config, State0, State, Object) -->
		!,
		collection(Config, State0, State, Object).
	object(Code, Config, State0, State, Object) -->
		{State = State0},
		simple_object(Code, Config, State0, Object).

	% IRIs and literals
	simple_object(Code, Config, State, Object) -->
		(	{Code == 34 ; Code == 39} ->
			::token(string_object(Config, State, Object))
		;	{digit(Code) ; Code == 0'+ ; Code == 0'- ; Code == 46} ->
			::token(numeric_literal(Config, Object))
		;	::token(boolean_literal(Config, Object)) ->
			[]
		;	iri_term(Config, State, Object)
		).

	% literals

	string_object(Config, State, Literal) -->
		string_form(Lexical),
		ws,
		(	peek(0'@) ->
			lang_dir(Tag, Direction),
			(	{Direction == none} ->
				::make_lang_literal(Lexical, Tag, Config, Literal)
			;	check_version(dir_lang, State),
				::make_dir_lang_literal(Lexical, Tag, Direction, Config, Literal)
			)
		;	[0'^, 0'^] ->
			ws,
			iri_term(Config, State, iri(Datatype)),
			::make_literal(Lexical, Datatype, Config, Literal)
		;	::make_literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string', Config, Literal)
		).

	string_form(Lexical) -->
		(	[0'", 0'", 0'"] ->
			long_string_literal(34, Lexical)
		;	[0'\', 0'\', 0'\'] ->
			long_string_literal(39, Lexical)
		;	[0'"] ->
			string_literal(34, Lexical)
		;	[0'\'],
			string_literal(39, Lexical)
		).

	boolean_literal(Config, Literal) -->
		(	[0't, 0'r, 0'u, 0'e] ->
			{Lexical = true}
		;	[0'f, 0'a, 0'l, 0's, 0'e],
			{Lexical = false}
		),
		peek_boundary,
		::make_literal(Lexical, 'http://www.w3.org/2001/XMLSchema#boolean', Config, Literal).

	% the end of a keyword: a code point that cannot continue a name
	peek_boundary -->
		peek(Code),
		{Code == -1 ; \+ pn_chars(Code), Code \== 58, Code \== 37, Code \== 92},
		!.

	numeric_literal(Config, Literal) -->
		number_codes(Codes, Datatype),
		{atom_codes(Lexical, Codes)},
		::make_literal(Lexical, Datatype, Config, Literal).

	% INTEGER, DECIMAL, or DOUBLE
	number_codes(Codes, Datatype) -->
		sign(Sign),
		(	[0'.] ->
			digits1(Fraction),
			exponent(Exponent),
			{	append(Sign, [46| Fraction], Codes0),
				number_type(Exponent, Datatype),
				append(Codes0, Exponent, Codes)
			}
		;	digits1(Integer),
			number_tail(Integer, Tail, Datatype),
			{append(Sign, Integer, Codes0), append(Codes0, Tail, Codes)}
		),
		!.
	number_codes(_, _) -->
		bad('invalid number').

	number_type(Exponent, Datatype) :-
		(	Exponent == [] ->
			Datatype = 'http://www.w3.org/2001/XMLSchema#decimal'
		;	Datatype = 'http://www.w3.org/2001/XMLSchema#double'
		).

	% after the integer part: a fraction (a full stop followed by digits), an exponent, or nothing
	number_tail(_, Tail, Datatype) -->
		call(dot_digit),
		!,
		[0'.],
		digits1(Fraction),
		exponent(Exponent),
		{	number_type(Exponent, Datatype),
			append([46| Fraction], Exponent, Tail)
		}.
	number_tail(_, Tail, 'http://www.w3.org/2001/XMLSchema#double') -->
		[0'.],
		exponent(Exponent),
		{Exponent \== []},
		!,
		{Tail = [46| Exponent]}.
	number_tail(_, Exponent, 'http://www.w3.org/2001/XMLSchema#double') -->
		exponent(Exponent),
		{Exponent \== []},
		!.
	number_tail(_, [], 'http://www.w3.org/2001/XMLSchema#integer') -->
		[].

	dot_digit([46, Code| Codes], [46, Code| Codes]) :-
		digit(Code).

	sign(Sign) -->
		(	[0'+] ->
			{Sign = [0'+]}
		;	[0'-] ->
			{Sign = [0'-]}
		;	{Sign = []}
		).

	digits1([Code| Codes]) -->
		[Code],
		{digit(Code)},
		digits(Codes).

	digits([Code| Codes]) -->
		[Code],
		{digit(Code)},
		!,
		digits(Codes).
	digits([]) -->
		[].

	exponent(Codes) -->
		[Letter],
		{Letter == 0'e ; Letter == 0'E},
		sign(Sign),
		digits1(Digits),
		!,
		{append([Letter| Sign], Digits, Codes)}.
	exponent([]) -->
		[].

	% collections

	collection(Config, State0, State, Head) -->
		[0'(],
		ws,
		(	[0')] ->
			{State = State0, Head = iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil')}
		;	collection_items(Config, none, State0, State, Head)
		).

	collection_items(Config, Previous, State0, State, Head) -->
		object(Config, State0, State1, Object),
		{	::fresh_bnode(Config, State1, State2, Node),
			(	Previous == none ->
				State3 = State2,
				Head = Node
			;	emit_triple(t(Previous, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), Node), State2, State3)
			),
			emit_triple(t(Node, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), Object), State3, State4)
		},
		ws,
		(	[0')] ->
			{emit_triple(t(Node, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil')), State4, State)}
		;	collection_items(Config, Node, State4, State, Head)
		).

	% triple terms and reifying triples (RDF 1.2); the code points <<( have been consumed
	triple_term(Config, State0, State, Term) -->
		ws,
		tt_node(Config, State0, State1, Subject),
		ws,
		verb(Config, State1, Predicate),
		ws,
		tt_object(Config, State1, State, Object),
		ws,
		(	[0'), 0'>, 0'>] ->
			[]
		;	bad('expected )>>')
		),
		::make_triple_term(Subject, Predicate, Object, Term).

	% IRI or blank node
	tt_node(Config, State0, State, Node) -->
		peek(Code),
		(	{Code == 0'_ ; Code == 0'[} ->
			blank_node(Config, State0, State, Node)
		;	{State = State0},
			iri_term(Config, State0, Node)
		).

	tt_object(Config, State0, State, Object) -->
		peek(Code),
		(	{Code == 0'_ ; Code == 0'[} ->
			blank_node(Config, State0, State, Object)
		;	[0'<, 0'<, 0'(] ->
			triple_term(Config, State0, State, Object)
		;	{State = State0},
			simple_object(Code, Config, State0, Object)
		).

	% a labeled blank node or an anonymous blank node (a fresh blank node)
	blank_node(Config, State0, State, Node) -->
		peek(Code),
		(	{Code == 0'_} ->
			::token(bnode_node(Config, State0, State, Node))
		;	[0'[],
			ws,
			(	[0']] ->
				{::fresh_bnode(Config, State0, State, Node)}
			;	bad('expected a right square bracket')
			)
		).

	rt_subject(Config, State0, State, Subject) -->
		peek(Code),
		(	{Code == 0'_ ; Code == 0'[} ->
			blank_node(Config, State0, State, Subject)
		;	[0'<, 0'<] ->
			check_version(reifier, State0),
			reified_triple(Config, State0, State, Subject)
		;	{State = State0},
			iri_term(Config, State0, Subject)
		).

	rt_object(Config, State0, State, Object) -->
		peek(Code),
		(	{Code == 0'_ ; Code == 0'[} ->
			blank_node(Config, State0, State, Object)
		;	[0'<, 0'<, 0'(] ->
			check_version(triple_term, State0),
			triple_term(Config, State0, State, Object)
		;	[0'<, 0'<] ->
			check_version(reifier, State0),
			reified_triple(Config, State0, State, Object)
		;	{State = State0},
			simple_object(Code, Config, State0, Object)
		).

	% the node produced by a reifying triple is its reifier; the code points << have been consumed
	reified_triple(Config, State0, State, Reifier) -->
		ws,
		rt_subject(Config, State0, State1, Subject),
		ws,
		verb(Config, State1, Predicate),
		ws,
		rt_object(Config, State1, State2, Object),
		ws,
		(	[0'~] ->
			ws,
			optional_reifier(Config, State2, State3, Reifier)
		;	{::fresh_bnode(Config, State2, State3, Reifier)}
		),
		ws,
		(	[0'>, 0'>] ->
			[]
		;	bad('expected >>')
		),
		{emit_reifies(Reifier, t(Subject, Predicate, Object), State3, State)}.

:- end_category.
