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


:- object(rdf_xml_reader).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'Namespace-aware reader for the subset of XML 1.0 required by RDF/XML documents. Documents are lists of code points and are read into a tree of elements, with every name expanded using the in-scope namespace declarations.',
		remarks is [
			'Tree' - 'The document is returned as ``document(Root)`` where elements are ``e(Prefix, Local, Namespace, Attributes, InScope, Children, Start)`` terms, attributes are ``a(Prefix, Local, Namespace, Value)`` terms (with the namespace declarations removed), ``InScope`` is a list of ``Prefix-Namespace`` pairs (the default namespace uses the empty atom as the prefix), and ``Start`` is the list of code points where the start tag of the element begins (used for reporting positions). Children are ``text(Codes)``, ``comment(Codes)``, ``pi(Target, Codes)``, and element terms. CDATA sections are returned as text.',
			'Supported XML' - 'XML declaration (UTF-8 or US-ASCII encodings only), elements, attributes, character data, character references, predefined entities, CDATA sections, comments, processing instructions, and a DOCTYPE declaration whose internal subset can declare general internal entities. Other declarations in the internal subset are skipped. External entities and parameter entities are not supported. Line breaks are normalized.',
			'Entity expansion' - 'The number of entity expansions is limited by the ``MaxExpansions`` argument of the ``read/3`` predicate. Entities are expanded as if their replacement text was found in the document, which means that the positions reported for errors found after an entity expansion are not accurate.',
			'Errors' - 'Syntax errors are reported by throwing ``rdf_syntax_error(Message, Rest)`` exceptions where ``Rest`` is the list of code points where the error was detected.'
		]
	]).

	:- public(read/3).
	:- mode(read(+list(integer), +integer, -compound), one_or_error).
	:- info(read/3, [
		comment is 'Reads an XML document given as a list of code points. Syntax errors are reported by throwing internal ``rdf_syntax_error(Message, Rest)`` exceptions, which the RDF parsers convert to ``syntax_error(rdf(Line, Column, Message))`` errors.',
		argnames is ['Codes', 'MaxExpansions', 'Document'],
		exceptions is []
	]).

	:- uses(list, [
		append/3, member/2, memberchk/2, msort/2
	]).

	:- uses(rdf_lexical, [
		pn_chars/1, pn_chars_u/1, hex_value/2
	]).

	read(Codes0, Max, document(Root)) :-
		xml_declaration(Codes0, Codes1),
		misc(Codes1, Codes2),
		(	doctype(Codes2, Entities, Codes3) ->
			true
		;	Entities = [],
			Codes3 = Codes2
		),
		misc(Codes3, Codes4),
		(	Codes4 = [0'<, Code| _],
			name_start(Code) ->
			true
		;	throw(rdf_syntax_error('missing root element', Codes4))
		),
		element(Codes4, [], ctx(Entities, Max), 0, _, Root, Codes5),
		misc(Codes5, Codes6),
		(	Codes6 == [] ->
			true
		;	throw(rdf_syntax_error('unexpected content after the root element', Codes6))
		).

	% prolog

	xml_declaration(Codes0, Codes) :-
		(	Codes0 = [0'<, 0'?, 0'x, 0'm, 0'l, Space| Codes1],
			space(Space) ->
			declaration_attributes(Codes1, Attributes, Codes2),
			(	Codes2 = [0'?, 0'>| Codes] ->
				check_xml_declaration(Attributes, Codes0)
			;	throw(rdf_syntax_error('invalid XML declaration', Codes2))
			)
		;	Codes = Codes0
		).

	declaration_attributes(Codes0, Attributes, Codes) :-
		skip_spaces(Codes0, Codes1),
		(	Codes1 = [Code| _],
			name_start(Code) ->
			name_codes(Codes1, NameCodes, Codes2),
			skip_spaces(Codes2, Codes3),
			(	Codes3 = [0'=| Codes4] ->
				skip_spaces(Codes4, Codes5)
			;	throw(rdf_syntax_error('invalid XML declaration', Codes3))
			),
			(	Codes5 = [Quote| Codes6],
				quote(Quote) ->
				quoted_codes(Codes6, Quote, ValueCodes, Codes7)
			;	throw(rdf_syntax_error('invalid XML declaration', Codes5))
			),
			xml_atom_codes(Name, NameCodes),
			xml_atom_codes(Value, ValueCodes),
			Attributes = [Name-Value| Attributes1],
			declaration_attributes(Codes7, Attributes1, Codes)
		;	Attributes = [],
			Codes = Codes1
		).

	% the codes up to the closing quote
	quoted_codes([], _, _, _) :-
		throw(rdf_syntax_error('unterminated quoted string', [])).
	quoted_codes([Code| Codes0], Quote, Codes, Rest) :-
		(	Code == Quote ->
			Codes = [],
			Rest = Codes0
		;	Codes = [Code| Codes1],
			quoted_codes(Codes0, Quote, Codes1, Rest)
		).

	check_xml_declaration(Attributes, Start) :-
		(	memberchk(version-Version, Attributes),
			xml_version(Version) ->
			true
		;	throw(rdf_syntax_error('unsupported XML version', Start))
		),
		(	member(encoding-Encoding, Attributes) ->
			xml_atom_codes(Encoding, Codes),
			lowercase(Codes, Lowercase),
			xml_atom_codes(Name, Lowercase),
			(	supported_encoding(Name) ->
				true
			;	throw(rdf_syntax_error('unsupported XML encoding', Start))
			)
		;	true
		).

	xml_version('1.0').
	xml_version('1.1').

	supported_encoding('utf-8').
	supported_encoding('us-ascii').

	lowercase([], []).
	lowercase([Code| Codes], [Lower| Lowers]) :-
		(	Code >= 0'A,
			Code =< 0'Z ->
			Lower is Code + 32
		;	Lower = Code
		),
		lowercase(Codes, Lowers).

	% comments, processing instructions, and white space outside of the root element
	misc(Codes0, Codes) :-
		skip_spaces(Codes0, Codes1),
		(	Codes1 = [0'<, 0'!, 0'-, 0'-| Codes2] ->
			comment_body(Codes2, _, Codes3),
			misc(Codes3, Codes)
		;	Codes1 = [0'<, 0'?| Codes2] ->
			pi_body(Codes2, Codes1, _, _, Codes3),
			misc(Codes3, Codes)
		;	Codes = Codes1
		).

	% DOCTYPE declaration; only general internal entities are recorded
	doctype(Codes0, Entities, Codes) :-
		Codes0 = [0'<, 0'!, 0'D, 0'O, 0'C, 0'T, 0'Y, 0'P, 0'E| Codes1],
		required_spaces(Codes1, Codes2),
		(	Codes2 = [Code| _],
			name_start(Code) ->
			name_codes(Codes2, _, Codes3)
		;	throw(rdf_syntax_error('invalid DOCTYPE declaration', Codes2))
		),
		skip_spaces(Codes3, Codes4),
		external_id(Codes4, Codes5),
		skip_spaces(Codes5, Codes6),
		(	Codes6 = [0'[| Codes7] ->
			internal_subset(Codes7, [], Entities, Codes8),
			skip_spaces(Codes8, Codes9)
		;	Entities = [],
			Codes9 = Codes6
		),
		(	Codes9 = [0'>| Codes] ->
			true
		;	throw(rdf_syntax_error('invalid DOCTYPE declaration', Codes9))
		).

	external_id(Codes0, Codes) :-
		(	Codes0 = [0'S, 0'Y, 0'S, 0'T, 0'E, 0'M| Codes1] ->
			required_spaces(Codes1, Codes2),
			literal_string(Codes2, Codes)
		;	Codes0 = [0'P, 0'U, 0'B, 0'L, 0'I, 0'C| Codes1] ->
			required_spaces(Codes1, Codes2),
			literal_string(Codes2, Codes3),
			required_spaces(Codes3, Codes4),
			literal_string(Codes4, Codes)
		;	Codes = Codes0
		).

	literal_string(Codes0, Codes) :-
		(	Codes0 = [Quote| Codes1],
			quote(Quote) ->
			quoted_codes(Codes1, Quote, _, Codes)
		;	throw(rdf_syntax_error('invalid DOCTYPE declaration', Codes0))
		).

	internal_subset(Codes0, Entities0, Entities, Codes) :-
		skip_spaces(Codes0, Codes1),
		(	Codes1 = [0']| Codes2] ->
			Entities = Entities0,
			Codes = Codes2
		;	Codes1 = [0'<, 0'!, 0'-, 0'-| Codes2] ->
			comment_body(Codes2, _, Codes3),
			internal_subset(Codes3, Entities0, Entities, Codes)
		;	Codes1 = [0'<, 0'?| Codes2] ->
			pi_body(Codes2, Codes1, _, _, Codes3),
			internal_subset(Codes3, Entities0, Entities, Codes)
		;	Codes1 = [0'<, 0'!, 0'E, 0'N, 0'T, 0'I, 0'T, 0'Y| Codes2] ->
			entity_declaration(Codes2, Entities0, Entities1, Codes3),
			internal_subset(Codes3, Entities1, Entities, Codes)
		;	Codes1 = [0'<, 0'!, Code| _],
			name_start(Code) ->
			Codes1 = [_, _| Codes2],
			name_codes(Codes2, KeywordCodes, Codes3),
			xml_atom_codes(Keyword, KeywordCodes),
			(	skipped_declaration(Keyword) ->
				skip_declaration(Codes3, Codes4),
				internal_subset(Codes4, Entities0, Entities, Codes)
			;	throw(rdf_syntax_error('invalid declaration in the DOCTYPE internal subset', Codes1))
			)
		;	Codes1 = [0'%| Codes2] ->
			skip_reference(Codes2, Codes3),
			internal_subset(Codes3, Entities0, Entities, Codes)
		;	throw(rdf_syntax_error('invalid DOCTYPE internal subset', Codes1))
		).

	skipped_declaration('ELEMENT').
	skipped_declaration('ATTLIST').
	skipped_declaration('NOTATION').

	% parameter entity reference in the internal subset
	skip_reference(Codes0, Codes) :-
		name_codes(Codes0, _, Codes1),
		(	Codes1 = [0';| Codes] ->
			true
		;	throw(rdf_syntax_error('invalid parameter entity reference', Codes0))
		).

	% skips the rest of a markup declaration taking quoted strings into account
	skip_declaration([], _) :-
		throw(rdf_syntax_error('unterminated declaration', [])).
	skip_declaration([Code| Codes0], Codes) :-
		(	Code == 0'> ->
			Codes = Codes0
		;	quote(Code) ->
			quoted_codes(Codes0, Code, _, Codes1),
			skip_declaration(Codes1, Codes)
		;	skip_declaration(Codes0, Codes)
		).

	entity_declaration(Codes0, Entities0, Entities, Codes) :-
		required_spaces(Codes0, Codes1),
		(	Codes1 = [0'%| Codes2] ->
			skip_declaration(Codes2, Codes),
			Entities = Entities0
		;	Codes1 = [Code| _],
			name_start(Code) ->
			name_codes(Codes1, NameCodes, Codes2),
			xml_atom_codes(Name, NameCodes),
			required_spaces(Codes2, Codes3),
			(	Codes3 = [Quote| Codes4],
				quote(Quote) ->
				entity_value(Codes4, Quote, Value, Codes5),
				skip_spaces(Codes5, Codes6),
				(	Codes6 = [0'>| Codes] ->
					true
				;	throw(rdf_syntax_error('invalid entity declaration', Codes6))
				)
			;	Value = external,
				skip_declaration(Codes3, Codes)
			),
			(	member(Name-_, Entities0) ->
				Entities = Entities0
			;	append(Entities0, [Name-Value], Entities)
			)
		;	throw(rdf_syntax_error('invalid entity declaration', Codes1))
		).

	% character references are resolved when the entity is declared
	entity_value([], _, _, _) :-
		throw(rdf_syntax_error('unterminated entity value', [])).
	entity_value([Code| Codes0], Quote, Value, Codes) :-
		(	Code == Quote ->
			Value = [],
			Codes = Codes0
		;	Code == 0'% ->
			throw(rdf_syntax_error('parameter entity references are not supported', [Code| Codes0]))
		;	Code == 0'&,
			Codes0 = [0'#| Codes1] ->
			char_reference(Codes1, [Code| Codes0], Char, Codes2),
			Value = [Char| Value1],
			entity_value(Codes2, Quote, Value1, Codes)
		;	normalized_char(Code, Codes0, Char, Codes1),
			Value = [Char| Value1],
			entity_value(Codes1, Quote, Value1, Codes)
		).

	% comments and processing instructions

	comment_body([], _, _) :-
		throw(rdf_syntax_error('unterminated comment', [])).
	comment_body([Code| Codes0], Content, Rest) :-
		(	Code == 0'-,
			Codes0 = [0'-| Codes1] ->
			(	Codes1 = [0'>| Rest] ->
				Content = []
			;	throw(rdf_syntax_error('"--" not allowed in comments', [Code| Codes0]))
			)
		;	valid_char(Code, [Code| Codes0]),
			normalized_char(Code, Codes0, Char, Codes2),
			Content = [Char| Content1],
			comment_body(Codes2, Content1, Rest)
		).

	pi_body(Codes0, Start, Target, Data, Rest) :-
		(	Codes0 = [Code| _],
			name_start(Code) ->
			name_codes(Codes0, TargetCodes, Codes1),
			(	reserved_target(TargetCodes) ->
				throw(rdf_syntax_error('invalid processing instruction target', Start))
			;	true
			),
			xml_atom_codes(Target, TargetCodes),
			(	Codes1 = [0'?, 0'>| Rest] ->
				Data = []
			;	Codes1 = [Space| Codes2],
				space(Space) ->
				skip_spaces(Codes2, Codes3),
				pi_data(Codes3, Data, Rest)
			;	throw(rdf_syntax_error('invalid processing instruction', Codes1))
			)
		;	throw(rdf_syntax_error('invalid processing instruction', Start))
		).

	reserved_target(Codes) :-
		lowercase(Codes, [0'x, 0'm, 0'l]).

	pi_data([], _, _) :-
		throw(rdf_syntax_error('unterminated processing instruction', [])).
	pi_data([Code| Codes0], Data, Rest) :-
		(	Code == 0'?,
			Codes0 = [0'>| Rest] ->
			Data = []
		;	valid_char(Code, [Code| Codes0]),
			normalized_char(Code, Codes0, Char, Codes1),
			Data = [Char| Data1],
			pi_data(Codes1, Data1, Rest)
		).

	% elements; the first argument is the list of code points starting at the "<"

	element([0'<| Codes0], InScope0, Ctx, N0, N, Element, Rest) :-
		Start = [0'<| Codes0],
		name_codes(Codes0, NameCodes, Codes1),
		attributes(Codes1, Ctx, N0, N1, Attributes0, Codes2),
		duplicate_check(Attributes0, Start),
		namespace_declarations(Attributes0, InScope0, InScope, Attributes1, Start),
		split_qname(NameCodes, PrefixCodes, LocalCodes, Start),
		xml_atom_codes(Prefix, PrefixCodes),
		xml_atom_codes(Local, LocalCodes),
		element_namespace(Prefix, InScope, Namespace, Start),
		expand_attributes(Attributes1, InScope, Attributes, Start),
		expanded_duplicate_check(Attributes, Start),
		Element = e(Prefix, Local, Namespace, Attributes, InScope, Children, Start),
		(	Codes2 = [0'/, 0'>| Rest] ->
			Children = [],
			N = N1
		;	Codes2 = [0'>| Codes3] ->
			content(Codes3, InScope, Ctx, N1, N, Children, Codes4),
			xml_atom_codes(RawName, NameCodes),
			end_tag(Codes4, RawName, Start, Rest)
		;	throw(rdf_syntax_error('expected ">" or "/>" in start tag', Codes2))
		).

	end_tag(Codes0, RawName, Start, Rest) :-
		(	Codes0 = [0'<, 0'/| Codes1] ->
			name_codes(Codes1, NameCodes, Codes2),
			xml_atom_codes(Name, NameCodes),
			(	Name == RawName ->
				skip_spaces(Codes2, Codes3),
				(	Codes3 = [0'>| Rest] ->
					true
				;	throw(rdf_syntax_error('expected ">" in end tag', Codes3))
				)
			;	throw(rdf_syntax_error('mismatched end tag', Codes0))
			)
		;	throw(rdf_syntax_error('missing end tag', Start))
		).

	% the raw attributes (before the namespace declarations are processed) as Name-Value pairs
	attributes(Codes0, Ctx, N0, N, Attributes, Codes) :-
		spaces(Codes0, Spaced, Codes1),
		(	Codes1 = [Code| _],
			name_start(Code) ->
			(	Spaced == true ->
				true
			;	throw(rdf_syntax_error('white space required before attribute', Codes1))
			),
			name_codes(Codes1, NameCodes, Codes2),
			skip_spaces(Codes2, Codes3),
			(	Codes3 = [0'=| Codes4] ->
				skip_spaces(Codes4, Codes5)
			;	throw(rdf_syntax_error('expected "=" after attribute name', Codes3))
			),
			(	Codes5 = [Quote| Codes6],
				quote(Quote) ->
				attribute_value(Codes6, Quote, Ctx, N0, N1, ValueCodes, Codes7)
			;	throw(rdf_syntax_error('expected a quoted attribute value', Codes5))
			),
			xml_atom_codes(Name, NameCodes),
			xml_atom_codes(Value, ValueCodes),
			Attributes = [Name-Value| Attributes1],
			attributes(Codes7, Ctx, N1, N, Attributes1, Codes)
		;	Attributes = [],
			N = N0,
			Codes = Codes1
		).

	attribute_value([], _, _, _, _, _, _) :-
		throw(rdf_syntax_error('unterminated attribute value', [])).
	attribute_value([Code| Codes0], Quote, Ctx, N0, N, Value, Codes) :-
		(	Code == Quote ->
			Value = [],
			N = N0,
			Codes = Codes0
		;	Code == 0'< ->
			throw(rdf_syntax_error('"<" not allowed in attribute values', [Code| Codes0]))
		;	Code == 0'& ->
			reference(Codes0, [Code| Codes0], Ctx, N0, N1, Result),
			(	Result = char(Char, Codes1) ->
				Value = [Char| Value1],
				attribute_value(Codes1, Quote, Ctx, N1, N, Value1, Codes)
			;	Result = text(Codes1),
				attribute_value(Codes1, Quote, Ctx, N1, N, Value, Codes)
			)
		;	attribute_white_space(Code) ->
			(	Code == 13,
				Codes0 = [10| Codes1] ->
				true
			;	Codes1 = Codes0
			),
			Value = [32| Value1],
			attribute_value(Codes1, Quote, Ctx, N0, N, Value1, Codes)
		;	valid_char(Code, [Code| Codes0]),
			Value = [Code| Value1],
			attribute_value(Codes0, Quote, Ctx, N0, N, Value1, Codes)
		).

	attribute_white_space(9).
	attribute_white_space(10).
	attribute_white_space(13).

	% namespace declarations are removed from the attributes and added to the in-scope namespaces
	namespace_declarations([], InScope, InScope, [], _).
	namespace_declarations([Name-Value| Attributes0], InScope0, InScope, Attributes, Start) :-
		xml_atom_codes(Name, Codes),
		(	Codes == [0'x, 0'm, 0'l, 0'n, 0's] ->
			check_binding('', Value, Start),
			namespace_declarations(Attributes0, [''-Value| InScope0], InScope, Attributes, Start)
		;	Codes = [0'x, 0'm, 0'l, 0'n, 0's, 0':| PrefixCodes] ->
			xml_atom_codes(Prefix, PrefixCodes),
			check_prefix(PrefixCodes, Value, Start),
			check_binding(Prefix, Value, Start),
			namespace_declarations(Attributes0, [Prefix-Value| InScope0], InScope, Attributes, Start)
		;	Attributes = [Name-Value| Attributes1],
			namespace_declarations(Attributes0, InScope0, InScope, Attributes1, Start)
		).

	check_prefix(PrefixCodes, Value, Start) :-
		(	PrefixCodes = [Code| Codes],
			pn_chars_u(Code),
			ncname_rest(Codes) ->
			true
		;	throw(rdf_syntax_error('invalid namespace prefix', Start))
		),
		(	Value == '' ->
			throw(rdf_syntax_error('namespace prefix declarations cannot be empty', Start))
		;	true
		).

	check_binding(Prefix, Value, Start) :-
		(	Prefix == xml ->
			(	Value == 'http://www.w3.org/XML/1998/namespace' ->
				true
			;	throw(rdf_syntax_error('the "xml" prefix is bound to a reserved namespace', Start))
			)
		;	Value == 'http://www.w3.org/XML/1998/namespace' ->
			throw(rdf_syntax_error('the XML namespace cannot be bound to another prefix', Start))
		;	Prefix == xmlns ->
			throw(rdf_syntax_error('the "xmlns" prefix cannot be declared', Start))
		;	Value == 'http://www.w3.org/2000/xmlns/' ->
			throw(rdf_syntax_error('the xmlns namespace cannot be bound', Start))
		;	true
		).

	element_namespace(Prefix, InScope, Namespace, Start) :-
		(	Prefix == '' ->
			(	member(''-URI, InScope) ->
				Namespace = URI
			;	Namespace = ''
			)
		;	prefix_namespace(Prefix, InScope, Namespace, Start)
		).

	prefix_namespace(Prefix, InScope, Namespace, Start) :-
		(	Prefix == xml ->
			Namespace = 'http://www.w3.org/XML/1998/namespace'
		;	member(Prefix-URI, InScope) ->
			Namespace = URI
		;	throw(rdf_syntax_error('undeclared namespace prefix', Start))
		).

	expand_attributes([], _, [], _).
	expand_attributes([Name-Value| Attributes0], InScope, [a(Prefix, Local, Namespace, Value)| Attributes], Start) :-
		xml_atom_codes(Name, Codes),
		split_qname(Codes, PrefixCodes, LocalCodes, Start),
		xml_atom_codes(Prefix, PrefixCodes),
		xml_atom_codes(Local, LocalCodes),
		(	Prefix == '' ->
			Namespace = ''
		;	prefix_namespace(Prefix, InScope, Namespace, Start)
		),
		expand_attributes(Attributes0, InScope, Attributes, Start).

	duplicate_check(Attributes, Start) :-
		names(Attributes, Names),
		msort(Names, Sorted),
		(	adjacent_duplicate(Sorted) ->
			throw(rdf_syntax_error('duplicate attribute', Start))
		;	true
		).

	names([], []).
	names([Name-_| Attributes], [Name| Names]) :-
		names(Attributes, Names).

	expanded_duplicate_check(Attributes, Start) :-
		keys(Attributes, Keys),
		msort(Keys, Sorted),
		(	adjacent_duplicate(Sorted) ->
			throw(rdf_syntax_error('duplicate attribute', Start))
		;	true
		).

	keys([], []).
	keys([a(_, Local, Namespace, _)| Attributes], [Namespace-Local| Keys]) :-
		keys(Attributes, Keys).

	adjacent_duplicate([Key, Key| _]) :-
		!.
	adjacent_duplicate([_| Keys]) :-
		adjacent_duplicate(Keys).

	% qualified names: NCName or NCName:NCName
	split_qname(Codes, Prefix, Local, Start) :-
		(	append(Prefix0, [0':| Local0], Codes) ->
			(	Prefix0 = [PrefixStart| PrefixRest],
				pn_chars_u(PrefixStart),
				ncname_rest(PrefixRest),
				Local0 = [LocalStart| LocalRest],
				pn_chars_u(LocalStart),
				ncname_rest(LocalRest) ->
				Prefix = Prefix0,
				Local = Local0
			;	throw(rdf_syntax_error('invalid qualified name', Start))
			)
		;	Codes = [Code| Rest],
			pn_chars_u(Code),
			ncname_rest(Rest) ->
			Prefix = [],
			Local = Codes
		;	throw(rdf_syntax_error('invalid qualified name', Start))
		).

	ncname_rest([]).
	ncname_rest([Code| Codes]) :-
		ncname_char(Code),
		ncname_rest(Codes).

	ncname_char(0'.) :-
		!.
	ncname_char(Code) :-
		pn_chars(Code).

	% content of elements; stops at an end tag or at the end of the document

	content(Codes, InScope, Ctx, N0, N, Children, Rest) :-
		(	Codes == [] ->
			Children = [],
			N = N0,
			Rest = []
		;	Codes = [0'<, 0'/| _] ->
			Children = [],
			N = N0,
			Rest = Codes
		;	Codes = [0'<, 0'!, 0'-, 0'-| Codes1] ->
			comment_body(Codes1, Comment, Codes2),
			Children = [comment(Comment)| Children1],
			content(Codes2, InScope, Ctx, N0, N, Children1, Rest)
		;	Codes = [0'<| Codes1],
			cdata_start(Codes1, _) ->
			text_run(Codes, Ctx, N0, N1, Text, [], Codes2),
			text_children(Text, Children, Children1),
			content(Codes2, InScope, Ctx, N1, N, Children1, Rest)
		;	Codes = [0'<, 0'?| Codes1] ->
			pi_body(Codes1, Codes, Target, Data, Codes2),
			Children = [pi(Target, Data)| Children1],
			content(Codes2, InScope, Ctx, N0, N, Children1, Rest)
		;	Codes = [0'<| Codes1] ->
			(	Codes1 = [Code| _],
				name_start(Code) ->
				element(Codes, InScope, Ctx, N0, N1, Element, Codes2),
				Children = [Element| Children1],
				content(Codes2, InScope, Ctx, N1, N, Children1, Rest)
			;	throw(rdf_syntax_error('invalid markup', Codes))
			)
		;	text_run(Codes, Ctx, N0, N1, Text, [], Codes2),
			text_children(Text, Children, Children1),
			content(Codes2, InScope, Ctx, N1, N, Children1, Rest)
		).

	% a run of character data may be empty when it is followed by the replacement text of an entity
	text_children([], Children, Children) :-
		!.
	text_children(Text, [text(Text)| Children], Children).

	% character data including references and CDATA sections as a difference list
	text_run([], _, N, N, Text, Text, []).
	text_run([Code| Codes0], Ctx, N0, N, Text, Tail, Rest) :-
		(	Code == 0'< ->
			(	cdata_start(Codes0, Codes1) ->
				cdata_section(Codes1, Text, Text1, Codes2),
				text_run(Codes2, Ctx, N0, N, Text1, Tail, Rest)
			;	Text = Tail,
				N = N0,
				Rest = [Code| Codes0]
			)
		;	Code == 0'& ->
			reference(Codes0, [Code| Codes0], Ctx, N0, N1, Result),
			(	Result = char(Char, Codes1) ->
				Text = [Char| Text1],
				text_run(Codes1, Ctx, N1, N, Text1, Tail, Rest)
			;	Result = text(Codes1),
				text_run(Codes1, Ctx, N1, N, Text, Tail, Rest)
			)
		;	Code == 0'],
			Codes0 = [0'], 0'>| _] ->
			throw(rdf_syntax_error('"]]>" not allowed in character data', [Code| Codes0]))
		;	valid_char(Code, [Code| Codes0]),
			normalized_char(Code, Codes0, Char, Codes1),
			Text = [Char| Text1],
			text_run(Codes1, Ctx, N0, N, Text1, Tail, Rest)
		).

	cdata_start([0'!, 0'[, 0'C, 0'D, 0'A, 0'T, 0'A, 0'[| Codes], Codes).

	cdata_section([], _, _, _) :-
		throw(rdf_syntax_error('unterminated CDATA section', [])).
	cdata_section([Code| Codes0], Text, Tail, Rest) :-
		(	Code == 0'],
			Codes0 = [0'], 0'>| Codes1] ->
			Text = Tail,
			Rest = Codes1
		;	valid_char(Code, [Code| Codes0]),
			normalized_char(Code, Codes0, Char, Codes1),
			Text = [Char| Text1],
			cdata_section(Codes1, Text1, Tail, Rest)
		).

	% references; the first argument follows the "&" and the second argument starts with it
	reference(Codes0, Start, Ctx, N0, N, Result) :-
		(	Codes0 = [0'#| Codes1] ->
			char_reference(Codes1, Start, Char, Codes2),
			N = N0,
			Result = char(Char, Codes2)
		;	Codes0 = [Code| _],
			name_start(Code),
			name_codes(Codes0, NameCodes, Codes1),
			Codes1 = [0';| Codes2] ->
			xml_atom_codes(Name, NameCodes),
			entity_reference(Name, Codes2, Start, Ctx, N0, N, Result)
		;	throw(rdf_syntax_error('invalid reference', Start))
		).

	entity_reference(lt, Rest, _, _, N, N, char(0'<, Rest)) :-
		!.
	entity_reference(gt, Rest, _, _, N, N, char(0'>, Rest)) :-
		!.
	entity_reference(amp, Rest, _, _, N, N, char(0'&, Rest)) :-
		!.
	entity_reference(apos, Rest, _, _, N, N, char(39, Rest)) :-
		!.
	entity_reference(quot, Rest, _, _, N, N, char(0'", Rest)) :-
		!.
	entity_reference(Name, Rest, Start, ctx(Entities, Max), N0, N, text(Codes)) :-
		(	member(Name-Value, Entities) ->
			(	Value == external ->
				throw(rdf_syntax_error('external entities are not supported', Start))
			;	N is N0 + 1,
				N =< Max ->
				append(Value, Rest, Codes)
			;	throw(rdf_syntax_error('entity expansion limit exceeded', Start))
			)
		;	throw(rdf_syntax_error('undefined entity', Start))
		).

	% the first argument follows the "&#"
	char_reference(Codes0, Start, Char, Codes) :-
		(	Codes0 = [0'x| Codes1] ->
			hex_digits(Codes1, 0, 0, Char0, Codes2)
		;	decimal_digits(Codes0, 0, 0, Char0, Codes2)
		),
		(	Codes2 = [0';| Codes],
			xml_char(Char0) ->
			Char = Char0
		;	throw(rdf_syntax_error('invalid character reference', Start))
		).

	hex_digits([Code| Codes0], Count, Value0, Value, Codes) :-
		hex_value(Code, Digit),
		!,
		Count1 is Count + 1,
		Value1 is Value0 * 16 + Digit,
		hex_digits(Codes0, Count1, Value1, Value, Codes).
	hex_digits(Codes, Count, Value, Value, Codes) :-
		Count > 0.

	decimal_digits([Code| Codes0], Count, Value0, Value, Codes) :-
		Code >= 0'0,
		Code =< 0'9,
		!,
		Count1 is Count + 1,
		Value1 is Value0 * 10 + Code - 0'0,
		decimal_digits(Codes0, Count1, Value1, Value, Codes).
	decimal_digits(Codes, Count, Value, Value, Codes) :-
		Count > 0.

	% lexical helpers

	name_codes([Code| Codes0], [Code| Name], Rest) :-
		name_start(Code),
		name_rest(Codes0, Name, Rest).

	name_rest([Code| Codes0], Name, Rest) :-
		name_char(Code),
		!,
		Name = [Code| Name1],
		name_rest(Codes0, Name1, Rest).
	name_rest(Rest, [], Rest).

	name_start(0':) :-
		!.
	name_start(Code) :-
		pn_chars_u(Code).

	name_char(0':) :-
		!.
	name_char(0'.) :-
		!.
	name_char(Code) :-
		pn_chars(Code).

	quote(0'").
	quote(39).

	space(32).
	space(9).
	space(10).
	space(13).

	skip_spaces([Code| Codes0], Codes) :-
		space(Code),
		!,
		skip_spaces(Codes0, Codes).
	skip_spaces(Codes, Codes).

	% also reports if at least one white space code point was skipped
	spaces([Code| Codes0], Spaced, Codes) :-
		space(Code),
		!,
		Spaced = true,
		skip_spaces(Codes0, Codes).
	spaces(Codes, false, Codes).

	required_spaces([Code| Codes0], Codes) :-
		space(Code),
		!,
		skip_spaces(Codes0, Codes).
	required_spaces(Codes, _) :-
		throw(rdf_syntax_error('white space expected', Codes)).

	% line break normalization
	normalized_char(13, [10| Codes], 10, Codes) :-
		!.
	normalized_char(13, Codes, 10, Codes) :-
		!.
	normalized_char(Code, Codes, Code, Codes).

	valid_char(Code, Rest) :-
		(	xml_char(Code) ->
			true
		;	throw(rdf_syntax_error('invalid XML character', Rest))
		).

	xml_char(9).
	xml_char(10).
	xml_char(13).
	xml_char(Code) :-
		Code >= 0x20,
		Code =< 0xD7FF.
	xml_char(Code) :-
		Code >= 0xE000,
		Code =< 0xFFFD.
	xml_char(Code) :-
		Code >= 0x10000,
		Code =< 0x10FFFF.


	:- if(current_logtalk_flag(unicode, unsupported)).

		xml_atom_codes(Atom, Codes) :-
			(	nonvar(Atom) ->
				atom_codes(Atom, Bytes),
				utf_8_character_set::bytes_to_codes(Bytes, Codes)
			;	utf_8_character_set::codes_to_bytes(Codes, Bytes),
				atom_codes(Atom, Bytes)
			).

	:- else.

		xml_atom_codes(Atom, Codes) :-
			atom_codes(Atom, Codes).

	:- endif.

:- end_object.


:- object(rdf_xml_c14n).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'Exclusive XML canonicalization (without comments) of the content of an element read by the ``rdf_xml_reader`` object. Used to compute the lexical form of ``rdf:XMLLiteral`` literals from ``rdf:parseType="Literal"`` property elements.',
		remarks is [
			'Canonical form' - 'Namespace declarations are only output where they are visibly utilized and not already output by an ancestor. Namespace declarations are sorted by prefix, attributes by namespace and local name. Empty elements are written as start and end tag pairs. Comments are removed. Text and attribute values use the canonical XML escapes.'
		]
	]).

	:- public(canonical/2).
	:- mode(canonical(+list(compound), -list(integer)), one).
	:- info(canonical/2, [
		comment is 'Canonical form, as a list of code points, of a list of nodes (children of an element) as returned by the ``rdf_xml_reader`` object.',
		argnames is ['Nodes', 'Codes']
	]).

	:- uses(list, [
		append/3, member/2, msort/2
	]).

	canonical(Nodes, Codes) :-
		phrase(nodes(Nodes, []), Codes).

	nodes([], _) -->
		[].
	nodes([Node| Nodes], Rendered) -->
		node(Node, Rendered),
		nodes(Nodes, Rendered).

	node(text(Codes), _) -->
		escaped_text(Codes).
	node(comment(_), _) -->
		[].
	node(pi(Target, Data), _) -->
		[0'<, 0'?],
		atom_text(Target),
		(	{Data == []} ->
			[]
		;	[32],
			escaped_pi(Data)
		),
		[0'?, 0'>].
	node(e(Prefix, Local, _, Attributes, InScope, Children, _), Rendered) -->
		{	utilized(Prefix, Attributes, Utilized),
			declarations(Utilized, InScope, Rendered, Declarations),
			sorted_attributes(Attributes, Sorted),
			append(Declarations, Rendered, Rendered1)
		},
		[0'<],
		qname(Prefix, Local),
		namespace_declarations(Declarations),
		attribute_nodes(Sorted),
		[0'>],
		nodes(Children, Rendered1),
		[0'<, 0'/],
		qname(Prefix, Local),
		[0'>].

	% prefixes (the empty prefix is the default namespace) used by the element name and the attribute names
	utilized(Prefix, Attributes, Utilized) :-
		attribute_prefixes(Attributes, Prefixes0),
		(	Prefix == xml ->
			Prefixes = Prefixes0
		;	Prefixes = [Prefix| Prefixes0]
		),
		sort(Prefixes, Utilized).

	attribute_prefixes([], []).
	attribute_prefixes([a(Prefix, _, _, _)| Attributes], Prefixes) :-
		(	ignored_prefix(Prefix) ->
			Prefixes = Prefixes1
		;	Prefixes = [Prefix| Prefixes1]
		),
		attribute_prefixes(Attributes, Prefixes1).

	ignored_prefix('').
	ignored_prefix(xml).

	% the namespace declarations not already output by an ancestor
	declarations([], _, _, []).
	declarations([Prefix| Prefixes], InScope, Rendered, Declarations) :-
		(	member(Prefix-Namespace, InScope) ->
			true
		;	Namespace = ''
		),
		(	member(Prefix-Previous, Rendered) ->
			true
		;	Previous = ''
		),
		(	Namespace == Previous ->
			Declarations = Declarations1
		;	Declarations = [Prefix-Namespace| Declarations1]
		),
		declarations(Prefixes, InScope, Rendered, Declarations1).

	sorted_attributes(Attributes, Sorted) :-
		sort_keys(Attributes, Keyed),
		msort(Keyed, Sorted0),
		sorted_values(Sorted0, Sorted).

	sort_keys([], []).
	sort_keys([a(Prefix, Local, Namespace, Value)| Attributes], [k(Namespace, Local, Prefix, Value)| Keyed]) :-
		sort_keys(Attributes, Keyed).

	sorted_values([], []).
	sorted_values([k(_, Local, Prefix, Value)| Keyed], [a(Prefix, Local, Value)| Sorted]) :-
		sorted_values(Keyed, Sorted).

	qname('', Local) -->
		!,
		atom_text(Local).
	qname(Prefix, Local) -->
		atom_text(Prefix),
		[0':],
		atom_text(Local).

	namespace_declarations([]) -->
		[].
	namespace_declarations([Prefix-Namespace| Declarations]) -->
		[32, 0'x, 0'm, 0'l, 0'n, 0's],
		(	{Prefix == ''} ->
			[]
		;	[0':],
			atom_text(Prefix)
		),
		[0'=, 0'"],
		escaped_attribute(Namespace),
		[0'"],
		namespace_declarations(Declarations).

	attribute_nodes([]) -->
		[].
	attribute_nodes([a(Prefix, Local, Value)| Attributes]) -->
		[32],
		qname(Prefix, Local),
		[0'=, 0'"],
		escaped_attribute(Value),
		[0'"],
		attribute_nodes(Attributes).

	atom_text(Atom) -->
		{xml_atom_codes(Atom, Codes)},
		text_codes(Codes).

	text_codes([]) -->
		[].
	text_codes([Code| Codes]) -->
		[Code],
		text_codes(Codes).

	escaped_attribute(Atom) -->
		{xml_atom_codes(Atom, Codes)},
		attribute_codes(Codes).

	attribute_codes([]) -->
		[].
	attribute_codes([Code| Codes]) -->
		attribute_code(Code),
		attribute_codes(Codes).

	attribute_code(0'&) -->
		!,
		[0'&, 0'a, 0'm, 0'p, 0';].
	attribute_code(0'<) -->
		!,
		[0'&, 0'l, 0't, 0';].
	attribute_code(0'") -->
		!,
		[0'&, 0'q, 0'u, 0'o, 0't, 0';].
	attribute_code(9) -->
		!,
		[0'&, 0'#, 0'x, 0'9, 0';].
	attribute_code(10) -->
		!,
		[0'&, 0'#, 0'x, 0'A, 0';].
	attribute_code(13) -->
		!,
		[0'&, 0'#, 0'x, 0'D, 0';].
	attribute_code(Code) -->
		[Code].

	escaped_text([]) -->
		[].
	escaped_text([Code| Codes]) -->
		text_code(Code),
		escaped_text(Codes).

	text_code(0'&) -->
		!,
		[0'&, 0'a, 0'm, 0'p, 0';].
	text_code(0'<) -->
		!,
		[0'&, 0'l, 0't, 0';].
	text_code(0'>) -->
		!,
		[0'&, 0'g, 0't, 0';].
	text_code(13) -->
		!,
		[0'&, 0'#, 0'x, 0'D, 0';].
	text_code(Code) -->
		[Code].

	% processing instruction data: only carriage returns are escaped
	escaped_pi([]) -->
		[].
	escaped_pi([Code| Codes]) -->
		(	{Code == 13} ->
			[0'&, 0'#, 0'x, 0'D, 0';]
		;	[Code]
		),
		escaped_pi(Codes).


	:- if(current_logtalk_flag(unicode, unsupported)).

		xml_atom_codes(Atom, Codes) :-
			(	nonvar(Atom) ->
				atom_codes(Atom, Bytes),
				utf_8_character_set::bytes_to_codes(Bytes, Codes)
			;	utf_8_character_set::codes_to_bytes(Codes, Bytes),
				atom_codes(Atom, Bytes)
			).

	:- else.

		xml_atom_codes(Atom, Codes) :-
			atom_codes(Atom, Codes).

	:- endif.

:- end_object.
