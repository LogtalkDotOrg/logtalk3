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


:- object(json_ld_compaction,
	imports(options)).

	:- info([
		version is 1:1:1,
		author is 'Paulo Moura',
		date is 2026-12-24,
		comment is 'Internal JSON-LD 1.1 compaction algorithms: inverse context creation, term selection, IRI compaction, value compaction, and the compaction algorithm. Compaction contexts are ``compaction_context(Active, Inverse, Prefixes)`` terms. Not part of the public API of the ``json_ld`` library.'
	]).

	:- uses(json_ld_utils, [
		throw_json_ld_error/2, is_object/1, is_string/1, is_array/1, is_scalar/1, ensure_array/2,
		lookup_pair_value/3, set_pair_value/4, delete_pair/3, lowercase_ascii/2, sort_pairs_by_key/2, is_atom_prefix/2,
		relativize_iri/3
	]).

	:- uses(json_ld_contexts, [
		expand_iri/5, process_context/9, lookup_term_definition/3, term_definition_field/3, context_vocabulary/2, context_base/2, context_default_language/2,
		context_default_direction/2, context_term_definitions/2, context_previous/2
	]).

	:- uses(avltree, [
		insert/4 as tree_insert/4, lookup/3 as tree_lookup/3
	]).

	:- uses(list, [
		append/3, member/2, memberchk/2, reverse/2, valid/1 as is_list/1
	]).

	:- public(compact_document/5).
	:- mode(compact_document(+list, +compound, +term, -term, +list), one_or_error).
	:- info(compact_document/5, [
		comment is 'Compacts an expanded document given the active context (result of processing the compaction context), the original context value (``none`` if the result must not include a context), and the options. Context processing can also raise the exceptions documented for ``json_ld_contexts::process_context/9``.',
		argnames is ['Expanded', 'Active', 'Context', 'Compacted', 'Options'],
		exceptions is [
			'``IRI`` can be mistaken for a compact IRI using a prefix from the active context' - domain_error(json_ld_iri_confused_with_prefix, 'IRI'),
			'``NestTerm`` is neither ``@nest`` nor an alias for ``@nest``' - domain_error(json_ld_invalid_nest_value, 'NestTerm'),
			'Compaction would add a second list to the property ``ItemActiveProperty`` with an ``@list`` container' - domain_error(json_ld_compaction_to_list_of_lists, 'ItemActiveProperty')
		]
	]).

	:- public(compact_document/6).
	:- mode(compact_document(+list, +compound, +term, -term, -compound, +list), one_or_error).
	:- info(compact_document/6, [
		comment is 'Compacts an expanded document and returns the compaction context used for the document. Context processing can also raise the exceptions documented for ``json_ld_contexts::process_context/9``.',
		argnames is ['Expanded', 'Active', 'Context', 'Compacted', 'CompactionContext', 'Options'],
		exceptions is [
			'``IRI`` can be mistaken for a compact IRI using a prefix from the active context' - domain_error(json_ld_iri_confused_with_prefix, 'IRI'),
			'``NestTerm`` is neither ``@nest`` nor an alias for ``@nest``' - domain_error(json_ld_invalid_nest_value, 'NestTerm'),
			'Compaction would add a second list to the property ``ItemActiveProperty`` with an ``@list`` container' - domain_error(json_ld_compaction_to_list_of_lists, 'ItemActiveProperty')
		]
	]).

	:- public(compact_element/5).
	:- mode(compact_element(+compound, +term, +term, -term, +list), one_or_error).
	:- info(compact_element/5, [
		comment is 'Compaction algorithm. The arguments are the compaction context ``compaction_context(Active, Inverse, Prefixes)``, the active property, the expanded element, the compacted result, and the options. Context processing can also raise the exceptions documented for ``json_ld_contexts::process_context/9``.',
		argnames is ['CompactionContext', 'Property', 'Element', 'Result', 'Options'],
		exceptions is [
			'``IRI`` can be mistaken for a compact IRI using a prefix from the active context' - domain_error(json_ld_iri_confused_with_prefix, 'IRI'),
			'``NestTerm`` is neither ``@nest`` nor an alias for ``@nest``' - domain_error(json_ld_invalid_nest_value, 'NestTerm'),
			'Compaction would add a second list to the property ``ItemActiveProperty`` with an ``@list`` container' - domain_error(json_ld_compaction_to_list_of_lists, 'ItemActiveProperty')
		]
	]).

	:- public(make_compaction_context/2).
	:- mode(make_compaction_context(+compound, -compound), one).
	:- info(make_compaction_context/2, [
		comment is 'Creates a compaction context from an active context by building its inverse context and collecting its eligible prefixes.',
		argnames is ['Active', 'CompactionContext']
	]).

	:- public(compact_iri/7).
	:- mode(compact_iri(+compound, +term, +term, +atom, +atom, -term, +list), one_or_error).
	:- info(compact_iri/7, [
		comment is 'IRI compaction algorithm. The arguments are the compaction context, the IRI, the value (``none`` if there is none), the vocab flag, the reverse flag, the compacted IRI, and the options.',
		argnames is ['CompactionContext', 'IRI', 'Value', 'Vocab', 'Reverse', 'Compacted', 'Options'],
		exceptions is [
			'``IRI`` can be mistaken for a compact IRI using a prefix from the active context' - domain_error(json_ld_iri_confused_with_prefix, 'IRI')
		]
	]).

	:- public(compact_value/5).
	:- mode(compact_value(+compound, +term, +term, -term, +list), zero_or_one_or_error).
	:- info(compact_value/5, [
		comment is 'Compacts a value object or node reference for the active property. Fails if ``Value`` is not an object containing ``@value`` or ``@id``.',
		argnames is ['CompactionContext', 'Property', 'Value', 'Compacted', 'Options'],
		exceptions is [
			'``IRI`` can be mistaken for a compact IRI using a prefix from the active context' - domain_error(json_ld_iri_confused_with_prefix, 'IRI')
		]
	]).

	% inverse context and eligible prefixes

	make_compaction_context(Active, compaction_context(Active, Inverse, Prefixes)) :-
		context_term_definitions(Active, Definitions),
		context_default_language(Active, Language),
		context_default_direction(Active, Direction),
		default_language_key(Language, Direction, DefaultKey),
		key_by_length(Definitions, Keyed0),
		keysort(Keyed0, Keyed),
		inverse_terms(Keyed, DefaultKey, t, Inverse, Prefixes).

	default_language_key(Language, Direction, Key) :-
		(	Language \== none,
			Direction \== none ->
			atom_concat(Language, '_', Prefix),
			atom_concat(Prefix, Direction, Key)
		;	Language \== none ->
			Key = Language
		;	Direction \== none ->
			atom_concat('_', Direction, Key)
		;	Key = '@none'
		).

	key_by_length([], []).
	key_by_length([Term-Definition| Definitions], [Key-(Term-Definition)| Keyed]) :-
		atom_length(Term, Length),
		Key = Length-Term,
		key_by_length(Definitions, Keyed).

	inverse_terms([], _, Inverse, Inverse, []).
	inverse_terms([_-(Term-Definition)| Keyed], DefaultKey, Inverse0, Inverse, Prefixes) :-
		term_definition_field(iri, Definition, IRI),
		(	IRI == json_literal(null) ->
			Inverse1 = Inverse0
		;	inverse_term(Term, Definition, IRI, DefaultKey, Inverse0, Inverse1)
		),
		(	atom(IRI),
			term_definition_field(prefix, Definition, true) ->
			atom_concat(Term, ':', Prefix),
			atom_length(IRI, Length),
			Prefixes = [prefix(Prefix, IRI, Length)| Rest]
		;	Prefixes = Rest
		),
		inverse_terms(Keyed, DefaultKey, Inverse1, Inverse, Rest).

	inverse_term(Term, Definition, IRI, DefaultKey, Inverse0, Inverse) :-
		term_definition_field(container, Definition, Container),
		container_entry_key(Container, ContainerKey),
		(	tree_lookup(IRI, Entries0, Inverse0) ->
			true
		;	Entries0 = []
		),
		(	lookup_pair_value(ContainerKey, Entries0, container_entry(Language0, Type0, Any0)) ->
			true
		;	Language0 = [],
			Type0 = [],
			Any0 = []
		),
		set_pair_value_if_absent('@none', Term, Any0, Any),
		(	term_definition_field(reverse, Definition, true) ->
			set_pair_value_if_absent('@reverse', Term, Type0, Type),
			Language = Language0
		;	term_definition_field(type, Definition, '@none') ->
			set_pair_value_if_absent('@any', Term, Language0, Language),
			set_pair_value_if_absent('@any', Term, Type0, Type)
		;	term_definition_field(type, Definition, TypeMapping),
			TypeMapping \== none ->
			set_pair_value_if_absent(TypeMapping, Term, Type0, Type),
			Language = Language0
		;	definition_language_key(Definition, DefaultKey, LanguageKey) ->
			set_pair_value_if_absent(LanguageKey, Term, Language0, Language),
			Type = Type0
		;	set_pair_value_if_absent(DefaultKey, Term, Language0, Language1),
			set_pair_value_if_absent('@none', Term, Language1, Language),
			set_pair_value_if_absent('@none', Term, Type0, Type)
		),
		set_pair_value(ContainerKey, container_entry(Language, Type, Any), Entries0, Entries),
		tree_insert(Inverse0, IRI, Entries, Inverse).

	definition_language_key(Definition, _, Key) :-
		(	term_definition_field(language, Definition, value(Language)),
			term_definition_field(direction, Definition, value(Direction)) ->
			(	Language \== json_literal(null),
				Direction \== json_literal(null) ->
				atom_concat(Language, '_', Prefix),
				atom_concat(Prefix, Direction, Key)
			;	Language \== json_literal(null) ->
				Key = Language
			;	Direction \== json_literal(null) ->
				atom_concat('_', Direction, Key)
			;	Key = '@null'
			)
		;	term_definition_field(language, Definition, value(Language)) ->
			(	Language == json_literal(null) ->
				Key = '@null'
			;	Key = Language
			)
		;	term_definition_field(direction, Definition, value(Direction)),
			(	Direction == json_literal(null) ->
				Key = '@none'
			;	atom_concat('_', Direction, Key)
			)
		).

	container_entry_key([], '@none') :-
		!.
	container_entry_key(Container, Key) :-
		concatenate_atoms(Container, '', Key).

	concatenate_atoms([], Atom, Atom).
	concatenate_atoms([Head| Tail], Atom0, Atom) :-
		atom_concat(Atom0, Head, Atom1),
		concatenate_atoms(Tail, Atom1, Atom).

	set_pair_value_if_absent(Key, Value, Pairs0, Pairs) :-
		(	lookup_pair_value(Key, Pairs0, _) ->
			Pairs = Pairs0
		;	append(Pairs0, [Key-Value], Pairs)
		).

	% term selection

	select_term(Entries, Containers, TypeLanguage, PreferredValues, Term) :-
		member(Container, Containers),
		lookup_pair_value(Container, Entries, container_entry(Language, Type, Any)),
		(	TypeLanguage == '@language' ->
			Map = Language
		;	TypeLanguage == '@type' ->
			Map = Type
		;	Map = Any
		),
		member(Preferred, PreferredValues),
		lookup_pair_value(Preferred, Map, Term),
		!.

	% IRI compaction

	compact_iri(CompactionContext, IRI, Value, Vocab, Reverse, Compacted, Options) :-
		(	IRI == json_literal(null) ->
			Compacted = json_literal(null)
		;	CompactionContext = compaction_context(Active, Inverse, Prefixes),
			(	Vocab == true,
				tree_lookup(IRI, Entries, Inverse),
				compaction_preferences(CompactionContext, Value, Reverse, Containers, TypeLanguage, Preferred, Options),
				select_term(Entries, Containers, TypeLanguage, Preferred, Term) ->
				Compacted = Term
			;	Vocab == true,
				context_vocabulary(Active, ActiveVocab),
				ActiveVocab \== none,
				IRI \== ActiveVocab,
				is_atom_prefix(ActiveVocab, IRI),
				atom_length(ActiveVocab, Length),
				sub_atom(IRI, Length, _, 0, Suffix),
				\+ lookup_term_definition(Active, Suffix, _) ->
				Compacted = Suffix
			;	compact_candidate(Prefixes, Active, IRI, Value, Candidate) ->
				Compacted = Candidate
			;	iri_confused_with_prefix(Active, IRI) ->
				throw_json_ld_error(iri_confused_with_prefix, IRI)
			;	Vocab == false,
				^^option(compact_to_relative(true), Options),
				context_base(Active, Base),
				Base \== none,
				relativize_iri(Base, IRI, Relative0) ->
				relative_reference(Relative0, IRI, Compacted)
			;	Compacted = IRI
			)
		).

	relative_reference(Relative0, IRI, Relative) :-
		(	Relative0 == '' ->
			last_segment(IRI, Relative)
		;	sub_atom(Relative0, 0, 1, _, '@') ->
			atom_concat('./', Relative0, Relative)
		;	Relative = Relative0
		).

	last_segment(IRI, Segment) :-
		(	catch(iri(atom)::parse(IRI, Components), _, fail),
			lookup_iri_component(path, Components, Path) ->
			true
		;	Path = IRI
		),
		atom_length(Path, Length),
		(	Length > 1,
			Last is Length - 1,
			sub_atom(Path, Last, 1, 0, '/') ->
			Prefix is Length - 1,
			sub_atom(Path, 0, Prefix, _, Trimmed),
			segment_after_slash(Trimmed, Segment0),
			atom_concat(Segment0, '/', Segment)
		;	segment_after_slash(Path, Segment)
		).

	lookup_iri_component(Name, Components, Value) :-
		Component =.. [Name, Value],
		memberchk(Component, Components).

	segment_after_slash(Path, Segment) :-
		(	sub_atom(Path, Before, 1, After, '/'),
			\+ ( sub_atom(Path, Before2, 1, _, '/'), Before2 > Before ) ->
			sub_atom(Path, _, After, 0, Segment)
		;	Segment = Path
		).

	iri_confused_with_prefix(Active, IRI) :-
		atom(IRI),
		sub_atom(IRI, Before, 1, After, ':'),
		Before > 0,
		!,
		sub_atom(IRI, 0, Before, _, Scheme),
		sub_atom(IRI, _, After, 0, Rest),
		\+ sub_atom(Rest, 0, 2, _, '//'),
		lookup_term_definition(Active, Scheme, Definition),
		term_definition_field(prefix, Definition, true).

	compact_candidate(Prefixes, Active, IRI, Value, Candidate) :-
		compact_iri_candidates(Prefixes, Active, IRI, Value, Candidates),
		Candidates = [_| _],
		shortest_candidate(Candidates, Candidate).

	compact_iri_candidates([], _, _, _, []).
	compact_iri_candidates([prefix(Prefix, PrefixIRI, Length)| Prefixes], Active, IRI, Value, Candidates) :-
		(	sub_atom(IRI, 0, Length, SuffixLength, PrefixIRI),
			SuffixLength > 0,
			sub_atom(IRI, Length, SuffixLength, 0, Suffix),
			atom_concat(Prefix, Suffix, Candidate),
			(	lookup_term_definition(Active, Candidate, CandidateDefinition) ->
				Value == none,
				term_definition_field(iri, CandidateDefinition, IRI)
			;	true
			) ->
			Candidates = [Candidate| Candidates1]
		;	Candidates = Candidates1
		),
		compact_iri_candidates(Prefixes, Active, IRI, Value, Candidates1).

	shortest_candidate([Candidate| Candidates], Shortest) :-
		shortest_candidate(Candidates, Candidate, Shortest).

	shortest_candidate([], Shortest, Shortest).
	shortest_candidate([Candidate| Candidates], Current, Shortest) :-
		atom_length(Candidate, Length),
		atom_length(Current, CurrentLength),
		(	( Length < CurrentLength; Length =:= CurrentLength, Candidate @< Current ) ->
			shortest_candidate(Candidates, Candidate, Shortest)
		;	shortest_candidate(Candidates, Current, Shortest)
		).

	% containers, type/language, and preferred values for a value

	compaction_preferences(CompactionContext, Value0, Reverse, Containers, TypeLanguage, Preferred, Options) :-
		CompactionContext = compaction_context(Active, _, _),
		context_default_language(Active, DefaultLanguage),
		context_default_direction(Active, DefaultDirection),
		default_language_key(DefaultLanguage, DefaultDirection, DefaultKey),
		(	Value0 \== none,
			is_object(Value0),
			Value0 = json_object(ValuePairs0),
			lookup_pair_value('@preserve', ValuePairs0, Preserved) ->
			ensure_array(Preserved, [Value| _])
		;	Value = Value0
		),
		(	Value \== none,
			is_object(Value) ->
			Value = json_object(Pairs)
		;	Pairs = []
		),
		(	lookup_pair_value('@index', Pairs, _) ->
			HasIndex = true
		;	HasIndex = false
		),
		(	HasIndex == true,
			\+ graph_object(Pairs) ->
			Containers0 = ['@index', '@index@set']
		;	Containers0 = []
		),
		value_preference(Reverse, Value, Pairs, HasIndex, DefaultKey, CompactionContext, Containers0, Containers1, TypeLanguage0, TypeLanguageValue0, Options),
		append(Containers1, ['@none'], Containers2),
		(	^^option(processing_mode(Mode), Options),
			Mode == '1.0' ->
			Containers = Containers2
		;	(	HasIndex == false ->
				append(Containers2, ['@index', '@index@set'], Containers3)
			;	Containers3 = Containers2
			),
			(	Pairs = [Key-_],
				Key == '@value' ->
				append(Containers3, ['@language', '@language@set'], Containers)
			;	Containers = Containers3
			)
		),
		(	TypeLanguageValue0 == none ->
			TypeLanguageValue = '@null'
		;	TypeLanguageValue = TypeLanguageValue0
		),
		TypeLanguage = TypeLanguage0,
		preferred_values(TypeLanguageValue, Pairs, CompactionContext, Preferred0, Options),
		add_any_and_direction(Preferred0, Preferred).

	preferred_values(TypeLanguageValue, Pairs, CompactionContext, Preferred, Options) :-
		(	TypeLanguageValue == '@reverse' ->
			Preferred0 = ['@reverse']
		;	Preferred0 = []
		),
		(	( TypeLanguageValue == '@id'; TypeLanguageValue == '@reverse' ),
			lookup_pair_value('@id', Pairs, Id),
			atom(Id) ->
			CompactionContext = compaction_context(Active, _, _),
			compact_iri(CompactionContext, Id, none, true, false, Compacted, Options),
			(	lookup_term_definition(Active, Compacted, Definition),
				term_definition_field(iri, Definition, Id) ->
				append(Preferred0, ['@vocab', '@id', '@none'], Preferred)
			;	append(Preferred0, ['@id', '@vocab', '@none'], Preferred)
			)
		;	append(Preferred0, [TypeLanguageValue, '@none'], Preferred)
		).

	add_any_and_direction(Preferred0, Preferred) :-
		append(Preferred0, ['@any'], Preferred1),
		(	member(Entry, Preferred0),
			atom(Entry),
			sub_atom(Entry, Before, 1, _, '_') ->
			sub_atom(Entry, Before, _, 0, Suffix),
			append(Preferred1, [Suffix], Preferred)
		;	Preferred = Preferred1
		).

	value_preference(true, _, _, _, _, _, Containers0, Containers, '@type', '@reverse', _) :-
		!,
		append(Containers0, ['@set'], Containers).
	value_preference(false, _, Pairs, HasIndex, _, _, Containers0, Containers, TypeLanguage, TypeLanguageValue, _) :-
		(	lookup_pair_value('@list', Pairs, List) ->
			(	HasIndex == false ->
				append(Containers0, ['@list'], Containers)
			;	Containers = Containers0
			),
			list_preference(List, TypeLanguage, TypeLanguageValue)
		;	graph_object(Pairs) ->
			graph_containers(Pairs, Containers0, Containers),
			TypeLanguage = '@type',
			TypeLanguageValue = '@id'
		;	lookup_pair_value('@value', Pairs, _) ->
			value_object_preference(Pairs, HasIndex, Containers0, Containers1, TypeLanguage, TypeLanguageValue),
			append(Containers1, ['@set'], Containers)
		;	TypeLanguage = '@type',
			TypeLanguageValue = '@id',
			append(Containers0, ['@id', '@id@set', '@type', '@set@type', '@set'], Containers)
		).

	graph_containers(Pairs, Containers0, Containers) :-
		(	lookup_pair_value('@index', Pairs, _) ->
			append(Containers0, ['@graph@index', '@graph@index@set'], Containers1)
		;	Containers1 = Containers0
		),
		(	lookup_pair_value('@id', Pairs, _) ->
			append(Containers1, ['@graph@id', '@graph@id@set'], Containers2)
		;	Containers2 = Containers1
		),
		append(Containers2, ['@graph', '@graph@set', '@set'], Containers3),
		(	lookup_pair_value('@index', Pairs, _) ->
			Containers4 = Containers3
		;	append(Containers3, ['@graph@index', '@graph@index@set'], Containers4)
		),
		(	lookup_pair_value('@id', Pairs, _) ->
			Containers5 = Containers4
		;	append(Containers4, ['@graph@id', '@graph@id@set'], Containers5)
		),
		append(Containers5, ['@index', '@index@set'], Containers).

	value_object_preference(Pairs, HasIndex, Containers0, Containers, TypeLanguage, TypeLanguageValue) :-
		(	lookup_pair_value('@direction', Pairs, Direction),
			HasIndex == false ->
			(	lookup_pair_value('@language', Pairs, Language) ->
				lowercase_ascii(Language, Lowercase),
				atom_concat(Lowercase, '_', Prefix),
				atom_concat(Prefix, Direction, TypeLanguageValue)
			;	atom_concat('_', Direction, TypeLanguageValue)
			),
			TypeLanguage = '@language',
			append(Containers0, ['@language', '@language@set'], Containers)
		;	lookup_pair_value('@language', Pairs, Language),
			HasIndex == false ->
			lowercase_ascii(Language, TypeLanguageValue),
			TypeLanguage = '@language',
			append(Containers0, ['@language', '@language@set'], Containers)
		;	lookup_pair_value('@type', Pairs, Type) ->
			TypeLanguage = '@type',
			TypeLanguageValue = Type,
			Containers = Containers0
		;	TypeLanguage = '@language',
			TypeLanguageValue = '@null',
			Containers = Containers0
		).

	list_preference([], '@any', '@none') :-
		!.
	list_preference(List, TypeLanguage, TypeLanguageValue) :-
		list_common(List, unset, unset, CommonLanguage0, CommonType0),
		(	CommonLanguage0 == unset ->
			CommonLanguage = '@none'
		;	CommonLanguage = CommonLanguage0
		),
		(	CommonType0 == unset ->
			CommonType = '@none'
		;	CommonType = CommonType0
		),
		(	CommonType \== '@none' ->
			TypeLanguage = '@type',
			TypeLanguageValue = CommonType
		;	TypeLanguage = '@language',
			TypeLanguageValue = CommonLanguage
		).

	list_common([], Language, Type, Language, Type).
	list_common([Item| Items], Language0, Type0, Language, Type) :-
		item_language_type(Item, ItemLanguage, ItemType, IsValue),
		(	Language0 == unset ->
			Language1 = ItemLanguage
		;	Language0 \== ItemLanguage,
			IsValue == true ->
			Language1 = '@none'
		;	Language1 = Language0
		),
		(	Type0 == unset ->
			Type1 = ItemType
		;	Type0 \== ItemType ->
			Type1 = '@none'
		;	Type1 = Type0
		),
		(	Language1 == '@none',
			Type1 == '@none' ->
			Language = Language1,
			Type = Type1
		;	list_common(Items, Language1, Type1, Language, Type)
		).

	item_language_type(Item, ItemLanguage, ItemType, IsValue) :-
		(	is_object(Item),
			Item = json_object(Pairs),
			lookup_pair_value('@value', Pairs, _) ->
			IsValue = true,
			(	lookup_pair_value('@direction', Pairs, Direction) ->
				(	lookup_pair_value('@language', Pairs, Language) ->
					lowercase_ascii(Language, Lowercase),
					atom_concat(Lowercase, '_', Prefix),
					atom_concat(Prefix, Direction, ItemLanguage)
				;	atom_concat('_', Direction, ItemLanguage)
				),
				ItemType = '@none'
			;	lookup_pair_value('@language', Pairs, Language) ->
				lowercase_ascii(Language, ItemLanguage),
				ItemType = '@none'
			;	lookup_pair_value('@type', Pairs, Type) ->
				ItemLanguage = '@none',
				ItemType = Type
			;	ItemLanguage = '@null',
				ItemType = '@none'
			)
		;	IsValue = false,
			ItemLanguage = '@none',
			ItemType = '@id'
		).

	% value compaction

	compact_value(CompactionContext, Property, Value, Compacted, Options) :-
		CompactionContext = compaction_context(Active, _, _),
		Value = json_object(Pairs),
		(	Property \== none,
			lookup_term_definition(Active, Property, Definition) ->
			term_definition_field(type, Definition, TypeMapping),
			term_definition_field(container, Definition, Container),
			value_language(Active, Definition, Language),
			value_direction(Active, Definition, Direction)
		;	TypeMapping = none,
			Container = [],
			context_default_language(Active, Language),
			context_default_direction(Active, Direction)
		),
		(	member('@index', Container) ->
			IndexOk = true
		;	IndexOk = false
		),
		(	lookup_pair_value('@id', Pairs, Id) ->
			(	( Pairs = [_]; Pairs = [_, Key2-_], Key2 == '@index', IndexOk == true ),
				( TypeMapping == '@id'; TypeMapping == '@vocab' ) ->
				(	TypeMapping == '@id' ->
					VocabFlag = false
				;	VocabFlag = true
				),
				compact_iri(CompactionContext, Id, none, VocabFlag, false, Compacted, Options)
			;	compact_object_keys(Pairs, CompactionContext, Compacted, Options)
			)
		;	lookup_pair_value('@value', Pairs, ValueContent),
			(	lookup_pair_value('@index', Pairs, _) ->
				HasIndex = true
			;	HasIndex = false
			),
			(	lookup_pair_value('@type', Pairs, ValueType),
				ValueType == TypeMapping,
				( HasIndex == false; IndexOk == true ) ->
				Compacted = ValueContent
			;	( TypeMapping == '@none'; lookup_pair_value('@type', Pairs, _) ) ->
				compact_object_keys(Pairs, CompactionContext, Compacted, Options)
			;	\+ is_string(ValueContent),
				( HasIndex == false; IndexOk == true ) ->
				Compacted = ValueContent
			;	is_string(ValueContent),
				( HasIndex == false; IndexOk == true ),
				value_language_matches(Pairs, Language, Direction) ->
				Compacted = ValueContent
			;	compact_object_keys(Pairs, CompactionContext, Compacted, Options)
			)
		).

	value_language(Active, Definition, Language) :-
		(	term_definition_field(language, Definition, value(Value)) ->
			(	Value == json_literal(null) ->
				Language = none
			;	Language = Value
			)
		;	context_default_language(Active, Language)
		).

	value_direction(Active, Definition, Direction) :-
		(	term_definition_field(direction, Definition, value(Value)) ->
			(	Value == json_literal(null) ->
				Direction = none
			;	Direction = Value
			)
		;	context_default_direction(Active, Direction)
		).

	value_language_matches(Pairs, Language, Direction) :-
		(	lookup_pair_value('@language', Pairs, ValueLanguage0) ->
			lowercase_ascii(ValueLanguage0, ValueLanguage)
		;	ValueLanguage = none
		),
		(	lookup_pair_value('@direction', Pairs, ValueDirection) ->
			true
		;	ValueDirection = none
		),
		ValueLanguage == Language,
		ValueDirection == Direction.

	% compacts the keys (and the type values) of a value or reference object
	compact_object_keys(Pairs, CompactionContext, json_object(Compacted), Options) :-
		compact_object_keys_(Pairs, CompactionContext, Compacted, Options).

	compact_object_keys_([], _, [], _).
	compact_object_keys_([Key-Value0| Pairs], CompactionContext, [Alias-Value| Compacted], Options) :-
		compact_iri(CompactionContext, Key, none, true, false, Alias, Options),
		(	Key == '@type' ->
			compact_types(Value0, CompactionContext, Value, Options)
		;	Key == '@id' ->
			compact_iri(CompactionContext, Value0, none, false, false, Value, Options)
		;	Value = Value0
		),
		compact_object_keys_(Pairs, CompactionContext, Compacted, Options).

	compact_types(Value0, CompactionContext, Value, Options) :-
		(	is_array(Value0) ->
			compact_type_list(Value0, CompactionContext, Value, Options)
		;	compact_iri(CompactionContext, Value0, none, true, false, Value, Options)
		).

	compact_type_list([], _, [], _).
	compact_type_list([Type0| Types0], CompactionContext, [Type| Types], Options) :-
		compact_iri(CompactionContext, Type0, none, true, false, Type, Options),
		compact_type_list(Types0, CompactionContext, Types, Options).

	% compaction algorithm

	compact_document(Expanded, Active, Context, Compacted, Options) :-
		compact_document(Expanded, Active, Context, Compacted, _, Options).

	compact_document(Expanded, Active, Context, Compacted, CompactionContext, Options) :-
		make_compaction_context(Active, CompactionContext),
		compact_element_(CompactionContext, none, Expanded, Result0, Options),
		(	Result0 == [] ->
			Result1 = json_object([])
		;	is_array(Result0) ->
			compact_iri(CompactionContext, '@graph', none, true, false, GraphAlias, Options),
			Result1 = json_object([GraphAlias-Result0])
		;	Result1 = Result0
		),
		(	^^option(frame_compaction(true), Options) ->
			Framing = true
		;	Framing = false
		),
		finish_compaction(Result1, Framing, Result),
		(	Context \== none,
			Result = json_object(Pairs) ->
			Compacted = json_object(['@context'-Context| Pairs])
		;	Compacted = Result
		).

	compact_element(CompactionContext, Property, Element, Result, Options) :-
		compact_element_(CompactionContext, Property, Element, Result0, Options),
		finish_compaction(Result0, false, Result).

	compact_element_(CompactionContext, Property, Element, Result, Options) :-
		(	is_array(Element) ->
			compact_array(Element, CompactionContext, Property, Items, Options),
			(	Property \== none,
				term_def_container(CompactionContext, Property, Container) ->
				true
			;	Container = []
			),
			(	Items = [Single],
				^^option(compact_arrays(true), Options),
				Property \== '@graph',
				Property \== '@set',
				\+ member('@list', Container),
				\+ member('@set', Container) ->
				Result = Single
			;	Result = Items
			)
		;	is_object(Element) ->
			compact_object(Element, CompactionContext, Property, Result, Options)
		;	Result = Element
		).

	term_def_container(compaction_context(Active, _, _), Property, Container) :-
		lookup_term_definition(Active, Property, Definition),
		term_definition_field(container, Definition, Container).

	compact_array([], _, _, [], _).
	compact_array([Item| Items], CompactionContext, Property, Result, Options) :-
		compact_element_(CompactionContext, Property, Item, Compacted, Options),
		compact_array(Items, CompactionContext, Property, Rest, Options),
		(	Compacted == json_literal(null) ->
			Result = Rest
		;	Result = [Compacted| Rest]
		).

	compact_object(Element, CompactionContext0, Property, Result, Options) :-
		Element = json_object(Pairs),
		CompactionContext0 = compaction_context(Active0, _, _),
		(	context_previous(Active0, Previous),
			Previous \== none,
			\+ lookup_pair_value('@value', Pairs, _),
			\+ ( Pairs = [Key-_], Key == '@id' ) ->
			make_compaction_context(Previous, CompactionContext1)
		;	CompactionContext1 = CompactionContext0
		),
		(	Property \== none,
			lookup_term_definition(Active0, Property, PropertyDefinition),
			term_definition_field(context, PropertyDefinition, scoped(PropertyContext, PropertyBase)) ->
			CompactionContext1 = compaction_context(Active1, _, _),
			process_context(Active1, PropertyContext, PropertyBase, [], true, true, false, Active2, Options),
			make_compaction_context(Active2, CompactionContext2)
		;	CompactionContext2 = CompactionContext1
		),
		compact_object_(Element, Pairs, CompactionContext2, CompactionContext0, Property, Result, Options).

	compact_object_(Element, Pairs, CompactionContext1, InputCx, Property, Result, Options) :-
		(	lookup_pair_value('@value', Pairs, Data),
			lookup_pair_value('@type', Pairs, '@json') ->
			set_pair_value('@value', json_data(Data), Pairs, Marked),
			compact_object_value(json_object(Marked), Marked, CompactionContext1, InputCx, Property, Result, Options)
		;	compact_object_value(Element, Pairs, CompactionContext1, InputCx, Property, Result, Options)
		).

	compact_object_value(Element, Pairs, CompactionContext1, InputCx, Property, Result, Options) :-
		(	( lookup_pair_value('@value', Pairs, _); lookup_pair_value('@id', Pairs, _) ),
			compact_value(CompactionContext1, Property, Element, ValueResult, Options),
			(	is_scalar(ValueResult)
			;	ValueResult = json_data(_)
			;	json_type_mapping(CompactionContext1, Property)
			) ->
			Result = ValueResult
		;	lookup_pair_value('@list', Pairs, List),
			list_container(CompactionContext1, Property) ->
			compact_element_(CompactionContext1, Property, List, Result0, Options),
			ensure_array(Result0, Result)
		;	compact_node(Element, CompactionContext1, InputCx, Property, Result, Options)
		).

	json_type_mapping(compaction_context(Active, _, _), Property) :-
		Property \== none,
		lookup_term_definition(Active, Property, Definition),
		term_definition_field(type, Definition, '@json').

	list_container(CompactionContext, Property) :-
		Property \== none,
		term_def_container(CompactionContext, Property, Container),
		memberchk('@list', Container).

	compact_node(json_object(Pairs0), CompactionContext0, InputCx, Property, json_object(Result), Options) :-
		(	lookup_pair_value('@type', Pairs0, Types) ->
			ensure_array(Types, TypeList),
			type_scoped(TypeList, InputCx, CompactionContext0, CompactionContext, Options)
		;	CompactionContext = CompactionContext0
		),
		(	^^option(ordered(true), Options) ->
			sort_pairs_by_key(Pairs0, Pairs)
		;	Pairs = Pairs0
		),
		(	Property == '@reverse' ->
			InsideReverse = true
		;	InsideReverse = false
		),
		compact_pairs(Pairs, CompactionContext, InputCx, compaction_environment(InsideReverse, Property), [], Accumulated, Options),
		finish_accumulated_pairs(Accumulated, Result).

	type_scoped(Types, TypeScopedCx, CompactionContext0, CompactionContext, Options) :-
		compact_type_terms(Types, TypeScopedCx, Terms0, Options),
		sort(Terms0, Terms),
		TypeScopedCx = compaction_context(TypeScopedActive, _, _),
		CompactionContext0 = compaction_context(Active0, _, _),
		apply_type_scoped(Terms, TypeScopedActive, Active0, Active, Options),
		(	Active == Active0 ->
			CompactionContext = CompactionContext0
		;	make_compaction_context(Active, CompactionContext)
		).

	compact_type_terms([], _, [], _).
	compact_type_terms([Type| Types], CompactionContext, [Term| Terms], Options) :-
		compact_iri(CompactionContext, Type, none, true, false, Term, Options),
		compact_type_terms(Types, CompactionContext, Terms, Options).

	apply_type_scoped([], _, Active, Active, _).
	apply_type_scoped([Term| Terms], TypeScopedActive, Active0, Active, Options) :-
		(	lookup_term_definition(TypeScopedActive, Term, Definition),
			term_definition_field(context, Definition, scoped(Context, Base)) ->
			process_context(Active0, Context, Base, [], false, false, false, Active1, Options)
		;	Active1 = Active0
		),
		apply_type_scoped(Terms, TypeScopedActive, Active1, Active, Options).

	compact_pairs([], _, _, _, Result, Result, _).
	compact_pairs([Key-Value| Pairs], CompactionContext, TypeScopedCx, Environment, Result0, Result, Options) :-
		compact_pair(Key, Value, CompactionContext, TypeScopedCx, Environment, Result0, Result1, Options),
		compact_pairs(Pairs, CompactionContext, TypeScopedCx, Environment, Result1, Result, Options).

	compact_pair('@id', Value, CompactionContext, _, _, Result0, Result, Options) :-
		!,
		(	atom(Value) ->
			compact_iri(CompactionContext, Value, none, false, false, Compacted, Options)
		;	Compacted = Value
		),
		compact_iri(CompactionContext, '@id', none, true, false, Alias, Options),
		set_pair_value(Alias, Compacted, Result0, Result).
	compact_pair('@type', Value, CompactionContext, TypeScopedCx, _, Result0, Result, Options) :-
		!,
		(	atom(Value) ->
			compact_iri(TypeScopedCx, Value, none, true, false, Compacted0, Options),
			Compacted1 = Compacted0
		;	compact_type_list(Value, TypeScopedCx, Compacted0, Options),
			Compacted1 = Compacted0
		),
		compact_iri(CompactionContext, '@type', none, true, false, Alias, Options),
		(	term_def_container(CompactionContext, Alias, AliasContainer),
			member('@set', AliasContainer) ->
			AsArray = true
		;	^^option(compact_arrays(true), Options) ->
			AsArray = false
		;	AsArray = true
		),
		(	is_list(Compacted1),
			Compacted1 = [Single],
			AsArray == false ->
			Compacted = Single
		;	AsArray == true ->
			ensure_array(Compacted1, Compacted)
		;	Compacted = Compacted1
		),
		add_value(Alias, Compacted, false, Result0, Result).
	compact_pair('@reverse', Value, CompactionContext, _, _, Result0, Result, Options) :-
		!,
		compact_element_(CompactionContext, '@reverse', Value, json_object(ReversePairs), Options),
		compact_reverse_pairs(ReversePairs, CompactionContext, Result0, Result1, Remaining, Options),
		(	Remaining == [] ->
			Result = Result1
		;	compact_iri(CompactionContext, '@reverse', none, true, false, Alias, Options),
			set_pair_value(Alias, json_object(Remaining), Result1, Result)
		).
	compact_pair('@preserve', Value, CompactionContext, _, compaction_environment(_, Property), Result0, Result, Options) :-
		!,
		compact_element_(CompactionContext, Property, Value, Compacted, Options),
		(	Compacted == [] ->
			Result = Result0
		;	set_pair_value('@preserve', Compacted, Result0, Result)
		).
	compact_pair('@index', Value, CompactionContext, _, compaction_environment(_, Property), Result0, Result, Options) :-
		!,
		(	Property \== none,
			term_def_container(CompactionContext, Property, Container),
			member('@index', Container) ->
			Result = Result0
		;	compact_iri(CompactionContext, '@index', none, true, false, Alias, Options),
			set_pair_value(Alias, Value, Result0, Result)
		).
	compact_pair(Key, Value, CompactionContext, _, _, Result0, Result, Options) :-
		( Key == '@direction'; Key == '@language'; Key == '@value' ),
		!,
		compact_iri(CompactionContext, Key, none, true, false, Alias, Options),
		set_pair_value(Alias, Value, Result0, Result).
	compact_pair(Key, Value, CompactionContext, _, compaction_environment(InsideReverse, _), Result0, Result, Options) :-
		(	Value == [] ->
			compact_iri(CompactionContext, Key, Value, true, InsideReverse, ItemActiveProperty, Options),
			nest_result(CompactionContext, ItemActiveProperty, Result0, NestKey, NestPairs0),
			add_value(ItemActiveProperty, [], true, NestPairs0, NestPairs),
			store_nest(NestKey, NestPairs, Result0, Result)
		;	ensure_array(Value, Items),
			compact_items(Items, Key, CompactionContext, InsideReverse, Result0, Result, Options)
		).

	compact_reverse_pairs([], _, Result, Result, [], _).
	compact_reverse_pairs([Property-Value| Pairs], CompactionContext, Result0, Result, Remaining, Options) :-
		(	CompactionContext = compaction_context(Active, _, _),
			lookup_term_definition(Active, Property, Definition),
			term_definition_field(reverse, Definition, true) ->
			term_definition_field(container, Definition, Container),
			(	(	memberchk('@set', Container)
				;	^^option(compact_arrays(true), Options) -> fail
				;	true
				),
				\+ is_list(Value) ->
				ValueArray = [Value]
			;	ValueArray = Value
			),
			add_value(Property, ValueArray, false, Result0, Result1),
			Remaining = Remaining1
		;	Result1 = Result0,
			Remaining = [Property-Value| Remaining1]
		),
		compact_reverse_pairs(Pairs, CompactionContext, Result1, Result, Remaining1, Options).

	nest_result(CompactionContext, ItemActiveProperty, Result0, NestKey, NestPairs) :-
		CompactionContext = compaction_context(Active, _, _),
		(	lookup_term_definition(Active, ItemActiveProperty, Definition),
			term_definition_field(nest, Definition, value(NestTerm)) ->
			(	NestTerm == '@nest' ->
				NestKey = NestTerm
			;	lookup_term_definition(Active, NestTerm, NestDefinition),
				term_definition_field(iri, NestDefinition, '@nest') ->
				NestKey = NestTerm
			;	throw_json_ld_error(invalid_nest_value, NestTerm)
			),
			(	lookup_pair_value(NestKey, Result0, compacted_pairs(NestPairs)) ->
				true
			;	NestPairs = []
			)
		;	NestKey = none,
			NestPairs = Result0
		).

	store_nest(none, Pairs, _, Pairs) :-
		!.
	store_nest(NestKey, NestPairs, Result0, Result) :-
		set_pair_value(NestKey, compacted_pairs(NestPairs), Result0, Result).

	compact_items([], _, _, _, Result, Result, _).
	compact_items([Item| Items], Key, CompactionContext, InsideReverse, Result0, Result, Options) :-
		compact_item(Item, Key, CompactionContext, InsideReverse, Result0, Result1, Options),
		compact_items(Items, Key, CompactionContext, InsideReverse, Result1, Result, Options).

	compact_item(Item, Key, CompactionContext, InsideReverse, Result0, Result, Options) :-
		CompactionContext = compaction_context(Active, _, _),
		compact_iri(CompactionContext, Key, Item, true, InsideReverse, ItemActiveProperty, Options),
		nest_result(CompactionContext, ItemActiveProperty, Result0, NestKey, NestPairs0),
		(	lookup_term_definition(Active, ItemActiveProperty, Definition) ->
			term_definition_field(container, Definition, Container)
		;	Definition = none,
			Container = []
		),
		(	( memberchk('@set', Container)
			;	ItemActiveProperty == '@graph'
			;	ItemActiveProperty == '@list'
			;	^^option(compact_arrays(false), Options)
			) ->
			AsArray = true
		;	AsArray = false
		),
		Item = json_object(ItemPairs),
		(	lookup_pair_value('@list', ItemPairs, ListItems) ->
			Element = ListItems
		;	graph_object(ItemPairs),
			lookup_pair_value('@graph', ItemPairs, GraphItems) ->
			Element = GraphItems
		;	Element = Item
		),
		compact_element_(CompactionContext, ItemActiveProperty, Element, Compacted, Options),
		% A JSON array supplies the set values. Keep each item opaque through framing cleanup.
		(	Compacted = json_data(Data),
			memberchk('@set', Container),
			is_array(Data) ->
			json_data_items(Data, Compacted0)
		;	Compacted0 = Compacted
		),
		(	lookup_pair_value('@list', ItemPairs, _) ->
			compact_list_item(Compacted0, ItemPairs, Container, ItemActiveProperty, CompactionContext, AsArray, NestPairs0, NestPairs, Options)
		;	graph_object(ItemPairs) ->
			compact_graph_item(Compacted0, ItemPairs, Container, ItemActiveProperty, CompactionContext, AsArray, NestPairs0, NestPairs, Options)
		;	\+ member('@graph', Container),
			(	member('@language', Container)
			;	member('@index', Container)
			;	member('@id', Container)
			;	member('@type', Container)
			) ->
			compact_map_item(Compacted0, ItemPairs, Container, ItemActiveProperty, Definition, CompactionContext, AsArray, NestPairs0, NestPairs, Options)
		;	add_value(ItemActiveProperty, Compacted0, AsArray, NestPairs0, NestPairs)
		),
		store_nest(NestKey, NestPairs, Result0, Result).

	graph_object(Pairs) :-
		lookup_pair_value('@graph', Pairs, _),
		all_keys_in(Pairs, ['@graph', '@id', '@index', '@context']).

	all_keys_in([], _).
	all_keys_in([Key-_| Pairs], Keys) :-
		memberchk(Key, Keys),
		all_keys_in(Pairs, Keys).

	compact_list_item(Compacted0, ItemPairs, Container, ItemActiveProperty, CompactionContext, AsArray, NestPairs0, NestPairs, Options) :-
		ensure_array(Compacted0, CompactedArray),
		(	member('@list', Container) ->
			(	lookup_pair_value(ItemActiveProperty, NestPairs0, _) ->
				throw_json_ld_error(compaction_to_list_of_lists, ItemActiveProperty)
			;	true
			),
			set_pair_value(ItemActiveProperty, CompactedArray, NestPairs0, NestPairs)
		;	compact_iri(CompactionContext, '@list', none, true, false, ListAlias, Options),
			ListPairs0 = [ListAlias-CompactedArray],
			(	lookup_pair_value('@index', ItemPairs, Index) ->
				compact_iri(CompactionContext, '@index', none, true, false, IndexAlias, Options),
				append(ListPairs0, [IndexAlias-Index], ListPairs)
			;	ListPairs = ListPairs0
			),
			add_value(ItemActiveProperty, json_object(ListPairs), AsArray, NestPairs0, NestPairs)
		).

	compact_graph_item(Compacted0, ItemPairs, Container, ItemActiveProperty, CompactionContext, AsArray, NestPairs0, NestPairs, Options) :-
		(	memberchk('@graph', Container),
			memberchk('@id', Container) ->
			(	lookup_pair_value('@id', ItemPairs, Id) ->
				compact_iri(CompactionContext, Id, none, false, false, MapKey, Options)
			;	compact_iri(CompactionContext, '@none', none, true, false, MapKey, Options)
			),
			add_value_to_map_entry(ItemActiveProperty, MapKey, Compacted0, AsArray, NestPairs0, NestPairs)
		;	memberchk('@graph', Container),
			memberchk('@index', Container),
			\+ lookup_pair_value('@id', ItemPairs, _) ->
			(	lookup_pair_value('@index', ItemPairs, Index) ->
				MapKey = Index
			;	MapKey = '@none'
			),
			add_value_to_map_entry(ItemActiveProperty, MapKey, Compacted0, AsArray, NestPairs0, NestPairs)
		;	memberchk('@graph', Container),
			\+ lookup_pair_value('@id', ItemPairs, _) ->
			(	is_list(Compacted0),
				Compacted0 = [_, _| _] ->
				compact_iri(CompactionContext, '@included', none, true, false, IncludedAlias, Options),
				Compacted = json_object([IncludedAlias-Compacted0])
			;	Compacted = Compacted0
			),
			add_value(ItemActiveProperty, Compacted, AsArray, NestPairs0, NestPairs)
		;	compact_iri(CompactionContext, '@graph', none, true, false, GraphAlias, Options),
			GraphPairs0 = [GraphAlias-Compacted0],
			(	lookup_pair_value('@id', ItemPairs, ItemId) ->
				compact_iri(CompactionContext, '@id', none, true, false, IdAlias, Options),
				compact_iri(CompactionContext, ItemId, none, false, false, CompactedId, Options),
				append(GraphPairs0, [IdAlias-CompactedId], GraphPairs1)
			;	GraphPairs1 = GraphPairs0
			),
			(	lookup_pair_value('@index', ItemPairs, ItemIndex) ->
				compact_iri(CompactionContext, '@index', none, true, false, IndexAlias, Options),
				append(GraphPairs1, [IndexAlias-ItemIndex], GraphPairs)
			;	GraphPairs = GraphPairs1
			),
			add_value(ItemActiveProperty, json_object(GraphPairs), AsArray, NestPairs0, NestPairs)
		).

	compact_map_item(Compacted0, ItemPairs, Container, ItemActiveProperty, Definition, CompactionContext, AsArray, NestPairs0, NestPairs, Options) :-
		(	Definition \== none,
			term_definition_field(index, Definition, value(IndexKey0)) ->
			IndexKey = IndexKey0
		;	IndexKey = '@index'
		),
		(	memberchk('@language', Container),
			lookup_pair_value('@value', ItemPairs, Value) ->
			Compacted = Value,
			(	lookup_pair_value('@language', ItemPairs, MapKey0) ->
				MapKey = MapKey0
			;	MapKey = none
			)
		;	memberchk('@index', Container),
			IndexKey == '@index' ->
			Compacted = Compacted0,
			(	lookup_pair_value('@index', ItemPairs, MapKey0) ->
				MapKey = MapKey0
			;	MapKey = none
			)
		;	member('@index', Container) ->
			CompactionContext = compaction_context(IndexActive, _, _),
			expand_iri(IndexActive, IndexKey, false, true, ExpandedIndexKey),
			(	lookup_pair_value(ExpandedIndexKey, ItemPairs, IndexValues0),
				ensure_array(IndexValues0, [IndexValue| _]) ->
				true
			;	IndexValue = none
			),
			compact_iri(CompactionContext, ExpandedIndexKey, IndexValue, true, false, ContainerKey, Options),
			split_first_value(Compacted0, ContainerKey, MapKey, Compacted)
		;	member('@id', Container) ->
			compact_iri(CompactionContext, '@id', none, true, false, ContainerKey, Options),
			(	is_object(Compacted0),
				Compacted0 = json_object(CompactedPairs0),
				lookup_pair_value(ContainerKey, CompactedPairs0, MapKey) ->
				delete_pair(ContainerKey, CompactedPairs0, CompactedPairs),
				Compacted = json_object(CompactedPairs)
			;	MapKey = none,
				Compacted = Compacted0
			)
		;	compact_iri(CompactionContext, '@type', none, true, false, ContainerKey, Options),
			split_first_value(Compacted0, ContainerKey, MapKey, Compacted1),
			(	is_object(Compacted1),
				Compacted1 = json_object([OnlyKey-_]),
				expands_to_id(CompactionContext, OnlyKey),
				lookup_pair_value('@id', ItemPairs, ItemId) ->
				compact_element_(CompactionContext, ItemActiveProperty, json_object(['@id'-ItemId]), Compacted, Options)
			;	Compacted = Compacted1
			)
		),
		(	MapKey == none ->
			compact_iri(CompactionContext, '@none', none, true, false, FinalKey, Options)
		;	FinalKey = MapKey
		),
		add_value_to_map_entry(ItemActiveProperty, FinalKey, Compacted, AsArray, NestPairs0, NestPairs).

	% takes the first value of a key of an object returning the object with the remaining values
	split_first_value(Compacted0, Key, First, Compacted) :-
		(	is_object(Compacted0),
			Compacted0 = json_object(Pairs0),
			lookup_pair_value(Key, Pairs0, Values0),
			ensure_array(Values0, [First0| Rest]),
			atom(First0) ->
			First = First0,
			delete_pair(Key, Pairs0, Pairs1),
			(	Rest == [] ->
				Pairs = Pairs1
			;	Rest = [Single] ->
				append(Pairs1, [Key-Single], Pairs)
			;	append(Pairs1, [Key-Rest], Pairs)
			),
			Compacted = json_object(Pairs)
		;	First = none,
			Compacted = Compacted0
		).

	expands_to_id(compaction_context(Active, _, _), Key) :-
		(	Key == '@id'
		;	lookup_term_definition(Active, Key, Definition),
			term_definition_field(iri, Definition, '@id')
		),
		!.

	add_value_to_map_entry(Property, MapKey, Compacted, AsArray, Pairs0, Pairs) :-
		(	lookup_pair_value(Property, Pairs0, compacted_pairs(MapPairs0)) ->
			true
		;	MapPairs0 = []
		),
		add_value(MapKey, Compacted, AsArray, MapPairs0, MapPairs),
		set_pair_value(Property, compacted_pairs(MapPairs), Pairs0, Pairs).

	% Accumulate arrays in reverse order, keeping the order of object keys.
	% Nested objects and container maps use the same accumulator.

	add_value(Key, Value, AsArray, Pairs0, Pairs) :-
		(	Value == [] ->
			(	AsArray == true,
				\+ lookup_pair_value(Key, Pairs0, _) ->
				set_pair_value(Key, [], Pairs0, Pairs)
			;	Pairs = Pairs0
			)
		;	is_array(Value) ->
			(	lookup_pair_value(Key, Pairs0, Existing) ->
				reversed_values(Existing, Reversed0)
			;	Reversed0 = []
			),
			prepend_reversed(Value, Reversed0, Reversed),
			set_pair_value(Key, compacted_values(Reversed), Pairs0, Pairs)
		;	lookup_pair_value(Key, Pairs0, Existing) ->
			reversed_values(Existing, Reversed),
			set_pair_value(Key, compacted_values([Value| Reversed]), Pairs0, Pairs)
		;	AsArray == true ->
			set_pair_value(Key, compacted_values([Value]), Pairs0, Pairs)
		;	set_pair_value(Key, Value, Pairs0, Pairs)
		).

	reversed_values(compacted_values(Reversed), Reversed) :-
		!.
	reversed_values(Value, Reversed) :-
		(	is_array(Value) ->
			reverse(Value, Reversed)
		;	finish_accumulated_value(Value, Item),
			Reversed = [Item]
		).

	prepend_reversed([], Reversed, Reversed).
	prepend_reversed([Value| Values], Reversed0, Reversed) :-
		prepend_reversed(Values, [Value| Reversed0], Reversed).

	finish_accumulated_pairs([], []).
	finish_accumulated_pairs([Key-Value0| Pairs0], [Key-Value| Pairs]) :-
		finish_accumulated_value(Value0, Value),
		finish_accumulated_pairs(Pairs0, Pairs).

	finish_accumulated_value(compacted_values(Reversed), Values) :-
		!,
		reverse(Reversed, Values).
	finish_accumulated_value(compacted_pairs(Pairs0), json_object(Pairs)) :-
		!,
		finish_accumulated_pairs(Pairs0, Pairs).
	finish_accumulated_value(Value, Value).

	% Keep JSON literal data opaque until the compacted result is finalized.

	json_data_items([], []).
	json_data_items([Value| Values], [json_data(Value)| Items]) :-
		json_data_items(Values, Items).

	finish_compaction(json_data(Value), _, Value) :-
		!.
	finish_compaction(json_object(Pairs), Framing, Result) :-
		!,
		(	Framing == true,
			Pairs = [Key-Preserved],
			Key == '@preserve' ->
			finish_preserved_value(Preserved, Result)
		;	finish_compaction_pairs(Pairs, Framing, ResultPairs),
			Result = json_object(ResultPairs)
		).
	finish_compaction([Item| Items], Framing, Result) :-
		!,
		finish_compaction(Item, Framing, Value),
		finish_compaction_list(Items, Framing, Values),
		(	Framing == true,
			Values == [],
			Value == json_literal(null),
			Item \= json_data(_) ->
			Result = []
		;	Result = [Value| Values]
		).
	finish_compaction(Value, _, Value).

	finish_preserved_value(Preserved0, Result) :-
		(	Preserved0 = [First| _] ->
			Preserved = First
		;	Preserved = Preserved0
		),
		(	Preserved == '@null' ->
			Result = json_literal(null)
		;	finish_compaction(Preserved, true, Result)
		).

	finish_compaction_list([], _, []).
	finish_compaction_list([Value| Values], Framing, [Result| Results]) :-
		finish_compaction(Value, Framing, Result),
		finish_compaction_list(Values, Framing, Results).

	finish_compaction_pairs([], _, []).
	finish_compaction_pairs([Key-Value| Pairs], Framing, [Key-Result| Results]) :-
		finish_compaction(Value, Framing, Result),
		finish_compaction_pairs(Pairs, Framing, Results).

:- end_object.
