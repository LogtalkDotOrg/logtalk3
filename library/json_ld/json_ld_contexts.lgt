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


:- object(json_ld_contexts,
	imports(options)).

	:- info([
		version is 1:0:1,
		author is 'Paulo Moura',
		date is 2026-12-24,
		comment is 'Internal JSON-LD 1.1 context processing, term definition creation, and IRI expansion algorithms. Active contexts are ``active_context(Base, OriginalBase, Vocab, Language, Direction, Definitions, Previous)`` terms where ``Definitions`` is a list of ``Term-term_definition(Pairs)`` pairs. Not part of the public API of the ``json_ld`` library.'
	]).

	:- uses(json_ld_utils, [
		throw_json_ld_error/2, is_keyword/1, has_keyword_form/1, is_object/1, is_string/1, is_array/1,
		ensure_array/2, lookup_pair_value/3, set_pair_value/4, delete_pair/3, lookup_object_value/3,
		is_blank_node_identifier/1, is_absolute_iri/1, split_compact_iri/3, resolve_iri/3,
		ends_with_general_delimiter/1, lowercase_ascii/2, canonical_form/2
	]).

	:- uses(list, [
		append/3, length/2, member/2
	]).

	:- public(initial_context/2).
	:- mode(initial_context(+term, -compound), one).
	:- info(initial_context/2, [
		comment is 'Creates an initial active context for a base IRI (``none`` if there is no base IRI).',
		argnames is ['Base', 'Context']
	]).

	:- public(process_context/9).
	:- mode(process_context(+compound, +term, +term, +list, +atom, +atom, +atom, -compound, +list), one_or_error).
	:- info(process_context/9, [
		comment is 'Context processing algorithm. The arguments are the active context, the local context, the base URL, the list of remote contexts, the override protected flag, the propagate flag, the validate scoped context flag, the resulting active context, and the processing options.',
		argnames is ['Active', 'Local', 'Base', 'Remotes', 'Override', 'Propagate', 'Validate', 'New', 'Options'],
		exceptions is [
			'A local context item ``Context`` is neither null, a string, nor an object' - domain_error(json_ld_invalid_local_context, 'Context'),
			'A null context would remove protected terms' - domain_error(json_ld_invalid_context_nullification, json_literal(null)),
			'Loading the remote context at ``URL`` would exceed the context limit' - domain_error(json_ld_context_overflow, 'URL'),
			'No loader is configured or the loader fails to load the remote context at ``URL``' - domain_error(json_ld_loading_remote_context_failed, 'URL'),
			'The loader throws ``Error`` while loading the remote context at ``URL``' - domain_error(json_ld_loading_remote_context_failed, error('URL', 'Error')),
			'The remote document at ``URL`` has no ``@context`` entry' - domain_error(json_ld_invalid_remote_context, 'URL'),
			'The context imported from ``ImportURL`` is not an object' - domain_error(json_ld_invalid_remote_context, 'ImportURL'),
			'The ``@import`` value is not a string' - domain_error(json_ld_invalid_import_value, 'Import'),
			'The context imported from ``ImportURL`` contains another ``@import``' - domain_error(json_ld_invalid_context_entry, 'ImportURL'),
			'A context entry with value ``EntryValue`` requires JSON-LD 1.1 processing' - domain_error(json_ld_invalid_context_entry, 'EntryValue'),
			'The ``@version`` value is not the number 1.1' - domain_error(json_ld_context_version, 'Version'),
			'The context specifies version 1.1 in JSON-LD 1.0 processing mode' - domain_error(json_ld_processing_mode_conflict, 'Version'),
			'The ``@propagate`` value is not a boolean or propagation is unsupported in the processing mode' - domain_error(json_ld_context_propagate, 'PropagateValue'),
			'The default ``@protected`` value is not a boolean' - domain_error(json_ld_context_protected, 'ProtectedValue'),
			'The ``@base`` value is invalid or cannot be resolved' - domain_error(json_ld_context_base, 'BaseValue'),
			'The ``@vocab`` value is invalid for the processing mode' - domain_error(json_ld_context_vocab, 'VocabValue'),
			'The default language is neither a string nor null' - domain_error(json_ld_context_language, 'LanguageValue'),
			'The default direction is neither ``ltr``, ``rtl``, nor null' - domain_error(json_ld_context_direction, 'DirectionValue'),
			'The IRI mapping for a term depends on itself' - domain_error(json_ld_cyclic_iri_mapping, 'Term'),
			'A term definition attempts to redefine a keyword' - domain_error(json_ld_keyword_redefinition, 'Term'),
			'A term definition changes a protected term' - domain_error(json_ld_protected_term_redefinition, 'Term'),
			'The term is empty or its definition has an invalid form' - domain_error(json_ld_invalid_term_definition, 'Definition'),
			'``Key`` is an atom but not a valid key in a term definition' - domain_error(json_ld_invalid_term_definition, 'Key'),
			'A term definition entry with value ``EntryValue`` requires JSON-LD 1.1 processing' - domain_error(json_ld_invalid_term_definition, 'EntryValue'),
			'An ``@index`` entry has no matching ``@index`` container' - domain_error(json_ld_invalid_term_definition, '@index'),
			'The index mapping ``IndexValue`` is not a string or does not expand to an absolute IRI' - domain_error(json_ld_invalid_term_definition, 'IndexValue'),
			'The term cannot be used with the specified ``@prefix`` flag' - domain_error(json_ld_invalid_term_definition, 'Term'),
			'The ``@protected`` value in a term definition is not a boolean' - domain_error(json_ld_invalid_protected_value, 'ProtectedValue'),
			'The ``@type`` mapping is invalid' - domain_error(json_ld_invalid_type_mapping, 'TypeValue'),
			'The type mapping is incompatible with an ``@type`` container' - domain_error(json_ld_invalid_type_mapping, 'Type'),
			'A reverse property definition also specifies ``@id`` or ``@nest``' - domain_error(json_ld_invalid_reverse_property, 'Term'),
			'The container mapping is invalid for a reverse property' - domain_error(json_ld_invalid_reverse_property, 'ContainerValue'),
			'The ``@reverse`` value is not a valid IRI mapping' - domain_error(json_ld_invalid_iri_mapping, 'ReverseValue'),
			'The ``@id`` value is not a valid IRI mapping' - domain_error(json_ld_invalid_iri_mapping, 'IdValue'),
			'A term has no valid IRI mapping or expands inconsistently' - domain_error(json_ld_invalid_iri_mapping, 'Term'),
			'A term aliases ``@context``' - domain_error(json_ld_invalid_keyword_alias, 'Term'),
			'The ``@container`` mapping is invalid for the processing mode' - domain_error(json_ld_invalid_container_mapping, 'ContainerValue'),
			'Processing a scoped context throws ``Error``' - domain_error(json_ld_invalid_scoped_context, 'Error'),
			'A language mapping is neither a string nor null' - domain_error(json_ld_invalid_language_mapping, 'LanguageValue'),
			'A direction mapping is neither ``ltr``, ``rtl``, nor null' - domain_error(json_ld_invalid_base_direction, 'DirectionValue'),
			'The ``@nest`` mapping is not a string or names a keyword other than ``@nest``' - domain_error(json_ld_invalid_nest_value, 'NestValue'),
			'The ``@prefix`` value is not a boolean' - domain_error(json_ld_invalid_prefix_value, 'PrefixValue')
		]
	]).

	:- public(expand_iri/5).
	:- mode(expand_iri(+compound, +term, +atom, +atom, -term), one).
	:- info(expand_iri/5, [
		comment is 'IRI expansion algorithm without a local context. The arguments are the active context, the value, the document relative flag, the vocab flag, and the expanded IRI (``json_literal(null)`` if there is none).',
		argnames is ['Active', 'Value', 'DocumentRelative', 'Vocab', 'IRI']
	]).

	:- public(lookup_term_definition/3).
	:- mode(lookup_term_definition(+compound, +atom, -compound), zero_or_one).
	:- info(lookup_term_definition/3, [
		comment is 'Returns the term definition of a term in an active context.',
		argnames is ['Active', 'Term', 'Definition']
	]).

	:- public(term_definition_field/3).
	:- mode(term_definition_field(+atom, +compound, -term), zero_or_one).
	:- info(term_definition_field/3, [
		comment is 'Gets a field of a term definition. Optional fields (``language``, ``direction``, ``index``, ``nest``, and ``context``) fail when absent.',
		argnames is ['Field', 'Definition', 'Value']
	]).

	:- public(context_vocabulary/2).
	:- mode(context_vocabulary(+compound, -term), one).
	:- info(context_vocabulary/2, [
		comment is 'Returns the vocabulary mapping of an active context (``none`` if there is none).',
		argnames is ['Context', 'Vocab']
	]).

	:- public(context_base/2).
	:- mode(context_base(+compound, -term), one).
	:- info(context_base/2, [
		comment is 'Returns the base IRI of an active context (``none`` if there is none).',
		argnames is ['Context', 'Base']
	]).

	:- public(context_default_language/2).
	:- mode(context_default_language(+compound, -term), one).
	:- info(context_default_language/2, [
		comment is 'Returns the default language of an active context (``none`` if there is none).',
		argnames is ['Context', 'Language']
	]).

	:- public(context_default_direction/2).
	:- mode(context_default_direction(+compound, -term), one).
	:- info(context_default_direction/2, [
		comment is 'Returns the default base direction of an active context (``none`` if there is none).',
		argnames is ['Context', 'Direction']
	]).

	:- public(context_term_definitions/2).
	:- mode(context_term_definitions(+compound, -list), one).
	:- info(context_term_definitions/2, [
		comment is 'Returns the term definitions of an active context.',
		argnames is ['Context', 'Definitions']
	]).

	:- public(context_previous/2).
	:- mode(context_previous(+compound, -term), one).
	:- info(context_previous/2, [
		comment is 'Returns the previous context of an active context (``none`` if there is none).',
		argnames is ['Context', 'Previous']
	]).

	:- public(set_context_previous/3).
	:- mode(set_context_previous(+compound, +term, -compound), one).
	:- info(set_context_previous/3, [
		comment is 'Sets the previous context of an active context.',
		argnames is ['Context0', 'Previous', 'Context']
	]).

	initial_context(Base, active_context(Base, Base, none, none, none, [], none)).

	context_base(active_context(Base, _, _, _, _, _, _), Base).

	context_vocabulary(active_context(_, _, Vocab, _, _, _, _), Vocab).

	context_default_language(active_context(_, _, _, Language, _, _, _), Language).

	context_default_direction(active_context(_, _, _, _, Direction, _, _), Direction).

	context_term_definitions(active_context(_, _, _, _, _, Definitions, _), Definitions).

	context_previous(active_context(_, _, _, _, _, _, Previous), Previous).

	set_context_previous(active_context(B, O, V, L, D, T, _), Previous, active_context(B, O, V, L, D, T, Previous)).

	lookup_term_definition(active_context(_, _, _, _, _, Definitions, _), Term, Definition) :-
		lookup_pair_value(Term, Definitions, Definition).

	term_definition_field(Field, term_definition(Pairs), Value) :-
		(	lookup_pair_value(Field, Pairs, Value0) ->
			Value = Value0
		;	term_definition_field_default(Field, Value)
		).

	term_definition_field_default(iri, json_literal(null)).
	term_definition_field_default(prefix, false).
	term_definition_field_default(protected, false).
	term_definition_field_default(reverse, false).
	term_definition_field_default(type, none).
	term_definition_field_default(container, []).

	% context processing algorithm

	process_context(Active, Local, Base, Remotes, Override, Propagate0, Validate, New, Options) :-
		(	is_object(Local),
			lookup_object_value('@propagate', Local, PropagateValue) ->
			require_processing_mode_1_1(PropagateValue, context_propagate, Options),
			(	PropagateValue == json_literal(true) ->
				Propagate = true
			;	PropagateValue == json_literal(false) ->
				Propagate = false
			;	throw_json_ld_error(context_propagate, PropagateValue)
			)
		;	Propagate = Propagate0
		),
		(	Propagate == false,
			context_previous(Active, none) ->
			set_context_previous(Active, Active, Result0)
		;	Result0 = Active
		),
		ensure_array(Local, Contexts),
		process_contexts(Contexts, Result0, Active, Base, Remotes, Override, Propagate, Validate, New, Options).

	require_processing_mode_1_1(Culprit, Error, Options) :-
		(	^^option(processing_mode(Mode), Options),
			Mode == '1.0' ->
			throw_json_ld_error(Error, Culprit)
		;	true
		).

	process_contexts([], Result, _, _, _, _, _, _, Result, _).
	process_contexts([Context| Contexts], Result0, Active, Base, Remotes, Override, Propagate, Validate, Result, Options) :-
		process_context_item(Context, Result0, Active, Base, Remotes, Override, Propagate, Validate, Result1, Options),
		process_contexts(Contexts, Result1, Active, Base, Remotes, Override, Propagate, Validate, Result, Options).

	process_context_item(json_literal(null), Result0, Active, _, _, Override, Propagate, _, Result, _) :-
		!,
		(	Override == false,
			protected_terms(Result0) ->
			throw_json_ld_error(invalid_context_nullification, json_literal(null))
		;	true
		),
		Active = active_context(_, OriginalBase, _, _, _, _, _),
		initial_context(OriginalBase, Initial),
		(	Propagate == false ->
			context_previous(Result0, Previous),
			set_context_previous(Initial, Previous, Result)
		;	Result = Initial
		).
	process_context_item(Context, Result0, _, Base, Remotes, Override, Propagate, Validate, Result, Options) :-
		is_string(Context),
		!,
		resolve_iri(Base, Context, URL),
		(	Validate == false,
			member(URL, Remotes) ->
			Result = Result0
		;	length(Remotes, Length),
			Length > 4096 ->
			throw_json_ld_error(context_overflow, URL)
		;	load_context(URL, Loaded, DocumentURL, Options),
			process_context(Result0, Loaded, DocumentURL, [URL| Remotes], Override, Propagate, Validate, Result, Options)
		).
	process_context_item(Context, Result0, _, Base, Remotes, Override, _, Validate, Result, Options) :-
		is_object(Context),
		!,
		process_context_object(Context, Result0, Base, Remotes, Override, Validate, Result, Options).
	process_context_item(Context, _, _, _, _, _, _, _, _, _) :-
		throw_json_ld_error(invalid_local_context, Context).

	protected_terms(Context) :-
		context_term_definitions(Context, Definitions),
		member(_-Definition, Definitions),
		term_definition_field(protected, Definition, true),
		!.

	load_context(URL, Context, DocumentURL, Options) :-
		^^option(loader(Loader), Options, loader(none)),
		(	Loader == none ->
			throw_json_ld_error(loading_remote_context_failed, URL)
		;	true
		),
		(	catch(call(Loader, URL, Document, DocumentURL0), Error, true) ->
			(	var(Error) ->
				true
			;	throw_json_ld_error(loading_remote_context_failed, error(URL, Error))
			)
		;	throw_json_ld_error(loading_remote_context_failed, URL)
		),
		(	var(DocumentURL0) ->
			DocumentURL = URL
		;	DocumentURL = DocumentURL0
		),
		(	is_object(Document),
			lookup_object_value('@context', Document, Context) ->
			true
		;	throw_json_ld_error(invalid_remote_context, URL)
		).

	process_context_object(Context0, Result0, Base, Remotes, Override, Validate, Result, Options) :-
		Context0 = json_object(Pairs0),
		% @version
		(	lookup_pair_value('@version', Pairs0, Version) ->
			(	number(Version),
				Version >= 1.1,
				Version =< 1.1 ->
				true
			;	throw_json_ld_error(context_version, Version)
			),
			(	^^option(processing_mode(Mode), Options),
				Mode == '1.0' ->
				throw_json_ld_error(processing_mode_conflict, Version)
			;	true
			)
		;	true
		),
		% @import
		(	lookup_pair_value('@import', Pairs0, Import) ->
			require_processing_mode_1_1(Import, invalid_context_entry, Options),
			(	is_string(Import) ->
				true
			;	throw_json_ld_error(invalid_import_value, Import)
			),
			resolve_iri(Base, Import, ImportURL),
			load_context(ImportURL, ImportedContext, _, Options),
			(	is_object(ImportedContext) ->
				true
			;	throw_json_ld_error(invalid_remote_context, ImportURL)
			),
			ImportedContext = json_object(ImportedPairs),
			(	lookup_pair_value('@import', ImportedPairs, _) ->
				throw_json_ld_error(invalid_context_entry, ImportURL)
			;	true
			),
			delete_pair('@import', Pairs0, Pairs1),
			merge_context_pairs(ImportedPairs, Pairs1, Pairs)
		;	Pairs = Pairs0
		),
		Context = json_object(Pairs),
		% @base
		(	Remotes == [],
			lookup_pair_value('@base', Pairs, BaseValue) ->
			process_base(BaseValue, Result0, Result1)
		;	Result1 = Result0
		),
		% @vocab
		(	lookup_pair_value('@vocab', Pairs, VocabValue) ->
			process_vocab(VocabValue, Result1, Result2, Options)
		;	Result2 = Result1
		),
		% @language
		(	lookup_pair_value('@language', Pairs, LanguageValue) ->
			process_language(LanguageValue, Result2, Result3)
		;	Result3 = Result2
		),
		% @direction
		(	lookup_pair_value('@direction', Pairs, DirectionValue) ->
			require_processing_mode_1_1(DirectionValue, invalid_context_entry, Options),
			process_direction(DirectionValue, Result3, Result4)
		;	Result4 = Result3
		),
		% @propagate
		(	lookup_pair_value('@propagate', Pairs, PropagateValue) ->
			require_processing_mode_1_1(PropagateValue, invalid_context_entry, Options),
			(	( PropagateValue == json_literal(true); PropagateValue == json_literal(false) ) ->
				true
			;	throw_json_ld_error(context_propagate, PropagateValue)
			)
		;	true
		),
		% @protected
		(	lookup_pair_value('@protected', Pairs, ProtectedValue) ->
			require_processing_mode_1_1(ProtectedValue, invalid_context_entry, Options),
			(	ProtectedValue == json_literal(true) ->
				Protected = true
			;	ProtectedValue == json_literal(false) ->
				Protected = false
			;	throw_json_ld_error(context_protected, ProtectedValue)
			)
		;	Protected = false
		),
		% term definitions
		Environment = definition_environment(Base, Protected, Override, Remotes, Validate, Options),
		define_terms(Pairs, Context, Environment, definition_state(Result4, []), definition_state(Result, _)).

	merge_context_pairs([], Pairs, Pairs).
	merge_context_pairs([Key-Value| ImportedPairs], Pairs0, Pairs) :-
		(	lookup_pair_value(Key, Pairs0, _) ->
			Pairs1 = Pairs0
		;	append(Pairs0, [Key-Value], Pairs1)
		),
		merge_context_pairs(ImportedPairs, Pairs1, Pairs).

	process_base(json_literal(null), active_context(_, O, V, L, D, T, P), active_context(none, O, V, L, D, T, P)) :-
		!.
	process_base(Value, active_context(B, O, V, L, D, T, P), active_context(Base, O, V, L, D, T, P)) :-
		is_string(Value),
		!,
		(	is_absolute_iri(Value) ->
			Base = Value
		;	B \== none ->
			resolve_iri(B, Value, Base)
		;	throw_json_ld_error(context_base, Value)
		).
	process_base(Value, _, _) :-
		throw_json_ld_error(context_base, Value).

	process_vocab(json_literal(null), active_context(B, O, _, L, D, T, P), active_context(B, O, none, L, D, T, P), _) :-
		!.
	process_vocab(Value, Context0, Context, Options) :-
		is_string(Value),
		!,
		(	^^option(processing_mode(Mode), Options),
			Mode == '1.0',
			\+ blank_or_absolute(Value) ->
			throw_json_ld_error(context_vocab, Value)
		;	true
		),
		expand_iri(Context0, Value, true, true, Vocab),
		Context0 = active_context(B, O, _, L, D, T, P),
		Context = active_context(B, O, Vocab, L, D, T, P).
	process_vocab(Value, _, _, _) :-
		throw_json_ld_error(context_vocab, Value).

	blank_or_absolute(Value) :-
		(	is_blank_node_identifier(Value)
		;	is_absolute_iri(Value)
		),
		!.

	process_language(json_literal(null), active_context(B, O, V, _, D, T, P), active_context(B, O, V, none, D, T, P)) :-
		!.
	process_language(Value, active_context(B, O, V, _, D, T, P), active_context(B, O, V, Language, D, T, P)) :-
		is_string(Value),
		!,
		lowercase_ascii(Value, Language).
	process_language(Value, _, _) :-
		throw_json_ld_error(context_language, Value).

	process_direction(json_literal(null), active_context(B, O, V, L, _, T, P), active_context(B, O, V, L, none, T, P)) :-
		!.
	process_direction(Value, active_context(B, O, V, L, _, T, P), active_context(B, O, V, L, Value, T, P)) :-
		(	Value == ltr
		;	Value == rtl
		),
		!.
	process_direction(Value, _, _) :-
		throw_json_ld_error(context_direction, Value).

	define_terms([], _, _, State, State).
	define_terms([Key-_| Pairs], Context, Environment, State0, State) :-
		(	context_keyword(Key) ->
			State1 = State0
		;	create_term_definition(Key, Context, Environment, State0, State1)
		),
		define_terms(Pairs, Context, Environment, State1, State).

	context_keyword('@base').
	context_keyword('@direction').
	context_keyword('@import').
	context_keyword('@language').
	context_keyword('@propagate').
	context_keyword('@protected').
	context_keyword('@version').
	context_keyword('@vocab').

	% create term definition algorithm; Environment is definition_environment(Base, Protected, Override, Remotes, Validate, Options)

	create_term_definition(Term, Local, Environment, State0, State) :-
		State0 = definition_state(Active, Defined),
		(	lookup_pair_value(Term, Defined, Flag) ->
			(	Flag == true ->
				State = State0
			;	throw_json_ld_error(cyclic_iri_mapping, Term)
			)
		;	Local = json_object(LocalPairs),
			lookup_pair_value(Term, LocalPairs, Value),
			define_term(Term, Value, Local, Environment, definition_state(Active, [Term-false| Defined]), State)
		).

	define_term('@type', Value, _, Environment, State0, State) :-
		!,
		Environment = definition_environment(_, Protected0, _, _, _, Options),
		(	^^option(processing_mode(Mode), Options),
			Mode == '1.0' ->
			throw_json_ld_error(keyword_redefinition, '@type')
		;	true
		),
		(	is_object(Value),
			Value = json_object(Pairs),
			Pairs \== [],
			type_definition_pairs(Pairs, Protected0, Protected) ->
			true
		;	throw_json_ld_error(keyword_redefinition, '@type')
		),
		State0 = definition_state(Active, _),
		(	lookup_term_definition(Active, '@type', Previous) ->
			true
		;	Previous = none
		),
		(	lookup_pair_value('@container', Pairs, _) ->
			Container = ['@set']
		;	Container = []
		),
		finish_definition('@type', term_definition([iri-'@type', container-Container, protected-Protected]), Previous, Environment, State0, State).
	define_term('', Value, _, _, _, _) :-
		!,
		throw_json_ld_error(invalid_term_definition, Value).
	define_term(Term, _, _, _, _, _) :-
		is_keyword(Term),
		!,
		throw_json_ld_error(keyword_redefinition, Term).
	define_term(Term, _, _, _, definition_state(Active, Defined), definition_state(Active, Defined1)) :-
		has_keyword_form(Term),
		!,
		set_pair_value(Term, true, Defined, Defined1).
	define_term(Term, Value, Local, Environment, State0, State) :-
		State0 = definition_state(Active0, Defined),
		(	lookup_term_definition(Active0, Term, Previous) ->
			true
		;	Previous = none
		),
		Active0 = active_context(B, O, V, L, D, Definitions0, P),
		delete_pair(Term, Definitions0, Definitions),
		Active1 = active_context(B, O, V, L, D, Definitions, P),
		(	Value == json_literal(null) ->
			Object = json_object(['@id'-json_literal(null)]),
			Simple = false
		;	is_string(Value) ->
			Object = json_object(['@id'-Value]),
			Simple = true
		;	is_object(Value) ->
			Object = Value,
			Simple = false
		;	throw_json_ld_error(invalid_term_definition, Value)
		),
		Object = json_object(Pairs),
		check_definition_keys(Pairs),
		Environment = definition_environment(_, Protected0, _, _, _, Options),
		% protected
		(	lookup_pair_value('@protected', Pairs, ProtectedValue) ->
			require_processing_mode_1_1(ProtectedValue, invalid_term_definition, Options),
			(	ProtectedValue == json_literal(true) ->
				Protected = true
			;	ProtectedValue == json_literal(false) ->
				Protected = false
			;	throw_json_ld_error(invalid_protected_value, ProtectedValue)
			)
		;	Protected = Protected0
		),
		% type
		(	lookup_pair_value('@type', Pairs, TypeValue) ->
			(	is_string(TypeValue) ->
				true
			;	throw_json_ld_error(invalid_type_mapping, TypeValue)
			),
			expand_iri_with_local_context(TypeValue, false, true, Local, Environment, definition_state(Active1, Defined), State1, TypeIRI),
			(	valid_type_mapping(TypeIRI, Options) ->
				true
			;	throw_json_ld_error(invalid_type_mapping, TypeValue)
			),
			Type = TypeIRI
		;	State1 = definition_state(Active1, Defined),
			Type = none
		),
		(	lookup_pair_value('@reverse', Pairs, ReverseValue) ->
			define_reverse(Term, Pairs, ReverseValue, Type, Protected, Previous, Local, Environment, State1, State)
		;	define_forward(Term, Pairs, Simple, Type, Protected, Previous, Local, Environment, State1, State)
		).

	type_definition_pairs([], Protected, Protected).
	type_definition_pairs([Key-Value| Pairs], Protected0, Protected) :-
		(	Key == '@container' ->
			Value == '@set',
			Protected1 = Protected0
		;	Key == '@protected',
			(	Value == json_literal(true) ->
				Protected1 = true
			;	Value == json_literal(false),
				Protected1 = false
			)
		),
		type_definition_pairs(Pairs, Protected1, Protected).

	check_definition_keys([]).
	check_definition_keys([Key-_| Pairs]) :-
		(	definition_key(Key) ->
			check_definition_keys(Pairs)
		;	throw_json_ld_error(invalid_term_definition, Key)
		).

	definition_key('@id').
	definition_key('@reverse').
	definition_key('@container').
	definition_key('@context').
	definition_key('@direction').
	definition_key('@index').
	definition_key('@language').
	definition_key('@nest').
	definition_key('@prefix').
	definition_key('@protected').
	definition_key('@type').

	valid_type_mapping(IRI, Options) :-
		(	^^option(processing_mode(Mode), Options),
			Mode == '1.0' ->
			IRI \== '@json',
			IRI \== '@none'
		;	true
		),
		(	( IRI == '@id'; IRI == '@vocab'; IRI == '@json'; IRI == '@none' ) ->
			true
		;	atom(IRI),
			is_absolute_iri(IRI)
		).

	define_reverse(Term, Pairs, ReverseValue, Type, Protected, Previous, Local, Environment, State0, State) :-
		(	( lookup_pair_value('@id', Pairs, _); lookup_pair_value('@nest', Pairs, _) ) ->
			throw_json_ld_error(invalid_reverse_property, Term)
		;	true
		),
		(	is_string(ReverseValue) ->
			true
		;	throw_json_ld_error(invalid_iri_mapping, ReverseValue)
		),
		(	\+ is_keyword(ReverseValue),
			has_keyword_form(ReverseValue) ->
			State0 = definition_state(Active, Defined),
			set_pair_value(Term, true, Defined, Defined1),
			State = definition_state(Active, Defined1)
		;	expand_iri_with_local_context(ReverseValue, false, true, Local, Environment, State0, State1, IRI),
			(	atom(IRI),
				( is_blank_node_identifier(IRI); is_absolute_iri(IRI) ) ->
				true
			;	throw_json_ld_error(invalid_iri_mapping, ReverseValue)
			),
			define_fields(Term, Pairs, IRI, false, true, Type, Protected, Previous, Local, Environment, State1, State)
		).

	add_type_field(none, Fields, Fields) :-
		!.
	add_type_field(Type, Fields, [type-Type| Fields]).

	define_forward(Term, Pairs, Simple, Type, Protected, Previous, Local, Environment, State0, State) :-
		% IRI mapping
		(	lookup_pair_value('@id', Pairs, IdValue),
			IdValue \== Term ->
			define_iri_from_id(Term, IdValue, Simple, Local, Environment, State0, State1, IRI0, Prefix0, Skip),
			(	Skip == true ->
				State = State1,
				IRI = skip,
				Prefix = Prefix0
			;	IRI = IRI0,
				Prefix = Prefix0
			)
		;	define_iri_from_term(Term, Local, Environment, State0, State1, IRI),
			Prefix = false
		),
		(	IRI == skip ->
			true
		;	define_fields(Term, Pairs, IRI, Prefix, false, Type, Protected, Previous, Local, Environment, State1, State)
		).

	define_fields(Term, Pairs, IRI, Prefix, Reverse, Type, Protected, Previous, Local, Environment, State1, State) :-
		Environment = definition_environment(_, _, _, _, _, Options),
		State1 = definition_state(Active1, _),
		(	true,
			% container mapping
			(	lookup_pair_value('@container', Pairs, ContainerValue) ->
				(	Reverse == true ->
					(	( ContainerValue == '@set'; ContainerValue == '@index'; ContainerValue == json_literal(null) ) ->
						true
					;	throw_json_ld_error(invalid_reverse_property, ContainerValue)
					)
				;	true
				),
				(	ContainerValue == json_literal(null) ->
					Container = []
				;	container_mapping(ContainerValue, Container, Options)
				),
				(	member('@type', Container) ->
					(	Type == none ->
						Type1 = '@id'
					;	( Type == '@id'; Type == '@vocab' ),
						Type1 = Type
					->	true
					;	throw_json_ld_error(invalid_type_mapping, Type)
					)
				;	Type1 = Type
				)
			;	Container = [],
				Type1 = Type
			),
			% index
			(	lookup_pair_value('@index', Pairs, IndexValue) ->
				require_processing_mode_1_1(IndexValue, invalid_term_definition, Options),
				(	member('@index', Container) ->
					true
				;	throw_json_ld_error(invalid_term_definition, '@index')
				),
				(	is_string(IndexValue) ->
					true
				;	throw_json_ld_error(invalid_term_definition, IndexValue)
				),
				State1 = definition_state(Active1, Defined1),
				expand_iri_with_local_context(IndexValue, false, true, Local, Environment, definition_state(Active1, Defined1), State2, IndexIRI),
				(	atom(IndexIRI),
					is_absolute_iri(IndexIRI) ->
					true
				;	throw_json_ld_error(invalid_term_definition, IndexValue)
				),
				IndexFields = [index-value(IndexValue)]
			;	State2 = State1,
				IndexFields = []
			),
			% scoped context
			(	lookup_pair_value('@context', Pairs, ScopedContext) ->
				require_processing_mode_1_1(ScopedContext, invalid_term_definition, Options),
				State2 = definition_state(ScopedActive, _),
				Environment = definition_environment(Base, _, _, Remotes, _, _),
				catch(
					process_context(ScopedActive, ScopedContext, Base, Remotes, true, true, false, _, Options),
					Error,
					throw_json_ld_error(invalid_scoped_context, Error)
				),
				ContextFields = [context-scoped(ScopedContext, Base)]
			;	ContextFields = []
			),
			% language and direction
			(	lookup_pair_value('@language', Pairs, LanguageValue),
				Type1 == none ->
				(	LanguageValue == json_literal(null) ->
					LanguageFields = [language-value(json_literal(null))]
				;	is_string(LanguageValue) ->
					lowercase_ascii(LanguageValue, Lowercase),
					LanguageFields = [language-value(Lowercase)]
				;	throw_json_ld_error(invalid_language_mapping, LanguageValue)
				)
			;	LanguageFields = []
			),
			(	lookup_pair_value('@direction', Pairs, DirectionValue),
				Type1 == none ->
				(	DirectionValue == json_literal(null) ->
					DirectionFields = [direction-value(json_literal(null))]
				;	( DirectionValue == ltr; DirectionValue == rtl ) ->
					DirectionFields = [direction-value(DirectionValue)]
				;	throw_json_ld_error(invalid_base_direction, DirectionValue)
				)
			;	DirectionFields = []
			),
			% nest
			(	lookup_pair_value('@nest', Pairs, NestValue) ->
				require_processing_mode_1_1(NestValue, invalid_term_definition, Options),
				(	is_string(NestValue),
					( \+ is_keyword(NestValue); NestValue == '@nest' ) ->
					true
				;	throw_json_ld_error(invalid_nest_value, NestValue)
				),
				NestFields = [nest-value(NestValue)]
			;	NestFields = []
			),
			% prefix
			(	lookup_pair_value('@prefix', Pairs, PrefixValue) ->
				require_processing_mode_1_1(PrefixValue, invalid_term_definition, Options),
				(	( sub_atom(Term, _, _, _, ':'); sub_atom(Term, _, _, _, '/') ) ->
					throw_json_ld_error(invalid_term_definition, Term)
				;	true
				),
				(	PrefixValue == json_literal(true) ->
					Prefix1 = true
				;	PrefixValue == json_literal(false) ->
					Prefix1 = false
				;	throw_json_ld_error(invalid_prefix_value, PrefixValue)
				),
				(	Prefix1 == true,
					is_keyword(IRI) ->
					throw_json_ld_error(invalid_term_definition, Term)
				;	true
				)
			;	Prefix1 = Prefix
			),
			append(IndexFields, ContextFields, Fields1),
			append(LanguageFields, DirectionFields, Fields2),
			append(NestFields, Fields2, Fields3),
			append(Fields1, Fields3, Fields4),
			(	Reverse == true ->
				ReverseFields = [reverse-true]
			;	ReverseFields = []
			),
			append(ReverseFields, Fields4, Fields5),
			add_type_field(Type1, [iri-IRI, prefix-Prefix1, protected-Protected, container-Container| Fields5], Fields),
			finish_definition(Term, term_definition(Fields), Previous, Environment, State2, State)
		).

	container_mapping(Value, Container, Options) :-
		(	is_array(Value) ->
			require_processing_mode_1_1(Value, invalid_container_mapping, Options),
			Values = Value
		;	Values = [Value]
		),
		(	valid_container(Values, Options) ->
			sort_atoms(Values, Container)
		;	throw_json_ld_error(invalid_container_mapping, Value)
		).

	sort_atoms(Values, Sorted) :-
		list::sort(Values, Sorted).

	valid_container(Values, Options) :-
		all_container_keywords(Values),
		(	^^option(processing_mode(Mode), Options),
			Mode == '1.0' ->
			Values = [Value],
			( Value == '@list'; Value == '@set'; Value == '@index'; Value == '@language' )
		;	valid_container_combination(Values)
		).

	all_container_keywords([]).
	all_container_keywords([Value| Values]) :-
		(	Value == '@graph'
		;	Value == '@id'
		;	Value == '@index'
		;	Value == '@language'
		;	Value == '@list'
		;	Value == '@set'
		;	Value == '@type'
		),
		!,
		all_container_keywords(Values).

	valid_container_combination(Values0) :-
		list::sort(Values0, Values),
		valid_container_set(Values).

	valid_container_set(['@graph']).
	valid_container_set(['@graph', '@id']).
	valid_container_set(['@graph', '@index']).
	valid_container_set(['@graph', '@set']).
	valid_container_set(['@graph', '@id', '@set']).
	valid_container_set(['@graph', '@index', '@set']).
	valid_container_set(['@id']).
	valid_container_set(['@id', '@set']).
	valid_container_set(['@index']).
	valid_container_set(['@index', '@set']).
	valid_container_set(['@language']).
	valid_container_set(['@language', '@set']).
	valid_container_set(['@list']).
	valid_container_set(['@set']).
	valid_container_set(['@set', '@type']).
	valid_container_set(['@type']).

	define_iri_from_id(Term, IdValue, Simple, Local, Environment, State0, State, IRI, Prefix, Skip) :-
		(	IdValue == json_literal(null) ->
			State = State0,
			IRI = json_literal(null),
			Prefix = false,
			Skip = false
		;	is_string(IdValue) ->
			(	\+ is_keyword(IdValue),
				has_keyword_form(IdValue) ->
				State0 = definition_state(Active, Defined),
				set_pair_value(Term, true, Defined, Defined1),
				State = definition_state(Active, Defined1),
				IRI = skip,
				Prefix = false,
				Skip = true
			;	expand_iri_with_local_context(IdValue, false, true, Local, Environment, State0, State1, IRI0),
				(	atom(IRI0),
					( is_keyword(IRI0); is_blank_node_identifier(IRI0); is_absolute_iri(IRI0) ) ->
					true
				;	throw_json_ld_error(invalid_iri_mapping, IdValue)
				),
				(	IRI0 == '@context' ->
					throw_json_ld_error(invalid_keyword_alias, Term)
				;	true
				),
				IRI = IRI0,
				Skip = false,
				(	( has_colon_inside(Term); sub_atom(Term, _, _, _, '/') ) ->
					State1 = definition_state(Active1, Defined1),
					set_pair_value(Term, true, Defined1, Defined2),
					expand_iri_with_local_context(Term, false, true, Local, Environment, definition_state(Active1, Defined2), State, TermIRI),
					(	TermIRI == IRI ->
						true
					;	throw_json_ld_error(invalid_iri_mapping, Term)
					),
					Prefix = false
				;	State = State1,
					(	Simple == true,
						( ends_with_general_delimiter(IRI); is_blank_node_identifier(IRI) ) ->
						Prefix = true
					;	Prefix = false
					)
				)
			)
		;	throw_json_ld_error(invalid_iri_mapping, IdValue)
		).

	has_colon_inside(Term) :-
		sub_atom(Term, Before, 1, After, ':'),
		Before > 0,
		After > 0,
		!.

	define_iri_from_term(Term, Local, Environment, State0, State, IRI) :-
		(	has_colon_inside_or_end(Term, Prefix, Suffix) ->
			(	local_context_has_term(Prefix, Local) ->
				create_term_definition(Prefix, Local, Environment, State0, State1)
			;	State1 = State0
			),
			State1 = definition_state(Active1, _),
			(	lookup_term_definition(Active1, Prefix, PrefixDef),
				term_definition_field(iri, PrefixDef, PrefixIRI),
				PrefixIRI \== json_literal(null) ->
				atom_concat(PrefixIRI, Suffix, IRI),
				State = State1
			;	( is_absolute_iri(Term); is_blank_node_identifier(Term) ) ->
				IRI = Term,
				State = State1
			;	fallback_iri(Term, Local, Environment, State1, State, IRI)
			)
		;	sub_atom(Term, _, _, _, '/') ->
			expand_iri_with_local_context(Term, false, true, none, none, State0, State, IRI0),
			(	atom(IRI0),
				is_absolute_iri(IRI0) ->
				IRI = IRI0
			;	throw_json_ld_error(invalid_iri_mapping, Term)
			)
		;	fallback_iri(Term, Local, Environment, State0, State, IRI)
		).

	has_colon_inside_or_end(Term, Prefix, Suffix) :-
		sub_atom(Term, Before, 1, After, ':'),
		Before > 0,
		!,
		sub_atom(Term, 0, Before, _, Prefix),
		sub_atom(Term, _, After, 0, Suffix).

	fallback_iri('@type', _, _, State, State, '@type') :-
		!.
	fallback_iri(Term, _, _, State, State, IRI) :-
		State = definition_state(Active, _),
		context_vocabulary(Active, Vocab),
		Vocab \== none,
		!,
		atom_concat(Vocab, Term, IRI).
	fallback_iri(Term, _, _, _, _, _) :-
		throw_json_ld_error(invalid_iri_mapping, Term).

	local_context_has_term(Key, json_object(Pairs)) :-
		lookup_pair_value(Key, Pairs, _).

	% adds the definition to the active context honoring protected term redefinition rules

	finish_definition(Term, Definition0, Previous, Environment, definition_state(Active0, Defined0), definition_state(Active, Defined)) :-
		Environment = definition_environment(_, _, Override, _, _, _),
		(	Override == false,
			Previous \== none,
			term_definition_field(protected, Previous, true) ->
			(	same_definition(Definition0, Previous) ->
				Definition = Previous
			;	throw_json_ld_error(protected_term_redefinition, Term)
			)
		;	Definition = Definition0
		),
		Active0 = active_context(B, O, V, L, D, Definitions0, P),
		set_pair_value(Term, Definition, Definitions0, Definitions),
		Active = active_context(B, O, V, L, D, Definitions, P),
		set_pair_value(Term, true, Defined0, Defined).

	same_definition(term_definition(Pairs1), term_definition(Pairs2)) :-
		normalized_definition(Pairs1, Normalized),
		normalized_definition(Pairs2, Normalized).

	normalized_definition(Pairs0, Normalized) :-
		delete_pair(protected, Pairs0, Pairs1),
		defaults_applied(Pairs1, Pairs2),
		canonical_form(json_object(Pairs2), json_object(Normalized)).

	defaults_applied(Pairs0, Pairs) :-
		(	lookup_pair_value(prefix, Pairs0, _) ->
			Pairs1 = Pairs0
		;	Pairs1 = [prefix-false| Pairs0]
		),
		(	lookup_pair_value(reverse, Pairs1, _) ->
			Pairs = Pairs1
		;	Pairs = [reverse-false| Pairs1]
		).

	% IRI expansion algorithm

	expand_iri(Active, Value, DocumentRelative, Vocab, IRI) :-
		expand_iri_with_local_context(Value, DocumentRelative, Vocab, none, none, definition_state(Active, []), _, IRI).

	expand_iri_with_local_context(Value, _, _, _, _, State, State, Value) :-
		( Value == json_literal(null); \+ atom(Value) ),
		!.
	expand_iri_with_local_context(Value, _, _, _, _, State, State, Value) :-
		is_keyword(Value),
		!.
	expand_iri_with_local_context(Value, _, _, _, _, State, State, json_literal(null)) :-
		has_keyword_form(Value),
		!.
	expand_iri_with_local_context(Value, DocumentRelative, Vocab, Local, Environment, State0, State, IRI) :-
		define_if_needed(Value, Local, Environment, State0, State1),
		State1 = definition_state(Active1, _),
		(	lookup_term_definition(Active1, Value, Definition),
			term_definition_field(iri, Definition, TermIRI),
			is_keyword(TermIRI) ->
			State = State1,
			IRI = TermIRI
		;	Vocab == true,
			lookup_term_definition(Active1, Value, Definition) ->
			State = State1,
			term_definition_field(iri, Definition, IRI)
		;	split_compact_iri(Value, Prefix, Suffix) ->
			(	( Prefix == '_'; sub_atom(Suffix, 0, 2, _, '//') ) ->
				State = State1,
				IRI = Value
			;	define_if_needed(Prefix, Local, Environment, State1, State2),
				State2 = definition_state(Active2, _),
				(	lookup_term_definition(Active2, Prefix, PrefixDef),
					term_definition_field(iri, PrefixDef, PrefixIRI),
					PrefixIRI \== json_literal(null),
					term_definition_field(prefix, PrefixDef, true) ->
					State = State2,
					atom_concat(PrefixIRI, Suffix, IRI)
				;	is_absolute_iri(Value) ->
					State = State2,
					IRI = Value
				;	expand_iri_by_vocabulary_or_base(Value, DocumentRelative, Vocab, State2, State, IRI)
				)
			)
		;	expand_iri_by_vocabulary_or_base(Value, DocumentRelative, Vocab, State1, State, IRI)
		).

	expand_iri_by_vocabulary_or_base(Value, DocumentRelative, Vocab, State, State, IRI) :-
		State = definition_state(Active, _),
		context_vocabulary(Active, ActiveVocab),
		(	Vocab == true,
			ActiveVocab \== none ->
			atom_concat(ActiveVocab, Value, IRI)
		;	DocumentRelative == true ->
			context_base(Active, Base),
			resolve_iri(Base, Value, IRI)
		;	IRI = Value
		).

	define_if_needed(_, none, _, State, State) :-
		!.
	define_if_needed(Term, Local, Environment, State0, State) :-
		State0 = definition_state(_, Defined),
		(	local_context_has_term(Term, Local),
			\+ lookup_pair_value(Term, Defined, true) ->
			create_term_definition(Term, Local, Environment, State0, State)
		;	State = State0
		).

:- end_object.
