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


:- category(multioptions,
	implements(multioptions_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-16,
		comment is 'Processes named sets of options. Set names are atoms and options are compound terms whose functor is the option name.',
		see_also is [options]
	]).

	:- uses(list, [
		append/3, member/2, memberchk/2
	]).

	check_options(Set, Options) :-
		check_set(Set),
		check_options(Set, Options, Options).

	check_options(_, Options, _) :-
		var(Options),
		instantiation_error.
	check_options(Set, [Option| Options], Options0) :-
		!,
		check_option_(Set, Option),
		check_options(Set, Options, Options0).
	check_options(_, [], _) :-
		!.
	check_options(_, _, Options0) :-
		type_error(list, Options0).

	check_option(Set, Option) :-
		check_set(Set),
		check_option_(Set, Option).

	check_set(Set) :-
		(	atom(Set) ->
			true
		;	var(Set) ->
			instantiation_error
		;	type_error(atom, Set)
		).

	check_option_(Set, Option) :-
		(	var(Option) ->
			instantiation_error
		;	\+ compound(Option) ->
			type_error(compound, Option)
		;	::valid_option(Set, Option) ->
			true
		;	domain_error(option, Option)
		).

	valid_options(Set, Options) :-
		atom(Set),
		valid_options_(Options, Set).

	valid_options_(Options, _) :-
		var(Options),
		!,
		fail.
	valid_options_([Option| Options], Set) :-
		compound(Option),
		once(::valid_option(Set, Option)),
		valid_options_(Options, Set).
	valid_options_([], _).

	default_options(Set, DefaultOptions) :-
		atom(Set),
		findall(DefaultOption, ::default_option(Set, DefaultOption), DefaultOptions).

	option(Set, Option, Options) :-
		atom(Set),
		option_template(Option, Template),
		memberchk(Template, Options),
		Option = Template.

	option(Set, Option, Options, Default) :-
		atom(Set),
		option_template(Option, Template),
		(	member(Template, Options) ->
			Option = Template
		;	Option = Default
		).

	option_template(Option, Template) :-
		functor(Option, Functor, Arity),
		functor(Template, Functor, Arity).

	merge_options(Set, UserOptions, Options) :-
		atom(Set),
		findall(
			DefaultOption,
			(	::default_option(Set, DefaultOption),
				option_template(DefaultOption, UserOption),
				\+ member(UserOption, UserOptions)
			),
			DefaultOptions
		),
		append(UserOptions, DefaultOptions, Options0),
		fix_options_(Options0, Set, Options).

	fix_options(Set, Options, FixedOptions) :-
		atom(Set),
		fix_options_(Options, Set, FixedOptions).

	fix_options_([], _, []).
	fix_options_([Option| Options], Set, [FixedOption| FixedOptions]) :-
		(	::fix_option(Set, Option, FixedOption) ->
			true
		;	FixedOption = Option
		),
		fix_options_(Options, Set, FixedOptions).

	% linter warning definitions

	:- multifile(user::logtalk_linter_hook/7).

	user::logtalk_linter_hook(
		^^option(Set, Option, Options, Default),
		suspicious_calls,
		File, Lines, Type, Entity,
		suspicious_call(File, Lines, Type, Entity, ^^option(Set, Option, Options, Default), reason(as('default option has a different indicator than queried option')))
	) :-
		callable(Option),
		callable(Default),
		functor(Option, Functor, Arity),
		\+ functor(Default, Functor, Arity),
		once((
			logtalk_load_context(entity_relation, imports_category(_, multioptions, _))
		;	logtalk_load_context(entity_relation, extends_category(_, multioptions, _))
		)).

:- end_category.
