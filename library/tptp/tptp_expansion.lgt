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


:- object(tptp_expansion,
	implements(expanding)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-04,
		comment is 'Opt-in expansion of bare TPTP problem items for provider objects.'
	]).

	term_expansion(Term, Expanded) :-
		logtalk_load_context(entity_relation, implements_protocol(_, tptp_problem_protocol, _)),
		\+ structural_directive(Term),
		!,
		(	item(Term, Item) ->
			origin(Origin),
			Expanded = tptp_item(Item, Origin)
		;	domain_error(tptp_syntax, Term)
		).

	structural_directive((:- end_object)).
	structural_directive((:- info(_))).
	structural_directive((:- set_logtalk_flag(_, _))).

	origin(object(Entity)) :-
		logtalk_load_context(entity_identifier, Entity).

	item(annotated(Language, Name, Role, Formula, Annotations), annotated(Language, Name, Role, Formula, Annotations)) :-
		!.
	item(include(File), include(File, all)) :-
		!.
	item(include(File, Names), include(File, Names)) :-
		!.
	item(comment(Kind, Text), comment(Kind, Text)) :-
		!.
	item(Term, annotated(Language, Name, Role, Formula, none)) :-
		Term =.. [Language, Name, Role, Formula],
		language(Language),
		!.
	item(Term, annotated(Language, Name, Role, Formula, source(Source))) :-
		Term =.. [Language, Name, Role, Formula, Source],
		language(Language),
		!.
	item(Term, annotated(Language, Name, Role, Formula, source(Source, UsefulInfo))) :-
		Term =.. [Language, Name, Role, Formula, Source, UsefulInfo],
		language(Language),
		!.

	language(thf).
	language(tff).
	language(tcf).
	language(fof).
	language(cnf).
	language(tpi).

:- end_object.
