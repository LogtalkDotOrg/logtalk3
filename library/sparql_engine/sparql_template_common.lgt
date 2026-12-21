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


:- category(sparql_template_common).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-12,
		comment is 'Blank node allocation for SPARQL templates.'
	]).

	:- protected(template_blank_labels/2).
	:- mode(template_blank_labels(+list(compound), -list(term)), one).
	:- info(template_blank_labels/2, [
		comment is 'Returns the distinct blank node labels in triple or quad templates.',
		argnames is ['Templates', 'Labels']
	]).

	:- protected(fresh_blank_bindings/6).
	:- mode(fresh_blank_bindings(+list(term), +list(compound), -list(compound), +integer, -integer, -list(compound)), one).
	:- info(fresh_blank_bindings/6, [
		comment is 'Allocates a fresh blank node for each template label, avoiding the given used nodes.',
		argnames is ['Labels', 'Used0', 'Used', 'Index0', 'Index', 'Bindings']
	]).

	:- uses(list, [
		member/2
	]).

	template_blank_labels(Templates, Labels) :-
		findall(
			Label,
			(	member(Template, Templates),
				template_blank(Template, Label)
			),
			Unsorted
		),
		sort(Unsorted, Labels).

	template_blank(t(Subject, _, _), Label) :-
		template_blank_term(Subject, Label).
	template_blank(t(_, _, Object), Label) :-
		template_blank_term(Object, Label).
	template_blank(q(Subject, _, _, _), Label) :-
		template_blank_term(Subject, Label).
	template_blank(q(_, _, Object, _), Label) :-
		template_blank_term(Object, Label).
	template_blank(q(_, _, _, Graph), Label) :-
		template_blank_term(Graph, Label).

	template_blank_term(blank(Label), Label).
	template_blank_term(triple_term(Subject, _, _), Label) :-
		template_blank_term(Subject, Label).
	template_blank_term(triple_term(_, _, Object), Label) :-
		template_blank_term(Object, Label).

	fresh_blank_bindings([], Used, Used, Index, Index, []).
	fresh_blank_bindings([Label| Labels], Used0, Used, Index0, Index, [Label-Node| Bindings]) :-
		fresh_blank(Used0, Index0, Next, Node),
		fresh_blank_bindings(Labels, [Node| Used0], Used, Next, Index, Bindings).

	fresh_blank(Used, Index, Next, Node) :-
		number_codes(Index, Codes),
		atom_codes(Suffix, Codes),
		atom_concat(sparql, Suffix, Label),
		Candidate = bnode(Label),
		Following is Index + 1,
		(	member(Candidate, Used) ->
			fresh_blank(Used, Following, Next, Node)
		;	Node = Candidate,
			Next = Following
		).

:- end_category.
