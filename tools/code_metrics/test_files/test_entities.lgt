%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 2017-2027 Paulo Moura <pmoura@logtalk.org>
%  SPDX-FileCopyrightText: 2017 Ebrahim Azarisooreh <ebrahim.azarisooreh@gmail.com>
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


:- protocol(prot_a).

:- end_protocol.


:- protocol(prot_b,
	extends(prot_a)).

:- end_protocol.


:- category(cat_a,
	implements(prot_a)).

:- end_category.


:- object(obj_e).

	:- public([foo/0, fact/1]).
	:- dynamic(fact/1).

	foo :-
		true.

:- end_object.


:- object(obj_d).

	:- public([foo/0, bar/0]).

	bar :-
		true.

	foo :-
		obj_e::foo.

:- end_object.


:- object(obj_a,
	imports(cat_a)).

	:- public([foo/0, bar/0]).

	foo :-
		obj_d::bar.

	bar :-
		obj_d::foo,
		obj_e::foo.

	baz(_) :-
		foo.

	baz(_).

:- end_object.


:- object(obj_b,
	extends(obj_a)).

	:- public(foo/0).

	foo :-
		obj_e::assertz(fact(1)).

:- end_object.


:- object(obj_c,
	extends([obj_a, obj_b])).

	:- public(fact/1).
	:- dynamic(fact/1).

	foo :-
		true.

:- end_object.


:- category(cat_b,
	extends(cat_a),
	implements(prot_b)).

	foo :-
		::true.

:- end_category.


:- category(cat_d).

:- end_category.


:- category(cat_c,
	extends(cat_d)).

	foo :-
		obj_b::foo.

:- end_category.


:- object(bird,
	instantiates(bird)).

:- end_object.


:- object(herring,
	specializes(bird)).

:- end_object.


:- object(meta_vehicle,
	instantiates(meta_vehicle)).

:- end_object.


:- object(vehicle,
	instantiates(meta_vehicle)).

:- end_object.


:- object(car,
	instantiates(vehicle)).

:- end_object.


% avoid a warning with the next entity definitions
:- set_logtalk_flag(unknown_entities, silent).


:- object(class,
	instantiates(class),
	specializes(abstract_class)).

:- end_object.


:- object(object,
	instantiates(class)).

:- end_object.


:- object(abstract_class,
	instantiates(class),
	specializes(object)).

:- end_object.


% Halstead metric test entities

:- protocol(h_ptc).

	:- public(foo/1).
	:- public(bar/2).

	% two distinct predicates with a total of three arguments => Pn = 2; PAn = 3
	% no clauses => Cn = 0; CAn = 0

:- end_protocol.


:- category(h_ctg).

	:- public(foo/1).

	foo(X) :-
		bar(X).

	bar(1).
	bar(2).
	bar(3).

	% two distinct predicates, both with a single argument => Pn = 2; PAn = 2
	% one predicate call + four clauses => Cn = 5
	% one predicate call argument + four clause head arguments => CAn = 5

:- end_category.


:- object(h_obj,
	imports(h_ctg)).

	:- public(baz/1).

	baz(X) :-
		^^foo(X).

	local(F) :-
		logtalk::loaded_file(F).

	% four distinct predicates, all with a single argument => Pn = 4; PAn = 4
	% two predicate calls + two clauses => Cn = 4
	% two predicate call arguments + two clause head arguments => CAn = 4

:- end_object.


% LCOM metric test entities

% one connected component: p -> q -> r
:- object(lcom_obj_1).

	:- public([p/0, q/0, r/0]).

	p :- q.
	q :- r.
	r.

:- end_object.


% two connected components: {p,q} and {r,s}
:- object(lcom_obj_2).

	:- public([p/0, q/0, r/0, s/0]).

	p :- q.
	q.
	r :- s.
	s.

:- end_object.


% one component, single predicate with no internal calls
:- object(lcom_obj_3).

	:- public(p/0).

	p.

:- end_object.


:- object(lcom_initialization).

	:- initialization((init_data, init_log)).

	init_data.
	init_log.

:- end_object.


:- object(lcom_initialization_updates).

	:- dynamic([data/1, log/1]).
	:- initialization((assertz(data(ready)), assertz(log(started)))).

:- end_object.


% one component in a category: f -> g
:- category(lcom_cat_1).

	:- public([f/0, g/0]).

	f :- g.
	g.

:- end_category.


% coupling and RFC metric test entities

:- object(metric_target(_)).

	:- public([ping/0, fact/1]).
	:- dynamic(fact/1).

	ping.

:- end_object.


:- object(metric_peer(_)).

	:- public(ping/0).

	ping.

:- end_object.


:- object(metric_client).

	:- public([send/0, send/1]).

	send :-
		metric_peer(default)::ping.

	send(Peer) :-
		metric_peer(Peer)::ping.

:- end_object.


:- object(metric_sender(_)).

	:- public(send/1).

	send(X) :-
		metric_target(X)::ping,
		metric_peer(X)::ping.

:- end_object.


:- category(metric_updater(_)).

	:- public([update/2, clear/1]).

	update(X, Y) :-
		metric_target(X)::assertz(fact(Y)).

	clear(X) :-
		metric_target(X)::retractall(fact(_)).

:- end_category.


:- object(metric_mixed_sender).

	:- public([send/0, send/1, repeat_send/1]).

	send :-
		metric_peer(a)::ping,
		metric_peer(b)::ping.

	send(X) :-
		X::ping.

	repeat_send(X) :-
		X::ping.

:- end_object.


% RFC metric test entities

% only internal calls: p calls q (both in M)
% response set = {p/0, q/0} => RFC = 2
:- object(rfc_obj_1).

	:- public([p/0, q/0]).

	p :- q.
	q.

:- end_object.


% one external call: a calls b (internal), b calls rfc_obj_1::p (external)
% response set = {a/0, b/0, rfc_obj_1::p/0} => RFC = 3
:- object(rfc_obj_2).

	:- public([a/0, b/0]).

	a :- b.
	b :- rfc_obj_1::p.

:- end_object.


% only internal calls in a category: x calls y (both in M)
% response set = {x/0, y/0} => RFC = 2
:- category(rfc_cat_1).

	:- public([x/0, y/0]).

	x :- y.
	y.

:- end_category.


% Cognitive complexity metric test entities

% single-clause predicate, no recursion: score = 0
:- object(cogc_obj_1).

	:- public(p/0).

	p.

:- end_object.


% three-clause predicate, no recursion: (3-1) = 2; score = 2
:- object(cogc_obj_2).

	:- public([p/1, cache/1]).
	:- dynamic(cache/1).

	p(a).
	p(b).
	p(c).

:- end_object.


% two-clause predicate with direct recursion: (2-1) + 1 = 2; score = 2
:- object(cogc_obj_3).

	:- public(p/1).

	p([]).
	p([_|T]) :- p(T).

:- end_object.


% a/0: 2 clauses, not recursive => 1
% b/0: 1 clause, directly recursive => 1
% total score = 2
:- object(cogc_obj_4).

	:- public([a/0, b/0]).

	a.
	a :- b.

	b :- c, b.

	c.

:- end_object.


% category: f/0 with 2 clauses, no recursion: score = 1
:- category(cogc_cat_1).

	:- public(f/1).

	f(a).
	f(b).

:- end_category.


:- if(current_object(lines_metric)).

% limit aggregate scans to one source file; each file starts a cloc process
:- object(test_lines_metric,
	extends(lines_metric)).

	default_option(exclude_files(ExcludedFiles)) :-
		category_property(options, file(Source)),
		findall(File, (logtalk::loaded_file(File), File \== Source), ExcludedFiles).
	default_option(Option) :-
		^^default_option(Option),
		Option \= exclude_files(_).

:- end_object.

:- endif.
