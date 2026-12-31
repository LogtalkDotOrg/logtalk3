%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 2017-2022 Paulo Moura <pmoura@logtalk.org>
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


:- object(coupling_metric_tests,
	imports(code_metrics_utilities),
	extends(lgtunit)).

	:- info([
		version is 0:7:0,
		author is 'Ebrahim Azarisooreh',
		date is 2026-12-31,
		comment is 'Unit tests for entity coupling code metric.'
	]).

	:- uses(lgtunit, [
		op(700, xfx, =~=), (=~=)/2
	]).

	cover(code_metric).
	cover(code_metrics_utilities).
	cover(coupling_metric).

	test(coupling_obj_a) :-
		coupling_is(obj_a, 3, 2, 0.6, 0.0, 0.4).

	test(coupling_obj_b) :-
		coupling_is(obj_b, 2, 2, 0.5, 0.0, 0.5).

	test(coupling_obj_c) :-
		coupling_is(obj_c, 2, 0, 1.0, 0.0, 0.0).

	test(coupling_obj_d) :-
		coupling_is(obj_d, 1, 1, 0.5, 0.0, 0.5).

	test(coupling_obj_e) :-
		coupling_is(obj_e, 0, 3, 0.0, 0.0, 1.0).

	test(coupling_cat_a) :-
		coupling_is(cat_a, 1, 2, 0.3333333333333333, 0.0, 0.6666666666666667).

	test(coupling_cat_b) :-
		coupling_is(cat_b, 2, 0, 1.0, 0.0, 0.0).

	test(coupling_cat_c) :-
		coupling_is(cat_c, 2, 0, 1.0, 0.0, 0.0).

	test(coupling_cat_d) :-
		coupling_is(cat_d, 0, 1, 0.0, 0.0, 1.0).

	test(coupling_prot_a) :-
		coupling_is(prot_a, 0, 2, 0.0, 1.0, 0.0).

	test(coupling_prot_b) :-
		coupling_is(prot_b, 1, 1, 0.5, 1.0, 0.5).

	test(coupling_herring) :-
		coupling_is(herring, 1, 0, 1.0, 0.0, 0.0).

	test(coupling_bird) :-
		coupling_is(bird, 0, 1, 0.0, 0.0, 1.0).

	test(coupling_car) :-
		coupling_is(car, 1, 0, 1.0, 0.0, 0.0).

	test(coupling_meta_vehicle) :-
		coupling_is(meta_vehicle, 0, 1, 0.0, 0.0, 1.0).

	test(coupling_vehicle) :-
		coupling_is(vehicle, 1, 1, 0.5, 0.0, 0.5).

	test(coupling_parametric_senders, true(var(Key))) :-
		coupling_is(metric_target(Key), 0, 2, 0.0, 0.0, 1.0).

	% utf_16le and utf_16be import the same category with different arguments.
	test(coupling_utf_16_character_set, true((var(Endian), Little == Score, Big == Score))) :-
		coupling_metric::entity_score(utf_16_character_set(Endian), Score),
		Score = ce_ca_i_a_d(_, 2, _, _, _),
		coupling_metric::entity_score(utf_16_character_set(little_endian), Little),
		coupling_metric::entity_score(utf_16_character_set(big_endian), Big).

	test(coupling_parametric_receivers) :-
		coupling_is(metric_sender(_), 2, 0, 1.0, 0.0, 0.0).

	test(coupling_parametric_updates) :-
		coupling_is(metric_updater(_), 1, 0, 1.0, 0.0, 0.0).

	test(coupling_mixed_receivers) :-
		coupling_is(metric_mixed_sender, 1, 0, 1.0, 0.0, 0.0).

	test(entity_calls_variable_receiver, false) :-
		^^entity_calls(metric_mixed_sender, send/1, _).

	test(entity_calls_variable_receiver_bound_query, false) :-
		^^entity_calls(metric_mixed_sender, send/1, metric_peer(a)::ping/0).

	% auxiliary predicates

	coupling_is(Entity, Ce, Ca, I, A, D) :-
		coupling_metric::entity_score(Entity, ce_ca_i_a_d(Ce0,Ca0,I0,A0,D0)),
		Ce == Ce0,
		Ca == Ca0,
		I =~= I0,
		A =~= A0,
		D =~= D0.

:- end_object.
