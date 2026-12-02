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


:- object(tests(_RandomObject_),
	extends(lgtunit)).

	:- info([
		version is 0:17:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Unit tests for the "random" library.',
		parnames is ['RandomObject']
	]).

	cover(_RandomObject_).

	:- uses(list, [
		length/2, min/2, max/2
	]).

	:- uses(integer, [
		between/3
	]).

	:- uses(lgtunit, [
		assertion/1
	]).

	% random/1 tests

	quick_check(random_random_1_01, _RandomObject_::random(-between(float, 0.0, 1.0)), [n(25)]).

	% between/3 tests

	quick_check(random_between_3_01, random_between_3_positive(-between(integer, 1, 4)), [n(25)]).

	quick_check(random_between_3_02, random_between_3_negative(-between(integer, -4, -1)), [n(25)]).

	% member/2 tests

	quick_check(random_member_2_01, random_member_2(-one_of(atom, [a,b,c,d,e,f,g,h,i,j])), [n(25)]).

	% select/3 tests

	quick_check(
		random_select_3_01,
		random_select_3(
			-property(atom, [Random]>>(list::member(Random,[a,b,c,d,e,f,g,h,i,j]))),
			-property(list(atom), [All]>>(list::msort(All,[a,b,c,d,e,f,g,h,i,j])))
		),
		[n(25)]
	).

	% select/4 tests

	quick_check(
		random_select_4_01,
		random_select_4(
			-property(atom, [Random]>>(list::member(Random,[a,b,c,d,e,f,g,h,i,j]))),
			{42},
			-property(list(atomic), [All]>>(list::msort(All,[42,a,b,c,d,e,f,g,h,i,j])))
		),
		[n(25)]
	).

	% swap/2 tests

	quick_check(
		random_swap_2_01,
		random_swap_2(
			-property(list(atom), [All]>>(list::msort(All,[a,b,c,d,e,f,g,h,i,j])))
		),
		[n(25)]
	).

	% swap_consecutive/2 tests

	quick_check(
		random_swap_consecutive_2_01,
		random_swap_consecutive_2(
			-property(list(atom), [All]>>(list::msort(All,[a,b,c,d,e,f,g,h,i,j])))
		),
		[n(25)]
	).

	% enumerate/2 tests

	quick_check(
		random_enumerate_2_01,
		random_enumerate_2(-property(list(integer), [Permutation]>>(list::msort(Permutation,[0,1,2,3,4,5,6,7,8,9])))),
		[n(25)]
	).

	% permutation/2 tests

	quick_check(
		random_permutation_2_01,
		random_permutation_2(-property(list(integer), [Permutation]>>(list::msort(Permutation,[0,1,2,3,4,5,6,7,8,9])))),
		[n(25)]
	).

	% sequence/4 tests

	quick_check(random_sequence_4_01, random_sequence_4_positive(-property(list(integer), [Sequence]>>(list::length(Sequence,10)))), [n(25)]).

	quick_check(random_sequence_4_02, random_sequence_4_positive(-list(integer,1,100)), [n(25)]).

	quick_check(random_sequence_4_03, random_sequence_4_negative(-property(list(integer), [Sequence]>>(list::length(Sequence,10)))), [n(25)]).

	quick_check(random_sequence_4_04, random_sequence_4_negative(-list(integer,-100,-1)), [n(25)]).

	% set/4 tests

	quick_check(random_set_4_01, random_set_4_positive(-property(list(integer), [Set]>>(list::msort(Set,Set)))), [n(25)]).

	quick_check(random_set_4_02, random_set_4_positive(-property(list(integer), [Set]>>(list::length(Set,10)))), [n(25)]).

	quick_check(random_set_4_03, random_set_4_positive(-list(integer,1,100)), [n(25)]).

	quick_check(random_set_4_04, random_set_4_negative(-property(list(integer), [Set]>>(list::msort(Set,Set)))), [n(25)]).

	quick_check(random_set_4_05, random_set_4_negative(-property(list(integer), [Set]>>(list::length(Set,10)))), [n(25)]).

	quick_check(random_set_4_06, random_set_4_negative(-list(integer,-100,-1)), [n(25)]).

	% get_seed/1 tests

	quick_check(random_get_seed_1_01, _RandomObject_::get_seed(-ground), [condition(not_backend_random_object), n(25)]).

	% set_seed/1 tests

	quick_check(random_set_seed_1_01, random_set_seed_1(-ground), [condition(not_backend_random_object), n(25)]).

	% categorical/2 tests

	test(random_categorical_2_01, true(Index == 3)) :-
		_RandomObject_::categorical([0, 0, 2.5, 0], Index).

	test(random_categorical_2_02, true((668 =< Length, Length =< 832))) :-
		findall(1, (between(1,1000,_), _RandomObject_::categorical([1, 3], 2)), List),
		length(List, Length).

	test(random_categorical_2_03, true(Indexes == [])) :-
		findall(Index, (between(1,1000,_), _RandomObject_::categorical([1, 0, 1, 0], Index), (Index == 2; Index == 4)), Indexes).

	test(random_categorical_2_04, true((Min >= 1, Max =< 5))) :-
		findall(Index, (between(1,200,_), _RandomObject_::categorical([0.2, 0.2, 0.2, 0.2, 0.2], Index)), Indexes),
		min(Indexes, Min),
		max(Indexes, Max).

	test(random_categorical_2_05, false) :-
		_RandomObject_::categorical([], _).

	test(random_categorical_2_06, false) :-
		_RandomObject_::categorical([0, 0.0], _).

	test(random_categorical_2_07, false) :-
		_RandomObject_::categorical([1, -1, 2], _).

	test(random_categorical_2_08, false) :-
		_RandomObject_::categorical([1, a, 2], _).

	% maybe/0 tests

	test(random_maybe_0_01,  true((450 =< Length, Length =< 550))) :-
		findall(1, (between(1,1000,_), _RandomObject_::maybe), List),
		% 2% margin for checking for an even distribution
		length(List, Length).

	% maybe/1 tests

	test(random_maybe_1_01,  true((450 =< Length, Length =< 550))) :-
		findall(1, (between(1,1000,_), _RandomObject_::maybe(0.5)), List),
		% 2% margin for checking for an even distribution
		length(List, Length).

	% maybe/2 tests

	test(random_maybe_2_01,  true((450 =< Length, Length =< 550))) :-
		findall(1, (between(1,1000,_), _RandomObject_::maybe(5,10)), List),
		% 2% margin for checking for an even distribution
		length(List, Length).

	% maybe_call/1 tests

	test(random_maybe_call_1_01,  true((450 =< Length, Length =< 550))) :-
		findall(1, (between(1,1000,_), _RandomObject_::maybe_call(true)), List),
		% 2% margin for checking for an even distribution
		length(List, Length).

	% maybe_call/2 tests

	test(random_maybe_call_2_01,  true((450 =< Length, Length =< 550))) :-
		findall(1, (between(1,1000,_), _RandomObject_::maybe_call(0.5,true)), List),
		% 2% margin for checking for an even distribution
		length(List, Length).

	% sample/3-4 tests

	test(random_sample_boundaries, deterministic) :-
		_RandomObject_::sample([], 0, []),
		_RandomObject_::sample([], 1, []),
		_RandomObject_::sample([a], 0, []),
		_RandomObject_::sample([a,b], 2, [a,b]),
		_RandomObject_::sample([a,b], 3, [a,b]),
		_RandomObject_::sample([], 0, 0, []),
		_RandomObject_::sample([], 0, 1, []),
		_RandomObject_::sample([a], 1, 0, []),
		_RandomObject_::sample([a,b], 2, 2, [a,b]),
		_RandomObject_::sample([a,b], 2, 3, [a,b]).

	test(random_sample_invalid_size, fail) :-
		_RandomObject_::sample([a,b], -1, _).

	test(random_sample_invalid_length, fail) :-
		_RandomObject_::sample([a,b], -1, 1, _).

	test(random_sample_preserves_positions, deterministic) :-
		forall(
			between(0, 7, Count),
			(	Input = [s(Variable),s(a),a,a,s(Other),s(Variable),b],
				_RandomObject_::sample(Input, 7, Count, Sample),
				length(Sample, Count),
				assertion(var(Variable)),
				assertion(var(Other)),
				identity_subsequence(Input, Sample),
				_RandomObject_::sample(Input, Count, SampleWithoutLength),
				length(SampleWithoutLength, Count),
				assertion(var(Variable)),
				assertion(var(Other)),
				identity_subsequence(Input, SampleWithoutLength)
			)
		).

	test(random_sample_repeatable, deterministic, [condition(not_backend_random_object)]) :-
		forall(
			between(0, 5, Count),
			(	_RandomObject_::get_seed(Seed),
				_RandomObject_::sample([a,b,c,d], Count, First),
				_RandomObject_::get_seed(FirstSeed),
				_RandomObject_::set_seed(Seed),
				_RandomObject_::sample([a,b,c,d], 4, Count, Second),
				_RandomObject_::get_seed(SecondSeed),
				assertion(First == Second),
				assertion(FirstSeed == SecondSeed)
			)
		).

	quick_check(random_sample_properties,
		sample_properties(+between(integer, 0, 100), +between(integer, 0, 100)), [n(50)]).

	test(random_sample_sparse_dense_middle, all(sample_properties(100, Count))) :-
		list::member(Count, [1,2,49,50,51,98,99]).

	% auxiliary predicates

	random_between_3_positive(Random) :-
		_RandomObject_::between(1, 4, Random).

	random_between_3_negative(Random) :-
		_RandomObject_::between(-4, -1, Random).

	random_member_2(N) :-
		_RandomObject_::member(N, [a,b,c,d,e,f,g,h,i,j]).

	random_select_3(Random, [Random| Rest]) :-
		_RandomObject_::select(Random, [a,b,c,d,e,f,g,h,i,j], Rest).

	random_select_4(Random, New, [Random| NewList]) :-
		_RandomObject_::select(Random, [a,b,c,d,e,f,g,h,i,j], New, NewList).

	random_swap_2(NewList) :-
		_RandomObject_::swap([a,b,c,d,e,f,g,h,i,j], NewList).

	random_swap_consecutive_2(NewList) :-
		_RandomObject_::swap_consecutive([a,b,c,d,e,f,g,h,i,j], NewList).

	random_enumerate_2(List) :-
		findall(N, _RandomObject_::enumerate([0,1,2,3,4,5,6,7,8,9], N), List).

	random_permutation_2(Permutation) :-
		_RandomObject_::permutation([0,1,2,3,4,5,6,7,8,9], Permutation).

	random_sequence_4_positive(Sequence) :-
		_RandomObject_::sequence(10, 1, 100, Sequence).

	random_sequence_4_negative(Sequence) :-
		_RandomObject_::sequence(10, -100, -1, Sequence).

	random_set_4_positive(Set) :-
		_RandomObject_::set(10, 1, 100, Set).

	random_set_4_negative(Set) :-
		_RandomObject_::set(10, -100, -1, Set).

	random_set_seed_1(Seed) :-
		_RandomObject_::get_seed(Seed),
		_RandomObject_::set_seed(Seed).

	not_backend_random_object :-
		_RandomObject_ \== backend_random.

	identity_subsequence(_, []) :-
		!.
	identity_subsequence([Head| Tail], [Element| Rest]) :-
		(	Head == Element ->
			identity_subsequence(Tail, Rest)
		;	identity_subsequence(Tail, [Element| Rest])
		).

	sample_properties(Size, Count) :-
		findall(Number, between(1, Size, Number), Input),
		Expected is min(Size, Count),
		_RandomObject_::sample(Input, Size, Count, WithLength),
		length(WithLength, Expected),
		identity_subsequence(Input, WithLength),
		_RandomObject_::sample(Input, Count, WithoutLength),
		length(WithoutLength, Expected),
		identity_subsequence(Input, WithoutLength).

:- end_object.
