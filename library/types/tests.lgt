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


:- object(tests,
	extends(lgtunit)).

	:- info([
		version is 0:27:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Unit tests for the "types" library.'
	]).

	:- uses(lgtunit, [
		op(700, xfx, =~=), (=~=)/2,
		assertion/1, assertion/2
	]).

	test(type_checking_deterministic, true) :-
		forall(
			(	type::type(Type),
				ground(Type),
				type::arbitrary(Type, Value)
			),
			assertion(Type, lgtunit::deterministic(type::valid(Type,Value)))
		).

	test(term_numbervars_3_01, true(ground(Term))) :-
		Term = a(_,_,_),
		term::numbervars(Term, 0, _).

	test(term_numbervars_3_02, true(N == 3)) :-
		Term = a(_,_,_),
		term::numbervars(Term, 0, N).

	test(term_numbervars_3_03, true(N == 2)) :-
		Term = a(A,_,A),
		term::numbervars(Term, 0, N).

	test(term_numbervars_1_01, true(ground(Term))) :-
		Term = a(_,_,_),
		term::numbervars(Term).

	test(term_varnumbers_3_01, variant(Term, a(A,_,A))) :-
		term::varnumbers(a('$VAR'(0),'$VAR'(1),'$VAR'(0)), 0, Term).

	test(term_varnumbers_3_02, variant(Term, a('$VAR'(0),_,'$VAR'(0)))) :-
		term::varnumbers(a('$VAR'(0),'$VAR'(1),'$VAR'(0)), 1, Term).

	test(term_varnumbers_2_01, variant(Term, a(A,_,A))) :-
		term::varnumbers(a('$VAR'(0),'$VAR'(1),'$VAR'(0)), Term).

	test(atom_replace_sub_atom_4_01, true(Atom == axc)) :-
		atom::replace_sub_atom(b, x, abc, Atom).

	test(atom_replace_sub_atom_4_02, true(Atom == abc)) :-
		atom::replace_sub_atom(d, x, abc, Atom).

	test(atom_replace_sub_atom_4_03, true(Atom == axcxd)) :-
		atom::replace_sub_atom(b, x, abcbd, Atom).

	test(atom_replace_sub_atom_4_04, true(Atom == ac)) :-
		atom::replace_sub_atom(b, '', abc, Atom).

	test(atom_replace_sub_atom_4_05, true(Atom == abc)) :-
		atom::replace_sub_atom('', 'x', abc, Atom).

	test(atom_split_3_01, true(Atoms == [a,b,c])) :-
		atom::split(abc, '', Atoms).

	test(atom_split_3_02, true(Atoms == [a,c])) :-
		atom::split(abc, b, Atoms).

	test(atom_split_3_03, true(Atoms == [abc])) :-
		atom::split(abc, d, Atoms).

	test(atom_split_3_04, true(Atoms == [''])) :-
		atom::split('', d, Atoms).

	test(integer_sequence_3_01, false) :-
		integer::sequence(5, 3, _).

	test(integer_sequence_3_02, true(Sequence == [1,2,3])) :-
		integer::sequence(1, 3, Sequence).

	test(integer_sequence_3_03, true(Sequence == [-3,-2,-1])) :-
		integer::sequence(-3, -1, Sequence).

	test(integer_sequence_4_01, false) :-
		integer::sequence(5, 3, 2, _).

	test(integer_sequence_4_02, false) :-
		integer::sequence(1, 3, 0, _).

	test(integer_sequence_4_03, false) :-
		integer::sequence(1, 3, -2, _).

	test(integer_sequence_4_04, true(Sequence == [1,5])) :-
		integer::sequence(1, 7, 4, Sequence).

	test(integer_sequence_4_05, true(Sequence == [10,20,30,40,50,60,70,80,90,100])) :-
		integer::sequence(10, 100, 10, Sequence).

	test(integer_sequence_4_06, true(Sequence == [-100,-90,-80,-70,-60,-50,-40,-30,-20,-10])) :-
		integer::sequence(-100, -10, 10, Sequence).

	test(integer_power_sequence_4_01, true(Sequence == [1])) :-
		integer::power_sequence(0, 0, 2, Sequence).

	test(integer_power_sequence_4_02, true(Sequence == [1, 3, 9, 27, 81, 243])) :-
		integer::power_sequence(0, 5, 3, Sequence).

	test(natural_fibonacci_2_01, deterministic(Fibonacci == 0)) :-
		natural::fibonacci(0, Fibonacci).

	test(natural_fibonacci_2_02, deterministic(Fibonacci == 55)) :-
		natural::fibonacci(10, Fibonacci).

	test(natural_fibonacci_2_03, fail) :-
		natural::fibonacci(-1, _).

	test(natural_lucas_2_01, deterministic(Lucas == 2)) :-
		natural::lucas(0, Lucas).

	test(natural_lucas_2_02, deterministic(Lucas == 11)) :-
		natural::lucas(5, Lucas).

	test(natural_lucas_2_03, fail) :-
		natural::lucas(-1, _).

	test(natural_falling_factorial_3_01, deterministic(FallingFactorial == 1)) :-
		natural::falling_factorial(4, 0, FallingFactorial).

	test(natural_falling_factorial_3_02, deterministic(FallingFactorial == 20)) :-
		natural::falling_factorial(5, 2, FallingFactorial).

	test(natural_falling_factorial_3_03, deterministic(FallingFactorial == 120)) :-
		natural::falling_factorial(5, 5, FallingFactorial).

	test(natural_falling_factorial_3_04, fail) :-
		natural::falling_factorial(3, 4, _).

	test(natural_rising_factorial_3_01, deterministic(RisingFactorial == 1)) :-
		natural::rising_factorial(4, 0, RisingFactorial).

	test(natural_rising_factorial_3_02, deterministic(RisingFactorial == 30)) :-
		natural::rising_factorial(5, 2, RisingFactorial).

	test(natural_rising_factorial_3_03, deterministic(RisingFactorial == 0)) :-
		natural::rising_factorial(0, 3, RisingFactorial).

	test(natural_rising_factorial_3_04, fail) :-
		natural::rising_factorial(-1, 2, _).

	test(natural_catalan_2_01, deterministic(Catalan == 1)) :-
		natural::catalan(0, Catalan).

	test(natural_catalan_2_02, deterministic(Catalan == 14)) :-
		natural::catalan(4, Catalan).

	test(natural_catalan_2_03, fail) :-
		natural::catalan(-1, _).

	test(natural_subfactorial_2_01, deterministic(Subfactorial == 1)) :-
		natural::subfactorial(0, Subfactorial).

	test(natural_subfactorial_2_02, deterministic(Subfactorial == 0)) :-
		natural::subfactorial(1, Subfactorial).

	test(natural_subfactorial_2_03, deterministic(Subfactorial == 9)) :-
		natural::subfactorial(4, Subfactorial).

	test(natural_subfactorial_2_04, fail) :-
		natural::subfactorial(-1, _).

	test(natural_bell_2_01, deterministic(Bell == 1)) :-
		natural::bell(0, Bell).

	test(natural_bell_2_02, deterministic(Bell == 5)) :-
		natural::bell(3, Bell).

	test(natural_bell_2_03, fail) :-
		natural::bell(-1, _).

	test(natural_stirling_first_3_01, deterministic(Stirling == 1)) :-
		natural::stirling_first(0, 0, Stirling).

	test(natural_stirling_first_3_02, deterministic(Stirling == 11)) :-
		natural::stirling_first(4, 2, Stirling).

	test(natural_stirling_first_3_03, deterministic(Stirling == 0)) :-
		natural::stirling_first(3, 0, Stirling).

	test(natural_stirling_first_3_04, fail) :-
		natural::stirling_first(3, 4, _).

	test(natural_stirling_second_3_01, deterministic(Stirling == 1)) :-
		natural::stirling_second(0, 0, Stirling).

	test(natural_stirling_second_3_02, deterministic(Stirling == 3)) :-
		natural::stirling_second(3, 2, Stirling).

	test(natural_stirling_second_3_03, deterministic(Stirling == 0)) :-
		natural::stirling_second(3, 0, Stirling).

	test(natural_stirling_second_3_04, deterministic(Stirling == 7)) :-
		natural::stirling_second(4, 2, Stirling).

	test(natural_stirling_second_3_05, fail) :-
		natural::stirling_second(3, 4, _).

	test(natural_partition_number_2_01, deterministic(PartitionNumber == 1)) :-
		natural::partition_number(0, PartitionNumber).

	test(natural_partition_number_2_02, deterministic(PartitionNumber == 7)) :-
		natural::partition_number(5, PartitionNumber).

	test(natural_partition_number_2_03, deterministic(PartitionNumber == 42)) :-
		natural::partition_number(10, PartitionNumber).

	test(natural_partition_number_2_04, fail) :-
		natural::partition_number(-1, _).

	test(natural_multinomial_2_01, deterministic(Multinomial == 1)) :-
		natural::multinomial([], Multinomial).

	test(natural_multinomial_2_02, deterministic(Multinomial == 12)) :-
		natural::multinomial([2,1,1], Multinomial).

	test(natural_multinomial_2_03, deterministic(Multinomial == 3)) :-
		natural::multinomial([0,2,1], Multinomial).

	test(natural_multinomial_2_04, fail) :-
		natural::multinomial([1,-1], _).

	test(float_between_4_01, true(Floats =~= [0.0, 0.0, 0.0, 0.0, 0.0])) :-
		findall(Float, float::between(0.0, 0.0, 5, Float), Floats).

	test(float_between_4_02, true(Floats =~= [0.0])) :-
		findall(Float, float::between(0.0, 1.0, 1, Float), Floats).

	test(float_between_4_03, true(Floats =~= [0.0, 1.0])) :-
		findall(Float, float::between(0.0, 1.0, 2, Float), Floats).

	test(float_between_4_04, true(Floats =~= [0.0, 0.25, 0.5, 0.75, 1.0])) :-
		findall(Float, float::between(0.0, 1.0, 5, Float), Floats).

	test(float_between_4_05, false) :-
		float::between(0.0, 1.0, 0, _).

	test(float_between_4_06, false) :-
		float::between(1.0, 0.0, 4, _).

	test(float_sequence_4_01, true(Sequence =~= [0.0, 0.0, 0.0, 0.0, 0.0])) :-
		float::sequence(0.0, 0.0, 5, Sequence).

	test(float_sequence_4_02, true(Sequence =~= [0.0])) :-
		float::sequence(0.0, 1.0, 1, Sequence).

	test(float_sequence_4_03, true(Sequence =~= [0.0, 1.0])) :-
		float::sequence(0.0, 1.0, 2, Sequence).

	test(float_sequence_4_04, true(Sequence =~= [0.0, 0.25, 0.5, 0.75, 1.0])) :-
		float::sequence(0.0, 1.0, 5, Sequence).

	test(float_sequence_4_05, false) :-
		float::sequence(0.0, 1.0, 0, _).

	test(float_sequence_4_06, false) :-
		float::sequence(1.0, 0.0, 4, _).

	test(float_sequence_5_01, true) :-
		float::sequence(0.0, 10.0, 3.0, Sequence, Length),
		assertion(Sequence =~= [0.0, 3.0, 6.0, 9.0]),
		assertion(Length == 4).

	test(float_sequence_5_02, true) :-
		float::sequence(0.0, 10.0, 5.0, Sequence, Length),
		assertion(Sequence =~= [0.0, 5.0, 10.0]),
		assertion(Length == 3).

	test(float_sequence_5_03, true) :-
		float::sequence(0.0, 1.0, 2.0, Sequence, Length),
		assertion(Sequence =~= [0.0]),
		assertion(Length == 1).

	test(float_sequence_5_04, false) :-
		float::sequence(1.0, 0.0, 0.5, _, _).

	test(list_sequential_occurrences_2_01, true(Counts == [a-2, b-1, a-4, c-3])) :-
		list::sequential_occurrences([a,a,b,a,a,a,a,c,c,c], Counts).

	test(list_sequential_occurrences_3_01, variant(Counts, [a(_)-2, b(_)-1, a(_)-4, c(_)-3])) :-
		list::sequential_occurrences([a(_), a(_), b(_), a(_), a(_), a(_), a(_), c(_), c(_), c(_)], (=), Counts).

	test(list_occurrences_2_01, true(Counts == [a(1)-2,b(2)-2,c(8)-1,c(9)-1,d(4)-1,e(5)-1])) :-
		list::occurrences([a(1),b(2),d(4),e(5),a(1),b(2),c(8),c(9)], Counts).

	test(list_occurrences_2_02, variant(Counts, [a(_)-1, a(_)-1, b(_)-1])) :-
		list::occurrences([a(_), b(_), a(_)], Counts).

	test(list_occurrences_3_01, variant(Counts, [a(_)-1, a(_)-1, b(_)-1])) :-
		list::occurrences([a(_), b(_), a(_)], (==), Counts).

	test(list_occurrences_3_02, variant(Counts, [a(_)-2, b(_)-1])) :-
		list::occurrences([a(_), b(_), a(_)], (=), Counts).

	test(list_sort_4_01, true(Sorted == [1,2,3])) :-
		list::sort(0, @<, [3,2,1], Sorted).

	test(list_sort_4_02, true(Sorted == [3,2,1])) :-
		list::sort(0, @>, [1,2,3], Sorted).

	test(list_sort_4_03, true(Sorted == [1,2,2,3,3])) :-
		list::sort(0, @=<, [3,2,1,2,3], Sorted).

	test(list_sort_4_04, true(Sorted == [3,2,2,1,1])) :-
		list::sort(0, @>=, [1,2,3,2,1], Sorted).

	test(list_sort_4_05, true(Sorted == [1-c,2-b,3-a])) :-
		list::sort(1, @<, [3-a,2-b,1-c], Sorted).

	test(list_sort_4_06, true(Sorted == [3-a,2-b,1-c])) :-
		list::sort(1, @>, [1-c,2-b,3-a], Sorted).

	test(list_sort_4_07, true(Sorted == [1-c,2-b,2-b,3-a,3-a])) :-
		list::sort(1, @=<, [3-a,2-b,1-c,2-b,3-a], Sorted).

	test(list_sort_4_08, true(Sorted == [3-a,2-b,2-b,1-c,1-c])) :-
		list::sort(1, @>=, [1-c,2-b,3-a,2-b,1-c], Sorted).

	test(list_sort_4_09, true(Sorted == [3-a,2-b,1-c])) :-
		list::sort(2, @<, [3-a,2-b,1-c], Sorted).

	test(list_sort_4_10, true(Sorted == [1-c,2-b,3-a])) :-
		list::sort(2, @>, [1-c,2-b,3-a], Sorted).

	test(list_sort_4_11, true(Sorted == [3-a,3-a,2-b,2-b,1-c])) :-
		list::sort(2, @=<, [3-a,2-b,1-c,2-b,3-a], Sorted).

	test(list_sort_4_12, true(Sorted == [1-c,1-c,2-b,2-b,3-a])) :-
		list::sort(2, @>=, [1-c,2-b,3-a,2-b,1-c], Sorted).

	test(numberlist_median_2_01, fail) :-
		numberlist::median([], _).

	test(numberlist_median_2_02, deterministic(Median =~= 41.0)) :-
		numberlist::median([35,36,46,68], Median).

	test(numberlist_median_2_03, deterministic(Median =~= 46.0)) :-
		numberlist::median([35,36,46,68,70], Median).

	test(numberlist_modes_2_01, fail) :-
		numberlist::modes([], _).

	test(numberlist_modes_2_02, deterministic(Modes == [1])) :-
		numberlist::modes([1,0,1,2,2,1], Modes).

	test(numberlist_modes_2_03, deterministic(Modes == [2,3])) :-
		numberlist::modes([1,2,1,2,2,3,3,4,3], Modes).

	test(numberlist_modes_2_04, deterministic(Modes == [1,2,3])) :-
		numberlist::modes([1,2,3], Modes).

	test(numberlist_euclidean_norm_2_01, true(Norm =~= 119.0)) :-
		numberlist::euclidean_norm([35,36,46,68,70], Norm).

	test(numberlist_euclidean_distance_3_01, true(Distance =~= 5.0)) :-
		numberlist::euclidean_distance([0,0], [3,4], Distance).

	test(numberlist_chebyshev_distance_3_01, true(Distance == 4)) :-
		numberlist::chebyshev_distance([0,0], [3,4], Distance).

	test(numberlist_manhattan_distance_3_01, true(Distance == 7)) :-
		numberlist::manhattan_distance([0,0], [3,4], Distance).

	test(numberlist_minkowski_distance_4_01, true(Distance =~= 4.497941445275415)) :-
		numberlist::minkowski_distance([0,0], [3,4], 3.0, Distance).

	test(numberlist_sum_2_01, true(Sum == 15)) :-
		numberlist::sum([1,2,3,4,5], Sum).

	test(numberlist_product_2_01, true(Product == 120)) :-
		numberlist::product([1,2,3,4,5], Product).

	test(numberlist_min_2_01, true(Min == 1)) :-
		numberlist::min([1,2,3,4,5], Min).

	test(numberlist_max_2_01, true(Max == 5)) :-
		numberlist::max([1,2,3,4,5], Max).

	test(numberlist_min_max_2_01, true(Min-Max == 1-5)) :-
		numberlist::min_max([1,2,3,4,5], Min, Max).

	test(numberlist_normalize_range_2_01, true(Normalized =~= [1.0,1.0,0.5,0.0])) :-
		numberlist::normalize_range([2,2,1,0], Normalized).

	test(numberlist_normalize_range_4_01, true(Normalized =~= [100.0,100.0,50.0,0.0])) :-
		numberlist::normalize_range([2,2,1,0], 0, 100, Normalized).

	test(numberlist_normalize_unit_2_01, true(Norm =~= 1.0)) :-
		numberlist::normalize_unit([2,2,1,0], Normalized),
		numberlist::euclidean_norm(Normalized, Norm).

	test(numberlist_normalize_scalar_2_01, true(Sum =~= 1.0)) :-
		numberlist::normalize_scalar([2,2,1,0], Normalized),
		numberlist::sum(Normalized, Sum).

	test(numberlist_rescale_3_01, true(Rescaled == [2,4,6,8])) :-
		numberlist::rescale([1,2,3,4], 2, Rescaled).

	test(numberlist_softmax_2_01, true(Softmax =~= [0.03205860328008499, 0.08714431874203257, 0.23688281808991013, 0.6439142598879722])) :-
		numberlist::softmax([1.0,2.0,3.0,4.0], Softmax).

	test(numberlist_softmax_2_02, true(Sum =~= 1.0)) :-
		numberlist::softmax([1.0,2.0,3.0,4.0], Softmax),
		numberlist::sum(Softmax, Sum).

	test(numberlist_softmax_2_03, true(Softmax =~= [0.03205860328008499, 0.08714431874203257, 0.23688281808991013, 0.6439142598879722])) :-
		numberlist::softmax([1001.0,1002.0,1003.0,1004.0], Softmax).

	test(numberlist_softmax_2_04, true(Sum =~= 1.0)) :-
		numberlist::softmax([1001.0,1002.0,1003.0,1004.0], Softmax),
		numberlist::sum(Softmax, Sum).

	test(numberlist_log_sum_exp_2_01, true(LogSum == negative_infinity)) :-
		numberlist::log_sum_exp([], LogSum).

	test(numberlist_log_sum_exp_2_02, true(LogSum == negative_infinity)) :-
		numberlist::log_sum_exp([negative_infinity, negative_infinity], LogSum).

	test(numberlist_log_sum_exp_2_03, true(LogSum =~= 2.0)) :-
		numberlist::log_sum_exp([2.0], LogSum).

	test(numberlist_log_sum_exp_2_04, true(LogSum =~= 1.3862943611198906)) :-
		numberlist::log_sum_exp([0.0, 0.0, 0.0, 0.0], LogSum).

	test(numberlist_log_sum_exp_2_05, true(LogSum =~= 1000.4076059644443)) :-
		numberlist::log_sum_exp([1000.0, 999.0, 998.0], LogSum).

	test(numberlist_log_sum_exp_2_06, true(LogSum =~= -999.5923940355557)) :-
		numberlist::log_sum_exp([-1000.0, -1001.0, -1002.0], LogSum).

	test(numberlist_log_sum_exp_2_07, true(LogSum =~= 0.6931471805599453)) :-
		numberlist::log_sum_exp([negative_infinity, 0.0, negative_infinity, 0.0], LogSum).

	test(numberlist_log_add_exp_3_01, true(LogSum =~= 3.0)) :-
		numberlist::log_add_exp(negative_infinity, 3.0, LogSum).

	test(numberlist_log_add_exp_3_02, true(LogSum =~= 3.0)) :-
		numberlist::log_add_exp(3.0, negative_infinity, LogSum).

	test(numberlist_log_add_exp_3_03, true(LogSum == negative_infinity)) :-
		numberlist::log_add_exp(negative_infinity, negative_infinity, LogSum).

	test(numberlist_log_add_exp_3_04, true(LogSum =~= 0.6931471805599453)) :-
		numberlist::log_add_exp(0.0, 0.0, LogSum).

	test(numberlist_log_add_exp_3_05, true(LogSum1 =~= LogSum2)) :-
		numberlist::log_add_exp(-2.0, 5.0, LogSum1),
		numberlist::log_add_exp(5.0, -2.0, LogSum2).

	test(numberlist_softmax_3_01, true(Softmax =~= [0.002144008783584634, 0.015842201178506925, 0.11705891323853292, 0.8649548767993755])) :-
		numberlist::softmax([1.0,2.0,3.0,4.0], 0.5, Softmax).

	test(numberlist_softmax_3_02, true(Sum =~= 1.0)) :-
		numberlist::softmax([1.0,2.0,3.0,4.0], 0.5, Softmax),
		numberlist::sum(Softmax, Sum).

	test(numberlist_softmax_3_03, true(Softmax =~= [0.002144008783584634, 0.015842201178506925, 0.11705891323853292, 0.8649548767993755])) :-
		numberlist::softmax([1001.0,1002.0,1003.0,1004.0], 0.5, Softmax).

	test(numberlist_softmax_3_04, true(Sum =~= 1.0)) :-
		numberlist::softmax([1001.0,1002.0,1003.0,1004.0], 0.5, Softmax),
		numberlist::sum(Softmax, Sum).

	test(numberlist_least_common_multiple_2_01, true(Multiple == 6)) :-
		numberlist::least_common_multiple([2,3], Multiple).

	test(numberlist_linear_regression_4_01, true([Slope, Intercept] =~= [1.0, 0.0])) :-
		numberlist::linear_regression([1,2,3,4,5], [1,2,3,4,5], Slope, Intercept).

	test(numberlist_linear_regression_4_02, true([Slope, Intercept] =~= [2.0, 1.0])) :-
		numberlist::linear_regression([1,2,3,4,5], [3,5,7,9,11], Slope, Intercept).

	test(numberlist_linear_regression_4_03, fail) :-
		numberlist::linear_regression([1], [2], _, _).

	test(pairs_keys_values_3_01, true(Keys-Values == [a,b,c]-[1,2,3])) :-
		pairs::keys_values([a-1,b-2,c-3], Keys, Values).

	test(pairs_keys_2_01, true(Keys == [a,b,c])) :-
		pairs::keys([a-1,b-2,c-3], Keys).

	test(pairs_key_2_01, true(Keys == [a,b,c])) :-
		findall(Key, pairs::key([a-1,b-2,c-3], Key), Keys).

	test(pairs_key_2_02, false) :-
		pairs::key([a-1,b-2,c-3], d).

	test(pairs_values_2_01, true(Values == [1,2,3])) :-
		pairs::values([a-1,b-2,c-3], Values).

	test(pairs_value_3_01, true(Value == 2)) :-
		pairs::value([a-1,b-2,c-3], b, Value).

	test(pairs_value_3_02, true(Value == 4)) :-
		pairs::value([a-1,b-2,c-[d-4,e-5]], [c,d], Value).

	test(pairs_value_3_03, false) :-
		pairs::value([a-1,b-2,c-3], [c,d], _).

	test(pairs_transpose_2_01, true(Pairs == [1-a,2-b,3-c])) :-
		pairs::transpose([a-1,b-2,c-3], Pairs).

	test(pairs_group_sorted_by_key_2_01, true(Pairs == [a-[1,11],b-[2,22],c-[3,33]])) :-
		pairs::group_sorted_by_key([b-2,a-1,c-3,b-22,c-33,a-11], Pairs).

	test(pairs_group_consecutive_by_key_2_01, true(Pairs == [b-[2],a-[1,11],b-[22],c-[3,33]])) :-
		pairs::group_consecutive_by_key([b-2,a-1,a-11,b-22,c-3,c-33], Pairs).

	test(pairs_map_3_01, true(Pairs == [a-97,b-98,c-99])) :-
		pairs::map([Code,Char]>>char_code(Char,Code), [97,98,99], Pairs).

:- end_object.
