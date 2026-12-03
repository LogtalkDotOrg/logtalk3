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
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-03,
		comment is 'Tests for the "sampling_protocols" library: diagnostics, shared sampler predicates, and test targets.'
	]).

	:- uses(lgtunit, [
		op(700, xfx, =~=), (=~=)/2
	]).

	:- uses(list, [
		append/3, length/2, memberchk/2
	]).

	:- uses(integer, [
		between/3
	]).

	cover(sampler_common).
	cover(chain_diagnostics).

	cleanup :-
		^^clean_file('test_output.pl').

	% chain_diagnostics::dimension_values/3

	test(chain_diagnostics_dimension_values_3_01, deterministic(Series == [1.0, 3.0, 5.0])) :-
		chain_diagnostics::dimension_values([[1.0, 2.0], [3.0, 4.0], [5.0, 6.0]], 1, Series).

	test(chain_diagnostics_dimension_values_3_02, deterministic(Series == [2.0, 4.0, 6.0])) :-
		chain_diagnostics::dimension_values([[1.0, 2.0], [3.0, 4.0], [5.0, 6.0]], 2, Series).

	test(chain_diagnostics_dimension_values_3_03, false) :-
		chain_diagnostics::dimension_values([[1.0, 2.0], [3.0, 4.0]], 3, _).

	test(chain_diagnostics_dimension_values_3_04, false) :-
		chain_diagnostics::dimension_values([], 1, _).

	% chain_diagnostics::effective_sample_size/2

	test(chain_diagnostics_effective_sample_size_2_01, deterministic(ESS =~= 3.0)) :-
		chain_diagnostics::effective_sample_size([1.0, 2.0, 3.0], ESS).

	test(chain_diagnostics_effective_sample_size_2_02, deterministic(ESS =~= 1.0)) :-
		chain_diagnostics::effective_sample_size([2.5, 2.5, 2.5, 2.5, 2.5, 2.5], ESS).

	test(chain_diagnostics_effective_sample_size_2_03, deterministic(ESS =~= 200.0)) :-
		alternating_series(50, Series),
		chain_diagnostics::effective_sample_size(Series, ESS).

	test(chain_diagnostics_effective_sample_size_2_04, true(ESS < 10.0)) :-
		numbers(1, 100, Series),
		chain_diagnostics::effective_sample_size(Series, ESS).

	test(chain_diagnostics_effective_sample_size_2_05, true((ESS > 500.0, ESS < 1500.0))) :-
		lcg_series(1000, 12345, Series),
		chain_diagnostics::effective_sample_size(Series, ESS).

	% chain_diagnostics::mcse/2

	test(chain_diagnostics_mcse_2_01, false) :-
		chain_diagnostics::mcse([1.0], _).

	test(chain_diagnostics_mcse_2_02, deterministic(MCSE =~= 0.0)) :-
		chain_diagnostics::mcse([2.5, 2.5, 2.5, 2.5, 2.5], MCSE).

	test(chain_diagnostics_mcse_2_03, true((MCSE > 0.0, MCSE < 0.1))) :-
		lcg_series(1000, 54321, Series),
		chain_diagnostics::mcse(Series, MCSE).

	% chain_diagnostics::split_r_hat/2

	test(chain_diagnostics_split_r_hat_2_01, true(abs(RHat - 1.0) < 0.05)) :-
		lcg_series(1000, 1, Series1),
		lcg_series(1000, 2, Series2),
		chain_diagnostics::split_r_hat([Series1, Series2], RHat).

	test(chain_diagnostics_split_r_hat_2_02, true(RHat > 1.5)) :-
		lcg_series(200, 1, Series1),
		lcg_series(200, 2, Series2),
		shift(Series2, 5.0, Shifted),
		chain_diagnostics::split_r_hat([Series1, Shifted], RHat).

	test(chain_diagnostics_split_r_hat_2_03, deterministic(RHat =~= 1.0)) :-
		chain_diagnostics::split_r_hat([[2.0, 2.0, 2.0, 2.0], [2.0, 2.0, 2.0, 2.0]], RHat).

	test(chain_diagnostics_split_r_hat_2_04, deterministic(RHat == positive_infinity)) :-
		chain_diagnostics::split_r_hat([[2.0, 2.0, 2.0, 2.0], [3.0, 3.0, 3.0, 3.0]], RHat).

	test(chain_diagnostics_split_r_hat_2_05, false) :-
		chain_diagnostics::split_r_hat([[1.0, 2.0, 3.0]], _).

	test(chain_diagnostics_split_r_hat_2_06, true(RHat > 1.5)) :-
		numbers(1, 100, Series),
		chain_diagnostics::split_r_hat([Series], RHat).

	test(chain_diagnostics_split_r_hat_2_07, true(abs(RHat - 1.0) < 0.1)) :-
		lcg_series(1001, 7, Series),
		chain_diagnostics::split_r_hat([Series], RHat).

	test(chain_diagnostics_split_r_hat_2_08, true(abs(RHat - 1.5750553239133631) < 1.0e-9)) :-
		reference_chain(1, Chain1),
		reference_chain(2, Chain2),
		reference_chain(3, Chain3),
		chain_diagnostics::split_r_hat([Chain1, Chain2, Chain3], RHat).

	% chain_diagnostics::split_r_hats/2

	test(chain_diagnostics_split_r_hats_2_01, true((RHat1 < 2.0, RHat2 > 5.0))) :-
		Chain1 = [[1.0, 5.0], [1.1, 5.1], [0.9, 4.9], [1.0, 5.0], [1.0, 5.0], [1.1, 5.1], [0.9, 4.9], [1.0, 5.0]],
		Chain2 = [[1.0, 9.0], [1.1, 9.1], [0.9, 8.9], [1.0, 9.0], [1.0, 9.0], [1.1, 9.1], [0.9, 8.9], [1.0, 9.0]],
		chain_diagnostics::split_r_hats([Chain1, Chain2], [RHat1, RHat2]).

	test(chain_diagnostics_split_r_hats_2_02, false) :-
		chain_diagnostics::split_r_hats([[[1.0], [2.0]]], _).

	% chain_diagnostics::effective_sample_size_chains/2

	% the reference values for the diagnostics tests were computed with a
	% numpy/scipy implementation of the algorithms in Vehtari et al. (2021)
	% as implemented in Stan and ArviZ

	test(chain_diagnostics_effective_sample_size_chains_2_01, true(abs(ESS - 2.315194210583994) < 1.0e-9)) :-
		reference_chain(1, Chain1),
		reference_chain(2, Chain2),
		reference_chain(3, Chain3),
		chain_diagnostics::effective_sample_size_chains([Chain1, Chain2, Chain3], ESS).

	test(chain_diagnostics_effective_sample_size_chains_2_02, true(abs(ESS - 8.275790953509516) < 1.0e-9)) :-
		reference_chain(5, Chain1),
		reference_chain(6, Chain2),
		chain_diagnostics::effective_sample_size_chains([Chain1, Chain2], ESS).

	test(chain_diagnostics_effective_sample_size_chains_2_03, true(abs(ESS - 4.249692856724975) < 1.0e-9)) :-
		reference_chain(5, Chain),
		chain_diagnostics::effective_sample_size_chains([Chain], ESS).

	test(chain_diagnostics_effective_sample_size_chains_2_04, true(abs(ESS - 26.020599913279618) < 1.0e-9)) :-
		reference_chain(1, Chain1),
		reference_chain(4, Chain2),
		chain_diagnostics::effective_sample_size_chains([Chain1, Chain2], ESS).

	test(chain_diagnostics_effective_sample_size_chains_2_05, true(abs(ESS - 26.020599913279618) < 1.0e-9)) :-
		reference_chain(1, Chain1),
		reference_chain(3, Chain2),
		chain_diagnostics::effective_sample_size_chains([Chain1, Chain2], ESS).

	test(chain_diagnostics_effective_sample_size_chains_2_06, true((ESS > 500.0, ESS < 1500.0))) :-
		lcg_series(500, 12345, Series1),
		lcg_series(500, 54321, Series2),
		chain_diagnostics::effective_sample_size_chains([Series1, Series2], ESS).

	% the theoretical effective sample size of an AR(1) process with
	% coefficient 0.9 is N*(1-0.9)/(1+0.9), i.e. about 52.6 for 1000 draws
	test(chain_diagnostics_effective_sample_size_chains_2_07, true((ESS > 20.0, ESS < 150.0))) :-
		lcg_series(500, 12345, Noise1),
		lcg_series(500, 54321, Noise2),
		ar1_series(Noise1, 0.9, 0.0, Series1),
		ar1_series(Noise2, 0.9, 0.0, Series2),
		chain_diagnostics::effective_sample_size_chains([Series1, Series2], ESS).

	test(chain_diagnostics_effective_sample_size_chains_2_08, true(ESS < 20.0)) :-
		lcg_series(200, 12345, Series1),
		lcg_series(200, 54321, Series2),
		shift(Series2, 5.0, Shifted),
		chain_diagnostics::effective_sample_size_chains([Series1, Shifted], ESS).

	test(chain_diagnostics_effective_sample_size_chains_2_09, true(abs(ESS - Single) / Single < 0.05)) :-
		lcg_series(1000, 12345, Series),
		chain_diagnostics::effective_sample_size_chains([Series], ESS),
		chain_diagnostics::effective_sample_size(Series, Single).

	test(chain_diagnostics_effective_sample_size_chains_2_10, deterministic(ESS =~= 1.0)) :-
		chain_diagnostics::effective_sample_size_chains([[2.5, 2.5, 2.5, 2.5, 2.5], [2.5, 2.5, 2.5, 2.5, 2.5]], ESS).

	test(chain_diagnostics_effective_sample_size_chains_2_11, true(abs(ESS - 8.275790953509516) < 1.0e-9)) :-
		reference_chain(5, Chain1),
		reference_chain(6, Chain2),
		append(Chain2, [9.0, 9.0], LongerChain2),
		chain_diagnostics::effective_sample_size_chains([Chain1, LongerChain2], ESS).

	test(chain_diagnostics_effective_sample_size_chains_2_12, false) :-
		chain_diagnostics::effective_sample_size_chains([], _).

	test(chain_diagnostics_effective_sample_size_chains_2_13, false) :-
		chain_diagnostics::effective_sample_size_chains([[1.0, 2.0, 3.0], [1.0, 2.0, 3.0]], _).

	% chain_diagnostics::r_hat/2

	test(chain_diagnostics_r_hat_2_01, true(abs(RHat - 1.7813276077349909) < 1.0e-9)) :-
		reference_chain(1, Chain1),
		reference_chain(2, Chain2),
		reference_chain(3, Chain3),
		chain_diagnostics::r_hat([Chain1, Chain2, Chain3], RHat).

	test(chain_diagnostics_r_hat_2_02, true(abs(RHat - 0.9993917274376356) < 1.0e-9)) :-
		reference_chain(1, Chain1),
		reference_chain(3, Chain2),
		chain_diagnostics::r_hat([Chain1, Chain2], RHat).

	test(chain_diagnostics_r_hat_2_03, true(abs(RHat - 0.9993917274376356) < 1.0e-9)) :-
		reference_chain(1, Chain1),
		reference_chain(4, Chain2),
		chain_diagnostics::r_hat([Chain1, Chain2], RHat).

	test(chain_diagnostics_r_hat_2_04, true(abs(RHat - 1.0) < 0.05)) :-
		lcg_series(1000, 1, Series1),
		lcg_series(1000, 2, Series2),
		chain_diagnostics::r_hat([Series1, Series2], RHat).

	test(chain_diagnostics_r_hat_2_05, true(RHat > 1.5)) :-
		lcg_series(200, 1, Series1),
		lcg_series(200, 2, Series2),
		shift(Series2, 5.0, Shifted),
		chain_diagnostics::r_hat([Series1, Shifted], RHat).

	test(chain_diagnostics_r_hat_2_06, deterministic(RHat =~= 1.0)) :-
		chain_diagnostics::r_hat([[2.0, 2.0, 2.0], [2.0, 2.0, 2.0]], RHat).

	test(chain_diagnostics_r_hat_2_07, deterministic(RHat == positive_infinity)) :-
		chain_diagnostics::r_hat([[2.0, 2.0, 2.0], [3.0, 3.0, 3.0]], RHat).

	% a single chain with a trend is not detected without splitting
	test(chain_diagnostics_r_hat_2_08, false) :-
		numbers(1, 100, Series),
		chain_diagnostics::r_hat([Series], _).

	test(chain_diagnostics_r_hat_2_09, false) :-
		chain_diagnostics::r_hat([[1.0], [2.0]], _).

	test(chain_diagnostics_r_hat_2_10, false) :-
		chain_diagnostics::r_hat([], _).

	% chain_diagnostics::r_hats/2

	test(chain_diagnostics_r_hats_2_01, true((RHat1 < 2.0, RHat2 > 5.0))) :-
		Chain1 = [[1.0, 5.0], [1.1, 5.1], [0.9, 4.9], [1.0, 5.0], [1.0, 5.0], [1.1, 5.1], [0.9, 4.9], [1.0, 5.0]],
		Chain2 = [[1.0, 9.0], [1.1, 9.1], [0.9, 8.9], [1.0, 9.0], [1.0, 9.0], [1.1, 9.1], [0.9, 8.9], [1.0, 9.0]],
		chain_diagnostics::r_hats([Chain1, Chain2], [RHat1, RHat2]).

	test(chain_diagnostics_r_hats_2_02, false) :-
		chain_diagnostics::r_hats([[[1.0], [2.0]]], _).

	% chain_diagnostics::rank_normalized_split_r_hat/2

	test(chain_diagnostics_rank_normalized_split_r_hat_2_01, true(abs(RHat - 1.4911763243593117) < 1.0e-6)) :-
		reference_chain(1, Chain1),
		reference_chain(2, Chain2),
		reference_chain(3, Chain3),
		chain_diagnostics::rank_normalized_split_r_hat([Chain1, Chain2, Chain3], RHat).

	test(chain_diagnostics_rank_normalized_split_r_hat_2_02, true(abs(RHat - 0.9773081591628788) < 1.0e-6)) :-
		reference_chain(1, Chain1),
		reference_chain(3, Chain2),
		chain_diagnostics::rank_normalized_split_r_hat([Chain1, Chain2], RHat).

	test(chain_diagnostics_rank_normalized_split_r_hat_2_03, true(abs(RHat - 0.9773081591628788) < 1.0e-6)) :-
		reference_chain(1, Chain1),
		reference_chain(4, Chain2),
		chain_diagnostics::rank_normalized_split_r_hat([Chain1, Chain2], RHat).

	% the location difference dominates and ranks are invariant to monotone transformations
	test(chain_diagnostics_rank_normalized_split_r_hat_2_04, true(abs(RHat - 1.4911763243593117) < 1.0e-6)) :-
		reference_chain(1, Chain1),
		reference_chain(2, Chain2),
		reference_chain(3, Chain3),
		exponentials(Chain1, Exp1),
		exponentials(Chain2, Exp2),
		exponentials(Chain3, Exp3),
		chain_diagnostics::rank_normalized_split_r_hat([Exp1, Exp2, Exp3], RHat).

	% chains with the same location but different scales are only detected by the folded draws
	test(chain_diagnostics_rank_normalized_split_r_hat_2_05, true((Split < 1.05, abs(RHat - 1.997371333747092) < 1.0e-6))) :-
		Chain1 = [0.1, -0.1, 0.2, -0.2, 0.15, -0.15, 0.05, -0.05],
		Chain2 = [2.0, -2.0, 3.0, -3.0, 2.5, -2.5, 1.0, -1.0],
		chain_diagnostics::split_r_hat([Chain1, Chain2], Split),
		chain_diagnostics::rank_normalized_split_r_hat([Chain1, Chain2], RHat).

	% tied draws
	test(chain_diagnostics_rank_normalized_split_r_hat_2_06, true(abs(RHat - 0.9457310970696091) < 1.0e-6)) :-
		chain_diagnostics::rank_normalized_split_r_hat([[1.0, 1.0, 2.0, 2.0, 3.0, 3.0, 1.0, 2.0], [1.0, 2.0, 2.0, 3.0, 3.0, 1.0, 1.0, 2.0]], RHat).

	test(chain_diagnostics_rank_normalized_split_r_hat_2_07, true(abs(RHat - 1.0) < 0.05)) :-
		lcg_series(1000, 1, Series1),
		lcg_series(1000, 2, Series2),
		chain_diagnostics::rank_normalized_split_r_hat([Series1, Series2], RHat).

	test(chain_diagnostics_rank_normalized_split_r_hat_2_08, true(RHat > 1.5)) :-
		lcg_series(200, 1, Series1),
		lcg_series(200, 2, Series2),
		shift(Series2, 5.0, Shifted),
		chain_diagnostics::rank_normalized_split_r_hat([Series1, Shifted], RHat).

	test(chain_diagnostics_rank_normalized_split_r_hat_2_09, deterministic(RHat =~= 1.0)) :-
		chain_diagnostics::rank_normalized_split_r_hat([[2.0, 2.0, 2.0, 2.0], [2.0, 2.0, 2.0, 2.0]], RHat).

	test(chain_diagnostics_rank_normalized_split_r_hat_2_10, deterministic(RHat == positive_infinity)) :-
		chain_diagnostics::rank_normalized_split_r_hat([[2.0, 2.0, 2.0, 2.0], [3.0, 3.0, 3.0, 3.0]], RHat).

	% folded draws are constant within each chain with different values
	test(chain_diagnostics_rank_normalized_split_r_hat_2_11, deterministic(RHat == positive_infinity)) :-
		chain_diagnostics::rank_normalized_split_r_hat([[-1.0, 1.0, -1.0, 1.0], [-2.0, 2.0, -2.0, 2.0]], RHat).

	test(chain_diagnostics_rank_normalized_split_r_hat_2_12, true(RHat > 1.5)) :-
		numbers(1, 100, Series),
		chain_diagnostics::rank_normalized_split_r_hat([Series], RHat).

	test(chain_diagnostics_rank_normalized_split_r_hat_2_13, false) :-
		chain_diagnostics::rank_normalized_split_r_hat([[1.0, 2.0, 3.0]], _).

	test(chain_diagnostics_rank_normalized_split_r_hat_2_14, false) :-
		chain_diagnostics::rank_normalized_split_r_hat([], _).

	% chain_diagnostics::rank_normalized_split_r_hats/2

	test(chain_diagnostics_rank_normalized_split_r_hats_2_01, true((RHat1 < 1.5, RHat2 > 1.5))) :-
		Chain1 = [[1.0, 5.0], [1.1, 5.1], [0.9, 4.9], [1.0, 5.0], [1.0, 5.0], [1.1, 5.1], [0.9, 4.9], [1.0, 5.0]],
		Chain2 = [[1.0, 9.0], [1.1, 9.1], [0.9, 8.9], [1.0, 9.0], [1.0, 9.0], [1.1, 9.1], [0.9, 8.9], [1.0, 9.0]],
		chain_diagnostics::rank_normalized_split_r_hats([Chain1, Chain2], [RHat1, RHat2]).

	test(chain_diagnostics_rank_normalized_split_r_hats_2_02, false) :-
		chain_diagnostics::rank_normalized_split_r_hats([[[1.0], [2.0]]], _).

	% chain_diagnostics::summary/2

	test(chain_diagnostics_summary_2_01, deterministic((Mean1 =~= 3.0, StandardDeviation1 =~= 1.5811388300841898, Mean2 =~= 3.8, StandardDeviation2 =~= 3.2710854467592254))) :-
		chain_diagnostics::summary([[1.0, 2.0], [2.0, 1.0], [3.0, 5.0], [4.0, 2.0], [5.0, 9.0]], [summary(1, Mean1, StandardDeviation1, _, _), summary(2, Mean2, StandardDeviation2, _, _)]).

	test(chain_diagnostics_summary_2_02, deterministic((Mean =~= 1.0, StandardDeviation =~= 0.0, ESS =~= 1.0, MCSE =~= 0.0))) :-
		chain_diagnostics::summary([[1.0]], [summary(1, Mean, StandardDeviation, ESS, MCSE)]).

	% sampler_common: sampling with a deterministic kernel

	test(sampler_common_sample_3_01, deterministic(Samples == [[4.0], [6.0], [8.0]])) :-
		counting_sampler::sample([0.0], Chain, [samples(3), burn_in(2), thinning(2)]),
		counting_sampler::samples(Chain, Samples).

	test(sampler_common_sample_3_02, deterministic(Samples == [[11.0, 7.0], [12.0, 7.0]])) :-
		counting_sampler::sample([10.0, 7.0], Chain, [samples(2), burn_in(0), step(1.0)]),
		counting_sampler::samples(Chain, Samples).

	test(sampler_common_sample_3_03, deterministic(Samples == [[2.0], [4.0], [6.0]])) :-
		counting_sampler::sample([0.0], Chain, [samples(3), burn_in(0), step(2.0)]),
		counting_sampler::samples(Chain, Samples).

	test(sampler_common_sample_2_01, deterministic((length(Samples, 1000), last(Samples, [Last]), Last =~= 1500.0))) :-
		counting_sampler::sample([0.0], Chain),
		counting_sampler::samples(Chain, Samples).

	test(sampler_common_sample_3_04, error(domain_error(non_empty_list, []))) :-
		counting_sampler::sample([], _, []).

	test(sampler_common_sample_3_05, error(instantiation_error)) :-
		counting_sampler::sample(_, _, []).

	test(sampler_common_sample_3_06, error(type_error(number, a))) :-
		counting_sampler::sample([a], _, []).

	test(sampler_common_sample_3_07, error(domain_error(option, samples(0)))) :-
		counting_sampler::sample([0.0], _, [samples(0)]).

	test(sampler_common_sample_3_08, error(domain_error(option, thinning(0)))) :-
		counting_sampler::sample([0.0], _, [thinning(0)]).

	test(sampler_common_sample_3_09, error(domain_error(option, burn_in(-1)))) :-
		counting_sampler::sample([0.0], _, [burn_in(-1)]).

	test(sampler_common_sample_3_10, error(domain_error(option, step(a)))) :-
		counting_sampler::sample([0.0], _, [step(a)]).

	test(sampler_common_sample_3_11, error(domain_error(option, foo(bar)))) :-
		counting_sampler::sample([0.0], _, [foo(bar)]).

	% sampler_common: seeding and multiple chains

	test(sampler_common_sample_3_12, deterministic(Samples1 == Samples2)) :-
		noise_sampler::sample([0.0], Chain1, [samples(20), burn_in(5), seed(42)]),
		noise_sampler::sample([0.0], Chain2, [samples(20), burn_in(5), seed(42)]),
		noise_sampler::samples(Chain1, Samples1),
		noise_sampler::samples(Chain2, Samples2).

	test(sampler_common_sample_3_13, deterministic(Samples1 \== Samples2)) :-
		noise_sampler::sample([0.0], Chain1, [samples(20), burn_in(5), seed(42)]),
		noise_sampler::sample([0.0], Chain2, [samples(20), burn_in(5), seed(43)]),
		noise_sampler::samples(Chain1, Samples1),
		noise_sampler::samples(Chain2, Samples2).

	test(sampler_common_sample_chains_3_01, deterministic((length(Chains, 3), Samples1 \== Samples2))) :-
		noise_sampler::sample_chains([[0.0], [0.0], [5.0]], Chains, [samples(10), burn_in(2), seed(7)]),
		Chains = [Chain1, Chain2, _],
		noise_sampler::samples(Chain1, Samples1),
		noise_sampler::samples(Chain2, Samples2).

	test(sampler_common_sample_chains_3_02, deterministic(Samples1 == Samples2)) :-
		noise_sampler::sample_chains([[0.0], [0.0]], [Chain1, _], [samples(10), burn_in(2), seed(7)]),
		noise_sampler::sample_chains([[0.0]], [Chain2], [samples(10), burn_in(2), seed(7)]),
		noise_sampler::samples(Chain1, Samples1),
		noise_sampler::samples(Chain2, Samples2).

	test(sampler_common_sample_chains_3_03, error(domain_error(non_empty_list, []))) :-
		noise_sampler::sample_chains([[0.0], []], _, []).

	test(sampler_common_sample_chains_3_04, deterministic(Chains == [])) :-
		noise_sampler::sample_chains([], Chains, []).

	% sampler_common: streaming chains

	test(sampler_common_next_sample_3_01, deterministic((Sample1 == [4.0], Sample2 == [6.0], Sample3 == [8.0]))) :-
		counting_sampler::start([0.0], Stream0, [burn_in(2), thinning(2)]),
		counting_sampler::next_sample(Stream0, Stream1, Sample1),
		counting_sampler::next_sample(Stream1, Stream2, Sample2),
		counting_sampler::next_sample(Stream2, _, Sample3).

	test(sampler_common_stream_diagnostics_2_01, deterministic((Rate =~= 0.5, memberchk(final_state([8.0]), Diagnostics), memberchk(iterations(8), Diagnostics), memberchk(sampling_iterations(6), Diagnostics)))) :-
		counting_sampler::start([0.0], Stream0, [burn_in(2), thinning(2)]),
		counting_sampler::next_sample(Stream0, Stream1, _),
		counting_sampler::next_sample(Stream1, Stream2, _),
		counting_sampler::next_sample(Stream2, Stream3, _),
		counting_sampler::stream_diagnostics(Stream3, Diagnostics),
		memberchk(acceptance_rate(Rate), Diagnostics).

	test(sampler_common_start_3_01, error(domain_error(non_empty_list, []))) :-
		counting_sampler::start([], _, []).

	% sampler_common: chain accessors

	test(sampler_common_diagnostics_2_01, deterministic((memberchk(sampler(counting_sampler), Diagnostics), memberchk(dimension(1), Diagnostics), memberchk(samples(3), Diagnostics), memberchk(burn_in(2), Diagnostics), memberchk(thinning(2), Diagnostics), memberchk(final_state([8.0]), Diagnostics)))) :-
		counting_sampler::sample([0.0], Chain, [samples(3), burn_in(2), thinning(2)]),
		counting_sampler::diagnostics(Chain, Diagnostics).

	test(sampler_common_diagnostic_2_01, true(Dimension == 1)) :-
		counting_sampler::sample([0.0], Chain, [samples(3), burn_in(2), thinning(2)]),
		counting_sampler::diagnostic(Chain, dimension(Dimension)).

	test(sampler_common_acceptance_rate_2_01, deterministic(Rate =~= 0.5)) :-
		counting_sampler::sample([0.0], Chain, [samples(3), burn_in(2), thinning(2)]),
		counting_sampler::acceptance_rate(Chain, Rate).

	test(sampler_common_acceptance_rate_2_02, deterministic(Rate =~= 1.0)) :-
		noise_sampler::sample([0.0], Chain, [samples(10), burn_in(3)]),
		noise_sampler::acceptance_rate(Chain, Rate).

	test(sampler_common_chain_options_2_01, deterministic((memberchk(samples(3), Options), memberchk(burn_in(2), Options), memberchk(thinning(2), Options), memberchk(step(1.0), Options)))) :-
		counting_sampler::sample([0.0], Chain, [samples(3), burn_in(2), thinning(2)]),
		counting_sampler::chain_options(Chain, Options).

	test(sampler_common_check_chain_1_01, deterministic) :-
		counting_sampler::sample([0.0], Chain, [samples(3), burn_in(2)]),
		counting_sampler::check_chain(Chain).

	test(sampler_common_check_chain_1_02, error(instantiation_error)) :-
		counting_sampler::check_chain(_).

	test(sampler_common_check_chain_1_03, error(domain_error(chain, foo))) :-
		counting_sampler::check_chain(foo).

	test(sampler_common_check_chain_1_04, error(domain_error(chain, chain([[1.0], [1.0, 2.0]], [], [])))) :-
		counting_sampler::check_chain(chain([[1.0], [1.0, 2.0]], [], [])).

	test(sampler_common_valid_chain_1_01, true) :-
		counting_sampler::sample([0.0], Chain, [samples(3), burn_in(2)]),
		counting_sampler::valid_chain(Chain).

	test(sampler_common_valid_chain_1_02, false) :-
		counting_sampler::valid_chain(foo).

	test(sampler_common_valid_chain_1_03, false) :-
		counting_sampler::valid_chain(_).

	test(sampler_common_valid_chain_1_05, false) :-
		counting_sampler::valid_chain(chain([[1.0]], [samples(0)], [sampler(foo), dimension(1), acceptance_rate(0.5)])).

	test(sampler_common_summary_2_01, deterministic((Summary = [summary(1, Mean, _, ESS, _)], Mean =~= 3.0, ESS > 0.0))) :-
		counting_sampler::sample([0.0], Chain, [samples(5), burn_in(0)]),
		counting_sampler::summary(Chain, Summary).

	% sampler_common: export and print

	test(sampler_common_export_to_clauses_3_01, deterministic((Clause = chain_data(Samples, Options, Diagnostics), memberchk(samples(2), Options), memberchk(dimension(1), Diagnostics), Samples == [[1.0], [2.0]]))) :-
		counting_sampler::sample([0.0], Chain, [samples(2), burn_in(0)]),
		counting_sampler::export_to_clauses(Chain, chain_data, [Clause]).

	test(sampler_common_export_to_file_3_01, deterministic(os::file_exists(File))) :-
		^^file_path('test_output.pl', File),
		counting_sampler::sample([0.0], Chain, [samples(2), burn_in(0)]),
		counting_sampler::export_to_file(Chain, chain_data, File).

	test(sampler_common_export_to_file_3_02, deterministic(Samples == [[1.0], [2.0]])) :-
		^^file_path('test_output.pl', File),
		counting_sampler::sample([0.0], Chain, [samples(2), burn_in(0)]),
		counting_sampler::export_to_file(Chain, chain_data, File),
		open(File, read, Stream),
		read(Stream, Term),
		close(Stream),
		Term = chain_data(Samples, _, _).

	test(sampler_common_print_chain_1_01, deterministic) :-
		^^suppress_text_output,
		counting_sampler::sample([0.0], Chain, [samples(5), burn_in(0)]),
		counting_sampler::print_chain(Chain).

	test(sampler_common_print_chain_1_02, error(domain_error(chain, foo))) :-
		counting_sampler::print_chain(foo).

	% sampler_common: target log-density, initial state, and step size helpers

	test(sampler_common_target_log_density_3_01, deterministic(LogDensity =~= -2.5)) :-
		helper_sampler::density(standard_normal_target, [1.0, 2.0], LogDensity).

	test(sampler_common_target_log_density_3_02, deterministic(LogDensity =~= -1.0)) :-
		helper_sampler::density(truncated_exponential_target, [1], LogDensity).

	test(sampler_common_target_log_density_3_03, false) :-
		helper_sampler::density(truncated_exponential_target, [-0.5], _).

	test(sampler_common_target_log_density_3_04, false) :-
		helper_sampler::density(truncated_exponential_target, [3.5], _).

	test(sampler_common_check_initial_state_3_01, deterministic(LogDensity =~= -2.5)) :-
		helper_sampler::initial(standard_normal_target, [1.0, 2.0], LogDensity).

	test(sampler_common_check_initial_state_3_02, error(domain_error(target_support, [-0.5]))) :-
		helper_sampler::initial(truncated_exponential_target, [-0.5], _).

	test(sampler_common_check_initial_state_3_03, error(domain_error(target_support, [3.5]))) :-
		helper_sampler::initial(truncated_exponential_target, [3.5], _).

	test(sampler_common_step_scales_3_01, deterministic(Scales == [2.0, 2.0, 2.0])) :-
		helper_sampler::scales(2, 3, Scales).

	test(sampler_common_step_scales_3_02, deterministic(Scales == [1.0, 2.5])) :-
		helper_sampler::scales([1, 2.5], 2, Scales).

	test(sampler_common_step_scales_3_03, error(domain_error(step_size_dimension, 3))) :-
		helper_sampler::scales([1.0, 2.0], 3, _).

	test(sampler_common_valid_step_size_1_01, true) :-
		helper_sampler::valid_size(0.5).

	test(sampler_common_valid_step_size_1_02, true) :-
		helper_sampler::valid_size([1, 2.0]).

	test(sampler_common_valid_step_size_1_03, false) :-
		helper_sampler::valid_size(0).

	test(sampler_common_valid_step_size_1_04, false) :-
		helper_sampler::valid_size([]).

	test(sampler_common_valid_step_size_1_05, false) :-
		helper_sampler::valid_size([1.0, -1.0]).

	test(sampler_common_valid_step_size_1_06, false) :-
		helper_sampler::valid_size(foo).

	test(sampler_common_valid_step_size_1_07, false) :-
		helper_sampler::valid_size([1.0, a]).

	% sampler_common::metropolis_accept/2

	test(sampler_common_metropolis_accept_2_01, true) :-
		helper_sampler::accept(random(xoshiro128pp), 0.0).

	test(sampler_common_metropolis_accept_2_02, true) :-
		helper_sampler::accept(random(xoshiro128pp), 12.5).

	test(sampler_common_metropolis_accept_2_03, false) :-
		helper_sampler::accept(random(xoshiro128pp), -700.0).

	test(sampler_common_metropolis_accept_2_04, false) :-
		helper_sampler::accept(random(xoshiro128pp), -1000.0).

	test(sampler_common_metropolis_accept_2_05, true(abs(Frequency - 0.3) < 0.05)) :-
		random(xoshiro128pp)::randomize(42),
		LogAlpha is log(0.3),
		findall(x, (between(1, 1000, _), helper_sampler::accept(random(xoshiro128pp), LogAlpha)), Accepted),
		length(Accepted, Count),
		Frequency is Count / 1000.

	% sampler_common::finite_number/1

	test(sampler_common_finite_number_1_01, true) :-
		helper_sampler::finite(0).

	test(sampler_common_finite_number_1_02, true) :-
		helper_sampler::finite(-2.5).

	test(sampler_common_finite_number_1_03, true) :-
		helper_sampler::finite(1.0e300).

	test(sampler_common_finite_number_1_04, true) :-
		helper_sampler::finite(-123456789).

	test(sampler_common_finite_number_1_05, false) :-
		helper_sampler::finite(foo).

	test(sampler_common_finite_number_1_06, false) :-
		helper_sampler::finite(_).

	% sampler_common::acceptance_probability/2

	test(sampler_common_acceptance_probability_2_01, deterministic(Probability =~= 1.0)) :-
		helper_sampler::probability(3.0, Probability).

	test(sampler_common_acceptance_probability_2_02, deterministic(Probability =~= 1.0)) :-
		helper_sampler::probability(0.0, Probability).

	test(sampler_common_acceptance_probability_2_03, deterministic(Probability =~= 0.25)) :-
		LogAlpha is log(0.25),
		helper_sampler::probability(LogAlpha, Probability).

	test(sampler_common_acceptance_probability_2_04, deterministic(Probability =~= Clamped)) :-
		Clamped is exp(-700.0),
		helper_sampler::probability(-5000.0, Probability).

	% test targets

	test(standard_normal_target_01, deterministic((LogDensity =~= -2.5, Gradient =~= [-1.0, -2.0]))) :-
		standard_normal_target::log_density([1.0, 2.0], LogDensity),
		standard_normal_target::log_density_gradient([1.0, 2.0], Gradient).

	test(scaled_normal_target_01, deterministic(StandardDeviations == [0.1, 1.0, 10.0])) :-
		scaled_normal_target::standard_deviations(StandardDeviations).

	test(scaled_normal_target_02, deterministic((LogDensity =~= -2.625, Gradient =~= [-10.0, -2.0, -0.05]))) :-
		scaled_normal_target::log_density([0.1, 2.0, 5.0], LogDensity),
		scaled_normal_target::log_density_gradient([0.1, 2.0, 5.0], Gradient).

	test(scaled_normal_target_03, deterministic(LogDensity =~= 0.0)) :-
		scaled_normal_target::log_density([0.0, 0.0, 0.0], LogDensity).

	test(scaled_normal_target_04, false) :-
		scaled_normal_target::log_density([0.0, 0.0], _).

	test(correlated_normal_target_01, deterministic(LogDensity =~= 0.0)) :-
		correlated_normal_target::log_density([0.0, 0.0], LogDensity).

	test(correlated_normal_target_02, deterministic(LogDensity =~= -0.5263157894736842)) :-
		correlated_normal_target::log_density([1.0, 1.0], LogDensity).

	test(correlated_normal_target_03, deterministic(Gradient =~= [-0.5263157894736842, -0.5263157894736842])) :-
		correlated_normal_target::log_density_gradient([1.0, 1.0], Gradient).

	test(gaussian_mixture_target_01, deterministic(LogDensity1 =~= LogDensity2)) :-
		gaussian_mixture_target::log_density([3.0], LogDensity1),
		gaussian_mixture_target::log_density([-3.0], LogDensity2).

	test(gaussian_mixture_target_02, deterministic(LogDensity =~= Expected)) :-
		Expected is log(2.0) - 0.5 * log(2.0 * pi) - 4.5,
		gaussian_mixture_target::log_density([0.0], LogDensity).

	test(truncated_exponential_target_01, deterministic(LogDensity =~= -1.0)) :-
		truncated_exponential_target::log_density([1.0], LogDensity).

	test(truncated_exponential_target_02, false) :-
		truncated_exponential_target::log_density([-0.5], _).

	test(truncated_exponential_target_03, deterministic(LogDensity == negative_infinity)) :-
		truncated_exponential_target::log_density([3.5], LogDensity).

	test(truncated_exponential_target_04, false) :-
		truncated_exponential_target::log_density_gradient([3.5], _).

	test(discrete_pair_target_01, deterministic(LogDensity =~= 1.3862943611198906)) :-
		discrete_pair_target::log_density([0, 0], LogDensity).

	test(discrete_pair_target_02, deterministic(LogDensity =~= 0.6931471805599453)) :-
		discrete_pair_target::log_density([1, 2], LogDensity).

	test(discrete_pair_target_03, false) :-
		discrete_pair_target::log_density([3, 0], _).

	test(discrete_pair_target_04, false) :-
		discrete_pair_target::log_density([0.5, 0], _).

	test(discrete_pair_target_05, true((Count0 > 450, Count0 < 650))) :-
		findall(X, (between(1, 1000, _), discrete_pair_target::sample_conditional([1], [0, 0], fast_random(xoshiro128pp), [X]), X == 0), Xs),
		length(Xs, Count0).

	test(discrete_pair_target_06, true((Count > 40, Count < 160))) :-
		findall(X, (between(1, 1000, _), discrete_pair_target::sample_conditional([1, 2], [0, 0], fast_random(xoshiro128pp), [X, 2]), X == 0), Xs),
		length(Xs, Count).

	test(integer_walk_proposal_01, deterministic((State = [A, B], integer(A), integer(B), abs(A - 5) =< 1, abs(B - 7) =< 1))) :-
		integer_walk_proposal::propose([5, 7], fast_random(xoshiro128pp), State).

	test(integer_walk_proposal_02, false) :-
		integer_walk_proposal::log_proposal_ratio([5, 7], [6, 7], _).

	test(beta_binomial_target_01, deterministic(Blocks == [[1], [2]])) :-
		beta_binomial_target::blocks(Blocks).

	test(beta_binomial_target_02, true((0.0 =< P, P =< 1.0))) :-
		beta_binomial_target::sample_conditional([1], [0.5, 3], fast_random(xoshiro128pp), [P]).

	test(beta_binomial_target_03, true((integer(K), 0 =< K, K =< 10))) :-
		beta_binomial_target::sample_conditional([2], [0.5, 3], fast_random(xoshiro128pp), [K]).

	test(differentiable_targets_gradients, true) :-
		forall(
			differentiable_point(Target, Point),
			check_gradient(Target, Point)
		).

	% auxiliary predicates

	differentiable_point(standard_normal_target, [0.7, -1.3, 2.1]).
	differentiable_point(scaled_normal_target, [0.05, -1.3, 8.0]).
	differentiable_point(correlated_normal_target, [0.4, -0.8]).
	differentiable_point(banana_target, [1.5, 0.3]).
	differentiable_point(funnel_target, [-0.6, 0.9]).
	differentiable_point(truncated_exponential_target, [1.2]).

	check_gradient(Target, Point) :-
		Target::log_density_gradient(Point, Gradient),
		numerical_gradient(Target, Point, 1, Numerical),
		close_lists(Gradient, Numerical).

	close_lists([], []).
	close_lists([X| Xs], [Y| Ys]) :-
		abs(X - Y) < 1.0e-5,
		close_lists(Xs, Ys).

	numerical_gradient(_, Point, Index, []) :-
		length(Point, Length),
		Index > Length,
		!.
	numerical_gradient(Target, Point, Index, [Derivative| Derivatives]) :-
		shift_coordinate(Point, Index, 1.0e-6, Plus),
		shift_coordinate(Point, Index, -1.0e-6, Minus),
		Target::log_density(Plus, LogDensityPlus),
		Target::log_density(Minus, LogDensityMinus),
		Derivative is (LogDensityPlus - LogDensityMinus) / 2.0e-6,
		NextIndex is Index + 1,
		numerical_gradient(Target, Point, NextIndex, Derivatives).

	shift_coordinate([Value| Values], 1, Delta, [Shifted| Values]) :-
		!,
		Shifted is Value + Delta.
	shift_coordinate([Value| Values], Index, Delta, [Value| Shifted]) :-
		NextIndex is Index - 1,
		shift_coordinate(Values, NextIndex, Delta, Shifted).

	alternating_series(0, []) :-
		!.
	alternating_series(Count, [1.0, -1.0| Series]) :-
		Remaining is Count - 1,
		alternating_series(Remaining, Series).

	numbers(Lower, Upper, []) :-
		Lower > Upper,
		!.
	numbers(Lower, Upper, [Float| Numbers]) :-
		Float is float(Lower),
		Next is Lower + 1,
		numbers(Next, Upper, Numbers).

	shift([], _, []).
	shift([Value| Values], Delta, [Shifted| Shifteds]) :-
		Shifted is Value + Delta,
		shift(Values, Delta, Shifteds).

	exponentials([], []).
	exponentials([Value| Values], [Exponential| Exponentials]) :-
		Exponential is exp(Value),
		exponentials(Values, Exponentials).

	% AR(1) process driven by the given noise in [0, 1) (centered at zero)
	ar1_series([], _, _, []).
	ar1_series([Noise| Noises], Coefficient, Previous, [Value| Series]) :-
		Value is Coefficient * Previous + Noise - 0.5,
		ar1_series(Noises, Coefficient, Value, Series).

	reference_chain(1, [1.2, 0.8, 1.9, 1.4, 0.7, 1.1, 1.6, 0.9, 1.3, 1.0]).
	reference_chain(2, [2.1, 1.7, 2.4, 1.9, 2.8, 2.2, 1.6, 2.5, 2.0, 2.3]).
	reference_chain(3, [0.5, 1.5, 1.0, 0.3, 1.2, 0.8, 1.8, 0.6, 1.4, 0.9]).
	reference_chain(4, [0.5, 1.5, 1.0, 0.3, 1.2, 0.8, 1.8, 0.6, 1.4, 0.9, 0.7, 1.1]).
	reference_chain(5, [0.1, 0.3, 0.5, 0.8, 1.0, 1.2, 1.1, 0.9, 0.6, 0.4, 0.2, 0.0, -0.2, -0.1, 0.2, 0.4]).
	reference_chain(6, [0.5, 0.7, 0.9, 1.1, 1.0, 0.8, 0.6, 0.5, 0.3, 0.1, 0.2, 0.4, 0.6, 0.7, 0.9, 1.0]).

	% deterministic pseudo-random series in [0, 1) generated with a linear congruential
	% generator that doesn't overflow the integers of backends with bounded integers
	lcg_series(0, _, []) :-
		!.
	lcg_series(Count, Seed0, [Value| Series]) :-
		Seed is (75 * Seed0 + 74) mod 65537,
		Value is Seed / 65537.0,
		Remaining is Count - 1,
		lcg_series(Remaining, Seed, Series).

	last([Last], Last) :-
		!.
	last([_| Rest], Last) :-
		last(Rest, Last).

:- end_object.
