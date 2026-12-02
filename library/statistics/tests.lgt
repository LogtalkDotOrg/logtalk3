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
		version is 0:7:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Unit tests for the "statistics" library.'
	]).

	:- uses(lgtunit, [
		op(700, xfx, =~=), (=~=)/2
	]).

	cover(statistics).
	cover(sample).
	cover(population).

	% product/2 tests

	test(sample_product_2_01, false) :-
		sample::product([], _).

	test(sample_product_2_02, deterministic(Product == 6)) :-
		sample::product([1,2,3], Product).

	% sum/2 tests

	test(sample_sum_2_01, false) :-
		sample::sum([], _).

	test(sample_sum_2_02, deterministic(Sum == 6)) :-
		sample::sum([1,2,3], Sum).

	% max/2 tests

	test(sample_max_2_01, false) :-
		sample::max([], _).

	test(sample_max_2_02, deterministic(Max == 3)) :-
		sample::max([1,2,3], Max).

	% min/2 tests

	test(sample_min_2_01, false) :-
		sample::min([], _).

	test(sample_min_2_02, deterministic(Min == 1)) :-
		sample::min([1,2,3], Min).

	% min_max/3 tests

	test(sample_min_max_3_01, false) :-
		sample::min_max([], _, _).

	test(sample_min_max_3_02, deterministic(Min-Max == 1-3)) :-
		sample::min_max([1,2,3], Min, Max).

	% range/2 tests

	test(sample_range_2_01, false) :-
		sample::range([], _).

	test(sample_range_2_02, deterministic(Range == 35)) :-
		sample::range([35,36,46,68,70], Range).

	% standard_deviation/2 tests

	test(sample_standard_deviation_2_01, false) :-
		sample::standard_deviation([], _).

	test(sample_standard_deviation_2_02, deterministic(StandardDeviation =~= 17.0)) :-
		sample::standard_deviation([35,36,46,68,70], StandardDeviation).

	test(population_standard_deviation_2_02, deterministic(StandardDeviation =~= 15.205262246999)) :-
		population::standard_deviation([35,36,46,68,70], StandardDeviation).

	% arithmetic_mean/2 tests

	test(sample_arithmetic_mean_2_01, false) :-
		sample::arithmetic_mean([], _).

	test(sample_arithmetic_mean_2_02, deterministic(Mean =~= 51.0)) :-
		sample::arithmetic_mean([35,36,46,68,70], Mean).

	% geometric_mean/2 tests

	test(sample_geometric_mean_2_01, false) :-
		sample::geometric_mean([], _).

	test(sample_geometric_mean_2_02, deterministic(Mean =~= 48.769361068906)) :-
		sample::geometric_mean([35,36,46,68,70], Mean).

	% harmonic_mean/2 tests

	test(sample_harmonic_mean_2_01, false) :-
		sample::harmonic_mean([], _).

	test(sample_harmonic_mean_2_02, deterministic(Mean =~= 46.694089547712)) :-
		sample::harmonic_mean([35,36,46,68,70], Mean).

	% weighted_mean/3 tests

	test(sample_weighted_mean_3_01, false) :-
		sample::weighted_mean([], [], _).

	test(sample_weighted_mean_3_02, deterministic(Mean =~= 83.0)) :-
		sample::weighted_mean([0.4, 0.4, 0.2], [80, 80, 95], Mean).

	% median/2 tests

	test(sample_median_2_01, false) :-
		sample::median([], _).

	test(sample_median_2_02, deterministic(Median =~= 41.0)) :-
		sample::median([35,36,46,68], Median).

	test(sample_median_2_03, deterministic(Median =~= 46.0)) :-
		sample::median([35,36,46,68,70], Median).

	% modes/2 tests

	test(numberlist_modes_2_01, false) :-
		sample::modes([], _).

	test(numberlist_modes_2_02, deterministic(Modes == [1])) :-
		sample::modes([1,0,1,2,2,1], Modes).

	test(numberlist_modes_2_03, deterministic(Modes == [2,3])) :-
		sample::modes([1,2,1,2,2,3,3,4,3], Modes).

	test(numberlist_modes_2_04, deterministic(Modes == [1,2,3])) :-
		sample::modes([1,2,3], Modes).

	% average_deviation/3 tests

	test(sample_average_deviation_3_01, false) :-
		sample::average_deviation([], _, _).

	test(sample_average_deviation_3_02, deterministic(Deviation =~= 14.4)) :-
		sample::arithmetic_mean([35,36,46,68,70], Mean),
		sample::average_deviation([35,36,46,68,70], Mean, Deviation).

	% mean_deviation/2 tests

	test(sample_mean_deviation_2_01, false) :-
		sample::mean_deviation([], _).

	test(sample_mean_deviation_2_02, deterministic(Deviation =~= 14.4)) :-
		sample::mean_deviation([35,36,46,68,70], Deviation).

	% median_deviation/2 tests

	test(sample_median_deviation_2_01, false) :-
		sample::median_deviation([], _).

	test(sample_median_deviation_2_02, deterministic(Deviation =~= 13.4)) :-
		sample::median_deviation([35,36,46,68,70], Deviation).

	% coefficient_of_variation/2 tests

	test(sample_coefficient_of_variation_2_01, false) :-
		sample::coefficient_of_variation([], _).

	test(sample_coefficient_of_variation_2_02, deterministic(Variation =~= 0.3333333333333333)) :-
		sample::coefficient_of_variation([35,36,46,68,70], Variation).

	% relative_standard_deviation/2 tests

	test(sample_relative_standard_deviation_2_01, false) :-
		sample::relative_standard_deviation([], _).

	test(sample_relative_standard_deviation_2_02, deterministic(Deviation =~= 33.33333333333333)) :-
		sample::relative_standard_deviation([35,36,46,68,70], Deviation).

	% skewness/2 tests

	test(sample_skewness_2_01, false) :-
		sample::skewness([], _).

	test(sample_skewness_2_02, deterministic(Skewness =~= 0.16999796458375738)) :-
		sample::skewness([35,36,46,68,70], Skewness).

	test(population_skewness_2_02, deterministic(Skewness =~= 0.354162)) :-
		population::skewness([35,36,46,68,70], Skewness).

	% kurtosis/2 tests

	test(sample_kurtosis_2_01, false) :-
		sample::kurtosis([], _).

	test(sample_kurtosis_2_02, deterministic(Kurtosis =~= -2.208275762981765)) :-
		sample::kurtosis([35,36,46,68,70], Kurtosis).

	test(population_kurtosis_2_03, deterministic(Kurtosis =~= -3.05172)) :-
		population::kurtosis([35,36,46,68,70], Kurtosis).

	% variance/2 tests

	test(sample_variance_2_01, false) :-
		sample::variance([], _).

	test(sample_variance_2_02, deterministic(Variance =~= 289.0)) :-
		sample::variance([35,36,46,68,70], Variance).

	test(population_variance_2_03, deterministic(Variance =~= 231.2)) :-
		population::variance([35,36,46,68,70], Variance).

	% z_normalization/2 tests

	test(sample_z_normalization_2_01, false) :-
		sample::z_normalization([], _).

	test(sample_z_normalization_2_02, deterministic(ZScores =~= [-0.9411764705882353,-0.8823529411764706,-0.29411764705882354,1.0,1.1176470588235294])) :-
		sample::z_normalization([35,36,46,68,70], ZScores).

	% fractile/3 tests

	test(sample_fractile_3_01, false) :-
		sample::fractile(0.5, [], _).

	test(sample_fractile_3_02, false) :-
		sample::fractile(0.0, [1,2,3], _).

	test(sample_fractile_3_03, false) :-
		sample::fractile(1.0, [1,2,3], _).

	test(sample_fractile_3_04, deterministic(Fractile == 7)) :-
		sample::fractile(0.25, [3, 6, 7, 8, 8, 10, 13, 15, 16, 20], Fractile).

	test(sample_fractile_3_05, deterministic(Fractile == 8)) :-
		sample::fractile(0.5, [3, 6, 7, 8, 8, 10, 13, 15, 16, 20], Fractile).

	test(sample_fractile_3_06, deterministic(Fractile == 15)) :-
		sample::fractile(0.75, [3, 6, 7, 8, 8, 10, 13, 15, 16, 20], Fractile).

	% valid/1 tests

	test(sample_valid_1_01, false) :-
		sample::valid(_).

	test(sample_valid_1_02, false) :-
		sample::valid([1,2,3| _]).

	test(sample_valid_1_03, deterministic) :-
		sample::valid([1,2,3]).

	% percentile/3 tests

	test(sample_percentile_3_01, false) :-
		sample::percentile(50, [], _).

	test(sample_percentile_3_02, false) :-
		sample::percentile(0, [1,2,3], _).

	test(sample_percentile_3_03, false) :-
		sample::percentile(100, [1,2,3], _).

	test(sample_percentile_3_04, deterministic(Percentile == 7)) :-
		sample::percentile(25, [3, 6, 7, 8, 8, 10, 13, 15, 16, 20], Percentile).

	test(sample_percentile_3_05, deterministic(Percentile == 8)) :-
		sample::percentile(50, [3, 6, 7, 8, 8, 10, 13, 15, 16, 20], Percentile).

	test(sample_percentile_3_06, deterministic(Percentile == 15)) :-
		sample::percentile(75, [3, 6, 7, 8, 8, 10, 13, 15, 16, 20], Percentile).

	% quartiles/4 tests

	test(sample_quartiles_4_01, false) :-
		sample::quartiles([], _, _, _).

	test(sample_quartiles_4_02, false) :-
		sample::quartiles([1], _, _, _).

	test(sample_quartiles_4_03, deterministic((Q1 =~= 1.5, Q2 =~= 2.5, Q3 =~= 3.5))) :-
		sample::quartiles([1,2,3,4], Q1, Q2, Q3).

	test(sample_quartiles_4_04, deterministic((Q1 =~= 1.5, Q2 =~= 3.0, Q3 =~= 4.5))) :-
		sample::quartiles([1,2,3,4,5], Q1, Q2, Q3).

	test(sample_quartiles_4_05, deterministic((Q1 =~= 2.5, Q2 =~= 4.5, Q3 =~= 6.5))) :-
		sample::quartiles([1,2,3,4,5,6,7,8], Q1, Q2, Q3).

	% interquartile_range/2 tests

	test(sample_interquartile_range_2_01, false) :-
		sample::interquartile_range([], _).

	test(sample_interquartile_range_2_02, deterministic(IQR =~= 2.0)) :-
		sample::interquartile_range([1,2,3,4], IQR).

	test(sample_interquartile_range_2_03, deterministic(IQR =~= 4.0)) :-
		sample::interquartile_range([1,2,3,4,5,6,7,8], IQR).

	% covariance/3 tests

	test(sample_covariance_3_01, false) :-
		sample::covariance([], [], _).

	test(sample_covariance_3_02, deterministic(Covariance =~= 1.5)) :-
		sample::covariance([1,2,3,4,5], [2,4,5,4,5], Covariance).

	test(population_covariance_3_01, deterministic(Covariance =~= 1.2)) :-
		population::covariance([1,2,3,4,5], [2,4,5,4,5], Covariance).

	% correlation/3 tests

	test(sample_correlation_3_01, false) :-
		sample::correlation([], [], _).

	test(sample_correlation_3_02, deterministic(Correlation =~= 0.7745966692414834)) :-
		sample::correlation([1,2,3,4,5], [2,4,5,4,5], Correlation).

	test(population_correlation_3_01, deterministic(Correlation =~= 0.7745966692414834)) :-
		population::correlation([1,2,3,4,5], [2,4,5,4,5], Correlation).

	% ranks/2 tests

	test(sample_ranks_2_01, false) :-
		sample::ranks([], _).

	test(sample_ranks_2_02, deterministic(Ranks =~= [1.0])) :-
		sample::ranks([7], Ranks).

	test(sample_ranks_2_03, deterministic(Ranks =~= [3.0, 1.0, 2.0])) :-
		sample::ranks([3, 1, 2], Ranks).

	test(sample_ranks_2_04, deterministic(Ranks =~= [1.0, 2.5, 2.5, 4.0])) :-
		sample::ranks([10, 20, 20, 30], Ranks).

	test(sample_ranks_2_05, deterministic(Ranks =~= [2.0, 2.0, 2.0])) :-
		sample::ranks([5, 5, 5], Ranks).

	test(sample_ranks_2_06, deterministic(Ranks =~= [4.5, 1.5, 3.0, 1.5, 4.5])) :-
		sample::ranks([5, 1, 4, 1, 5], Ranks).

	test(sample_ranks_2_07, deterministic(Ranks =~= [1.5, 1.5, 3.0])) :-
		sample::ranks([1, 1.0, 2], Ranks).

	test(sample_ranks_2_08, deterministic(Ranks =~= [2.0, 1.0, 3.0])) :-
		sample::ranks([-1.0, -3.0, 0.0], Ranks).

	test(sample_ranks_2_09, deterministic(Sum =~= 210.0)) :-
		sample::ranks([3, 1, 4, 1, 5, 9, 2, 6, 5, 3, 5, 8, 9, 7, 9, 3, 2, 3, 8, 4], Ranks),
		numberlist::sum(Ranks, Sum).

	test(population_ranks_2_01, false) :-
		population::ranks([], _).

	test(population_ranks_2_02, deterministic(Ranks =~= [1.0])) :-
		population::ranks([7], Ranks).

	test(population_ranks_2_03, deterministic(Ranks =~= [3.0, 1.0, 2.0])) :-
		population::ranks([3, 1, 2], Ranks).

	test(population_ranks_2_04, deterministic(Ranks =~= [1.0, 2.5, 2.5, 4.0])) :-
		population::ranks([10, 20, 20, 30], Ranks).

	test(population_ranks_2_05, deterministic(Ranks =~= [2.0, 2.0, 2.0])) :-
		population::ranks([5, 5, 5], Ranks).

	test(population_ranks_2_06, deterministic(Ranks =~= [4.5, 1.5, 3.0, 1.5, 4.5])) :-
		population::ranks([5, 1, 4, 1, 5], Ranks).

	test(population_ranks_2_07, deterministic(Ranks =~= [1.5, 1.5, 3.0])) :-
		population::ranks([1, 1.0, 2], Ranks).

	test(population_ranks_2_08, deterministic(Ranks =~= [2.0, 1.0, 3.0])) :-
		population::ranks([-1.0, -3.0, 0.0], Ranks).

	test(population_ranks_2_09, deterministic(Sum =~= 210.0)) :-
		population::ranks([3, 1, 4, 1, 5, 9, 2, 6, 5, 3, 5, 8, 9, 7, 9, 3, 2, 3, 8, 4], Ranks),
		numberlist::sum(Ranks, Sum).

	% rank_correlation/3 tests

	test(sample_rank_correlation_3_01, false) :-
		sample::rank_correlation([], [], _).

	test(sample_rank_correlation_3_02, deterministic(Correlation =~= 0.7378647873726218)) :-
		sample::rank_correlation([1,2,3,4,5], [2,4,5,4,5], Correlation).

	test(sample_rank_correlation_3_03, deterministic(Correlation =~= 1.0)) :-
		sample::rank_correlation([1,2,3,4,5], [10,20,30,40,50], Correlation).

	% trimmed_mean/3 tests

	test(sample_trimmed_mean_3_01, false) :-
		sample::trimmed_mean(0.1, [], _).

	test(sample_trimmed_mean_3_02, deterministic(Mean =~= 51.0)) :-
		sample::trimmed_mean(0.0, [35,36,46,68,70], Mean).

	test(sample_trimmed_mean_3_03, deterministic(Mean =~= 50.0)) :-
		sample::trimmed_mean(0.2, [35,36,46,68,70], Mean).

	test(sample_trimmed_mean_3_04, deterministic(Mean =~= 5.5)) :-
		sample::trimmed_mean(0.1, [1,2,3,4,5,6,7,8,9,10], Mean).

	% sum_of_squares/2 tests

	test(sample_sum_of_squares_2_01, false) :-
		sample::sum_of_squares([], _).

	test(sample_sum_of_squares_2_02, deterministic(Sum =~= 1156.0)) :-
		sample::sum_of_squares([35,36,46,68,70], Sum).

	% central_moment/3 tests

	test(sample_central_moment_3_01, false) :-
		sample::central_moment(2, [], _).

	test(sample_central_moment_3_02, deterministic(Moment =~= 231.2)) :-
		sample::central_moment(2, [35,36,46,68,70], Moment).

	test(sample_central_moment_3_03, deterministic(Moment =~= 835.2)) :-
		sample::central_moment(3, [35,36,46,68,70], Moment).

	% min_max_normalization/2 tests

	test(sample_min_max_normalization_2_01, false) :-
		sample::min_max_normalization([], _).

	test(sample_min_max_normalization_2_02, false) :-
		sample::min_max_normalization([5,5,5], _).

	test(sample_min_max_normalization_2_03, deterministic(Normalized =~= [0.0, 0.5, 1.0])) :-
		sample::min_max_normalization([1,2,3], Normalized).

	test(sample_min_max_normalization_2_04, deterministic(Normalized =~= [0.0, 0.02857142857142857, 0.3142857142857143, 0.9428571428571428, 1.0])) :-
		sample::min_max_normalization([35,36,46,68,70], Normalized).

	% frequency_distribution/2 tests

	test(sample_frequency_distribution_2_01, false) :-
		sample::frequency_distribution([], _).

	test(sample_frequency_distribution_2_02, deterministic(Distribution == [1-2, 2-3, 3-1])) :-
		sample::frequency_distribution([1,2,1,2,3,2], Distribution).

	test(sample_frequency_distribution_2_03, deterministic(Distribution == [1-1, 2-1, 3-1])) :-
		sample::frequency_distribution([3,1,2], Distribution).

	% standard_error/2 tests

	test(sample_standard_error_2_01, false) :-
		sample::standard_error([], _).

	test(sample_standard_error_2_02, deterministic(Error =~= 7.6026310920975)) :-
		sample::standard_error([35,36,46,68,70], Error).

	test(population_standard_error_2_01, deterministic(Error =~= 6.7999999999999)) :-
		population::standard_error([35,36,46,68,70], Error).

	% mean_squared_error/3 tests

	test(sample_mean_squared_error_3_01, false) :-
		sample::mean_squared_error([], [], _).

	test(sample_mean_squared_error_3_02, deterministic(MSE =~= 1.0)) :-
		sample::mean_squared_error([1,2,3], [2,3,4], MSE).

	test(sample_mean_squared_error_3_03, deterministic(MSE =~= 0.5)) :-
		sample::mean_squared_error([1,2,3,4], [1,3,3,5], MSE).

	% root_mean_squared_error/3 tests

	test(sample_root_mean_squared_error_3_01, false) :-
		sample::root_mean_squared_error([], [], _).

	test(sample_root_mean_squared_error_3_02, deterministic(RMSE =~= 1.0)) :-
		sample::root_mean_squared_error([1,2,3], [2,3,4], RMSE).

	test(sample_root_mean_squared_error_3_03, deterministic(RMSE =~= 0.7071067811865476)) :-
		sample::root_mean_squared_error([1,2,3,4], [1,3,3,5], RMSE).

	test(sample_autocovariance_3_01, false) :-
		sample::autocovariance([], 0, _).

	test(sample_autocovariance_3_02, false) :-
		sample::autocovariance([1,2,3], 3, _).

	test(sample_autocovariance_3_03, deterministic(Autocovariance =~= 2.0)) :-
		sample::autocovariance([1,2,3,4,5], 0, Autocovariance).

	test(sample_autocovariance_3_04, deterministic(Autocovariance =~= -0.2)) :-
		sample::autocovariance([1,2,3,4,5], 2, Autocovariance).

	test(sample_autocovariance_3_05, deterministic(Autocovariance =~= 1.625)) :-
		sample::autocovariance([2,4,4,4,5,5,7,9], 1, Autocovariance).

	test(sample_autocorrelation_3_01, false) :-
		sample::autocorrelation([], 0, _).

	test(sample_autocorrelation_3_02, false) :-
		sample::autocorrelation([3,3,3,3], 1, _).

	test(sample_autocorrelation_3_03, false) :-
		sample::autocorrelation([1,2,3], 3, _).

	test(sample_autocorrelation_3_04, deterministic(Autocorrelation =~= 1.0)) :-
		sample::autocorrelation([1,2,3,4,5], 0, Autocorrelation).

	test(sample_autocorrelation_3_05, deterministic(Autocorrelation =~= 0.4)) :-
		sample::autocorrelation([1,2,3,4,5], 1, Autocorrelation).

	test(sample_autocorrelation_3_06, deterministic(Autocorrelation =~= -0.4)) :-
		sample::autocorrelation([1,2,3,4,5], 4, Autocorrelation).

	test(sample_autocorrelations_3_01, false) :-
		sample::autocorrelations([], 0, _).

	test(sample_autocorrelations_3_02, false) :-
		sample::autocorrelations([1,1,1], 1, _).

	test(sample_autocorrelations_3_03, false) :-
		sample::autocorrelations([1,2,3], 3, _).

	test(sample_autocorrelations_3_04, deterministic(Autocorrelations =~= [1.0, 0.4, -0.1, -0.4, -0.4])) :-
		sample::autocorrelations([1,2,3,4,5], 4, Autocorrelations).

	test(sample_autocorrelations_3_05, deterministic(Autocorrelations =~= [1.0, 0.40625, 0.125, 0.03125])) :-
		sample::autocorrelations([2,4,4,4,5,5,7,9], 3, Autocorrelations).

	test(sample_autocorrelations_3_06, deterministic(Autocorrelations =~= [1.0])) :-
		sample::autocorrelations([1,2,4], 0, Autocorrelations).

	test(population_autocovariance_3_01, false) :-
		population::autocovariance([], 0, _).

	test(population_autocovariance_3_02, false) :-
		population::autocovariance([1,2,3], 3, _).

	test(population_autocovariance_3_03, deterministic(Autocovariance =~= 2.0)) :-
		population::autocovariance([1,2,3,4,5], 0, Autocovariance).

	test(population_autocovariance_3_04, deterministic(Autocovariance =~= -0.2)) :-
		population::autocovariance([1,2,3,4,5], 2, Autocovariance).

	test(population_autocovariance_3_05, deterministic(Autocovariance =~= 1.625)) :-
		population::autocovariance([2,4,4,4,5,5,7,9], 1, Autocovariance).

	test(population_autocorrelation_3_01, false) :-
		population::autocorrelation([], 0, _).

	test(population_autocorrelation_3_02, false) :-
		population::autocorrelation([3,3,3,3], 1, _).

	test(population_autocorrelation_3_03, false) :-
		population::autocorrelation([1,2,3], 3, _).

	test(population_autocorrelation_3_04, deterministic(Autocorrelation =~= 1.0)) :-
		population::autocorrelation([1,2,3,4,5], 0, Autocorrelation).

	test(population_autocorrelation_3_05, deterministic(Autocorrelation =~= 0.4)) :-
		population::autocorrelation([1,2,3,4,5], 1, Autocorrelation).

	test(population_autocorrelation_3_06, deterministic(Autocorrelation =~= -0.4)) :-
		population::autocorrelation([1,2,3,4,5], 4, Autocorrelation).

	test(population_autocorrelations_3_01, false) :-
		population::autocorrelations([], 0, _).

	test(population_autocorrelations_3_02, false) :-
		population::autocorrelations([1,1,1], 1, _).

	test(population_autocorrelations_3_03, false) :-
		population::autocorrelations([1,2,3], 3, _).

	test(population_autocorrelations_3_04, deterministic(Autocorrelations =~= [1.0, 0.4, -0.1, -0.4, -0.4])) :-
		population::autocorrelations([1,2,3,4,5], 4, Autocorrelations).

	test(population_autocorrelations_3_05, deterministic(Autocorrelations =~= [1.0, 0.40625, 0.125, 0.03125])) :-
		population::autocorrelations([2,4,4,4,5,5,7,9], 3, Autocorrelations).

	test(population_autocorrelations_3_06, deterministic(Autocorrelations =~= [1.0])) :-
		population::autocorrelations([1,2,4], 0, Autocorrelations).

:- end_object.
