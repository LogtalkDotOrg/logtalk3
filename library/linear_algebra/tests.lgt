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
		version is 2:3:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Unit tests for the "linear_algebra" library.'
	]).

	:- uses(lgtunit, [
		op(700, xfx, =~=), (=~=)/2, assertion/1
	]).

	:- set_logtalk_flag(arithmetic_expressions, silent).

	cover(linear_algebra).

	test(linear_algebra_new_vector_3, deterministic(Vector == [0.0, 0.0, 0.0])) :-
		linear_algebra::new_vector(3, 0.0, Vector).

	test(linear_algebra_new_vector_like_2, deterministic(Vector == [0.0, 0.0, 0.0])) :-
		linear_algebra::new_vector_like([1.0, 2.0, 3.0], Vector).

	test(linear_algebra_new_matrix_4, deterministic(Matrix == [[1.0, 1.0], [1.0, 1.0]])) :-
		linear_algebra::new_matrix(2, 2, 1.0, Matrix).

	test(linear_algebra_add_scaled_vector_4, deterministic(Updated == [2.0, 3.0, 4.0])) :-
		linear_algebra::add_scaled_vector([1.0, 2.0, 3.0], 1.0, [1.0, 1.0, 1.0], Updated).

	test(linear_algebra_dot_product_3, deterministic(Value == 11.0)) :-
		linear_algebra::dot_product([1.0, 2.0], [3.0, 4.0], Value).

	test(linear_algebra_dot_product_3_empty, deterministic(Value == 0.0)) :-
		linear_algebra::dot_product([], [], Value).

	test(linear_algebra_dot_product_3_mismatched, fail) :-
		linear_algebra::dot_product([], [1.0], _).

	test(linear_algebra_dot_product_3_mismatched_reverse, fail) :-
		linear_algebra::dot_product([1.0], [], _).

	test(linear_algebra_euclidean_norm_2, deterministic(Norm =~= 5.0)) :-
		linear_algebra::euclidean_norm([3.0, 4.0], Norm).

	test(linear_algebra_euclidean_norm_2_empty, deterministic(Norm == 0.0)) :-
		linear_algebra::euclidean_norm([], Norm).

	test(linear_algebra_vector_norm_3_order_1, deterministic(Norm == 7.0)) :-
		linear_algebra::vector_norm([3.0, 4.0], 1, Norm).

	test(linear_algebra_vector_norm_3_empty_order_1, deterministic(Norm == 0.0)) :-
		linear_algebra::vector_norm([], 1, Norm).

	test(linear_algebra_vector_norm_3_empty_order_2, deterministic(Norm == 0.0)) :-
		linear_algebra::vector_norm([], 2, Norm).

	test(linear_algebra_vector_norm_3_empty_order_3_5, deterministic(Norm == 0.0)) :-
		linear_algebra::vector_norm([], 3.5, Norm).

	test(linear_algebra_vector_norm_3_order_inf, deterministic(Norm == 4.0)) :-
		linear_algebra::vector_norm([3.0, 4.0], inf, Norm).

	test(linear_algebra_vector_norm_3_empty_order_inf, deterministic(Norm == 0.0)) :-
		linear_algebra::vector_norm([], inf, Norm).

	test(linear_algebra_vector_norm_3_empty_order_infinity, deterministic(Norm == 0.0)) :-
		linear_algebra::vector_norm([], infinity, Norm).

	test(linear_algebra_vector_norm_3_invalid_order, error(domain_error(positive_number_or_infinity, 0))) :-
		linear_algebra::vector_norm([3.0, 4.0], 0, _).

	test(linear_algebra_vector_norm_3_empty_invalid_order, error(domain_error(positive_number_or_infinity, 0))) :-
		linear_algebra::vector_norm([], 0, _).

	test(linear_algebra_basis_vector_3, deterministic(Vector == [0.0, 1.0, 0.0])) :-
		linear_algebra::basis_vector(3, 2, Vector).

	test(linear_algebra_transpose_matrix_2, deterministic(Transpose == [[1.0, 4.0], [2.0, 5.0], [3.0, 6.0]])) :-
		linear_algebra::transpose_matrix([[1.0, 2.0, 3.0], [4.0, 5.0, 6.0]], Transpose).

	test(linear_algebra_vector_value_3, deterministic(Value == 2.0)) :-
		linear_algebra::vector_value([1.0, 2.0, 3.0], 2, Value).

	test(linear_algebra_matrix_row_3, deterministic(Row == [4.0, 5.0, 6.0])) :-
		linear_algebra::matrix_row([[1.0, 2.0, 3.0], [4.0, 5.0, 6.0]], 2, Row).

	test(linear_algebra_matrix_column_3, deterministic(Column == [2.0, 5.0])) :-
		linear_algebra::matrix_column([[1.0, 2.0, 3.0], [4.0, 5.0, 6.0]], 2, Column).

	test(linear_algebra_normalize_vector_2, deterministic((X =~= 0.6, Y =~= 0.8))) :-
		linear_algebra::normalize_vector([3.0, 4.0], [X, Y]).

	test(linear_algebra_normalize_vector_2_empty, deterministic(Vector == [])) :-
		linear_algebra::normalize_vector([], Vector).

	test(linear_algebra_normalize_vector_3_large_tolerance, deterministic(Vector == [3.0, 4.0])) :-
		linear_algebra::normalize_vector([3.0, 4.0], 10.0, Vector).

	test(linear_algebra_normalize_vector_3_empty, deterministic(Vector == [])) :-
		linear_algebra::normalize_vector([], 1.0e-12, Vector).

	test(linear_algebra_normalize_vector_3_negative_tolerance, error(domain_error(non_negative_number, -1.0))) :-
		linear_algebra::normalize_vector([3.0, 4.0], -1.0, _).

	test(linear_algebra_normalize_vector_3_empty_negative_tolerance, error(domain_error(non_negative_number, -1.0))) :-
		linear_algebra::normalize_vector([], -1.0, _).

	test(linear_algebra_difference_norm_3_empty, deterministic(Norm == 0.0)) :-
		linear_algebra::difference_norm([], [], Norm).

	test(linear_algebra_first_significant_component_2, deterministic(Value == 0.5)) :-
		linear_algebra::first_significant_component([1.0e-13, 0.5, -0.2], Value).

	test(linear_algebra_first_significant_component_3, deterministic(Value == 0.6)) :-
		linear_algebra::first_significant_component([0.1, 0.4, 0.6], 0.5, Value).

	test(linear_algebra_first_significant_component_3_negative_tolerance, error(domain_error(non_negative_number, -1.0))) :-
		linear_algebra::first_significant_component([0.1, 0.4, 0.6], -1.0, _).

	test(linear_algebra_stabilize_vector_sign_2, deterministic(Vector == [1.0, -2.0])) :-
		linear_algebra::stabilize_vector_sign([-1.0, 2.0], Vector).

	test(linear_algebra_stabilize_vector_sign_3, deterministic(Vector == [1.0e-13, 2.0])) :-
		linear_algebra::stabilize_vector_sign([-1.0e-13, -2.0], 1.0e-12, Vector).

	test(linear_algebra_stabilize_vector_sign_3_negative_tolerance, error(domain_error(non_negative_number, -1.0))) :-
		linear_algebra::stabilize_vector_sign([1.0, -2.0], -1.0, _).

	test(linear_algebra_matrix_vector_product_3, deterministic(Product == [2.0, 4.0])) :-
		linear_algebra::matrix_vector_product([[1.0, 2.0], [3.0, 4.0]], [0.0, 1.0], Product).

	test(linear_algebra_matrix_vector_product_3_empty_rows, deterministic(Product == [0.0, 0.0])) :-
		linear_algebra::matrix_vector_product([[], []], [], Product).

	test(linear_algebra_matrix_vector_product_3_mismatched, fail) :-
		linear_algebra::matrix_vector_product([[1.0], [2.0]], [], _).

	test(linear_algebra_identity_matrix_2, deterministic(Matrix == [[1.0, 0.0], [0.0, 1.0]])) :-
		linear_algebra::identity_matrix(2, Matrix).

	test(linear_algebra_matrix_diagonal_2, deterministic(Diagonal == [1.0, 5.0, 9.0])) :-
		linear_algebra::matrix_diagonal([[1.0, 2.0, 3.0], [4.0, 5.0, 6.0], [7.0, 8.0, 9.0]], Diagonal).

	test(linear_algebra_matrix_diagonal_3, deterministic(Diagonal == [2.0, 6.0])) :-
		linear_algebra::matrix_diagonal([[1.0, 2.0, 3.0], [4.0, 5.0, 6.0], [7.0, 8.0, 9.0]], 1, Diagonal).

	test(linear_algebra_diagonal_matrix_2, deterministic(Matrix == [[1.0, 0.0, 0.0], [0.0, 2.0, 0.0], [0.0, 0.0, 3.0]])) :-
		linear_algebra::diagonal_matrix([1.0, 2.0, 3.0], Matrix).

	test(linear_algebra_diagonal_matrix_3, deterministic(Matrix == [[0.0, 1.0, 0.0, 0.0], [0.0, 0.0, 2.0, 0.0], [0.0, 0.0, 0.0, 3.0], [0.0, 0.0, 0.0, 0.0]])) :-
		linear_algebra::diagonal_matrix([1.0, 2.0, 3.0], 1, Matrix).

	test(linear_algebra_diagonal_matrix_4, deterministic(Matrix == [[0.0, 0.0, 0.0, 0.0], [1.0, 0.0, 0.0, 0.0], [0.0, 2.0, 0.0, 0.0], [0.0, 0.0, 0.0, 0.0]])) :-
		linear_algebra::diagonal_matrix([1.0, 2.0], -1, 4, Matrix).

	test(linear_algebra_diagonal_matrix_4_small_size, error(domain_error(minimum_matrix_size(3), 2))) :-
		linear_algebra::diagonal_matrix([1.0, 2.0], 1, 2, _).

	test(linear_algebra_matrix_trace_2, deterministic(Trace == 15.0)) :-
		linear_algebra::matrix_trace([[1.0, 2.0, 3.0], [4.0, 5.0, 6.0], [7.0, 8.0, 9.0]], Trace).

	test(linear_algebra_shift_matrix_diagonal_3, deterministic(Matrix == [[1.5, 2.0], [3.0, 4.5]])) :-
		linear_algebra::shift_matrix_diagonal([[1.0, 2.0], [3.0, 4.0]], 0.5, Matrix).

	test(linear_algebra_upper_triangular_part_2, deterministic(Matrix == [[1.0, 2.0, 3.0], [0.0, 5.0, 6.0], [0.0, 0.0, 9.0]])) :-
		linear_algebra::upper_triangular_part([[1.0, 2.0, 3.0], [4.0, 5.0, 6.0], [7.0, 8.0, 9.0]], Matrix).

	test(linear_algebra_upper_triangular_part_3, deterministic(Matrix == [[0.0, 2.0, 3.0], [0.0, 0.0, 6.0], [0.0, 0.0, 0.0]])) :-
		linear_algebra::upper_triangular_part([[1.0, 2.0, 3.0], [4.0, 5.0, 6.0], [7.0, 8.0, 9.0]], 1, Matrix).

	test(linear_algebra_lower_triangular_part_2, deterministic(Matrix == [[1.0, 0.0, 0.0], [4.0, 5.0, 0.0], [7.0, 8.0, 9.0]])) :-
		linear_algebra::lower_triangular_part([[1.0, 2.0, 3.0], [4.0, 5.0, 6.0], [7.0, 8.0, 9.0]], Matrix).

	test(linear_algebra_lower_triangular_part_3, deterministic(Matrix == [[1.0, 2.0, 0.0], [4.0, 5.0, 6.0], [7.0, 8.0, 9.0]])) :-
		linear_algebra::lower_triangular_part([[1.0, 2.0, 3.0], [4.0, 5.0, 6.0], [7.0, 8.0, 9.0]], 1, Matrix).

	test(linear_algebra_solve_linear_system_3, deterministic((X =~= 1.0, Y =~= 2.0))) :-
		linear_algebra::solve_linear_system([[2.0, 1.0], [1.0, 3.0]], [4.0, 7.0], [X, Y]).

	test(linear_algebra_solve_linear_system_3_singular, error(evaluation_error(zero_divisor))) :-
		linear_algebra::solve_linear_system([[1.0, 2.0], [2.0, 4.0]], [3.0, 6.0], _).

	test(linear_algebra_solve_linear_systems_3, deterministic(Solutions =~= [[1.0, 0.2], [2.0, 1.6]])) :-
		linear_algebra::solve_linear_systems([[2.0, 1.0], [1.0, 3.0]], [[4.0, 2.0], [7.0, 5.0]], Solutions).

	test(linear_algebra_determinant_2, deterministic(Determinant =~= 5.0)) :-
		linear_algebra::determinant([[2.0, 1.0], [1.0, 3.0]], Determinant).

	test(linear_algebra_determinant_2_singular, deterministic(Determinant == 0.0)) :-
		linear_algebra::determinant([[1.0, 2.0], [2.0, 4.0]], Determinant).

	test(linear_algebra_inverse_matrix_2, deterministic((A11 =~= 0.6, A12 =~= -0.2, A21 =~= -0.2, A22 =~= 0.4))) :-
		linear_algebra::inverse_matrix([[2.0, 1.0], [1.0, 3.0]], Inverse),
		linear_algebra::matrix_value(Inverse, 1, 1, A11),
		linear_algebra::matrix_value(Inverse, 1, 2, A12),
		linear_algebra::matrix_value(Inverse, 2, 1, A21),
		linear_algebra::matrix_value(Inverse, 2, 2, A22).

	test(linear_algebra_qr_decomposition_3, deterministic) :-
		Scale is sqrt(0.5),
		NegativeScale is -Scale,
		Norm is sqrt(2.0),
		linear_algebra::qr_decomposition([[1.0, 1.0], [1.0, -1.0]], Orthogonal, UpperTriangular),
		Orthogonal =~= [[Scale, Scale], [Scale, NegativeScale]],
		UpperTriangular =~= [[Norm, 0.0], [0.0, Norm]].

	test(linear_algebra_least_squares_3, deterministic(Solution =~= [1.0, 2.0])) :-
		linear_algebra::least_squares([[1.0, 0.0], [1.0, 1.0], [1.0, 2.0]], [1.0, 3.0, 5.0], Solution).

	test(linear_algebra_least_squares_3_underdetermined, deterministic(Solution == [2.0, 3.0, 0.0])) :-
		linear_algebra::least_squares([[1.0, 0.0, 0.0], [0.0, 1.0, 0.0]], [2.0, 3.0], Solution).

	test(linear_algebra_matrix_rank_2, deterministic(Rank == 1)) :-
		linear_algebra::matrix_rank([[1.0, 2.0], [2.0, 4.0], [3.0, 6.0]], Rank).

	test(linear_algebra_matrix_rank_3, deterministic(Rank == 2)) :-
		linear_algebra::matrix_rank([[1.0, 0.0], [0.0, 1.0e-13]], 1.0e-14, Rank).

	test(linear_algebra_matrix_rank_3_negative_tolerance, error(domain_error(non_negative_number, -1.0))) :-
		linear_algebra::matrix_rank([[1.0, 0.0], [0.0, 1.0]], -1.0, _).

	test(linear_algebra_symmetric_eigen_3, deterministic((FirstValue =~= 3.0, SecondValue =~= 1.0, V11 =~= Scale, V12 =~= Scale, V21 =~= Scale, V22 =~= NegativeScale))) :-
		Scale is sqrt(0.5),
		NegativeScale is -Scale,
		linear_algebra::symmetric_eigen([[2.0, 1.0], [1.0, 2.0]], [FirstVector, SecondVector], [FirstValue, SecondValue]),
		FirstVector = [V11, V12],
		SecondVector = [V21, V22].

	test(linear_algebra_symmetric_eigen_3_indefinite, deterministic((FirstValue =~= 1.0, SecondValue =~= -1.0))) :-
		linear_algebra::symmetric_eigen([[0.0, 1.0], [1.0, 0.0]], _Eigenvectors, [FirstValue, SecondValue]).

	test(linear_algebra_symmetric_eigen_4_negative_tolerance, error(domain_error(non_negative_number, -1.0))) :-
		linear_algebra::symmetric_eigen([[1.0, 0.0], [0.0, 1.0]], -1.0, _, _).

	test(linear_algebra_symmetric_eigen_5, deterministic((FirstVector == [1.0, 0.0], SecondVector == [0.0, 1.0], FirstValue == 3.0, SecondValue == 1.0))) :-
		linear_algebra::symmetric_eigen([[3.0, 0.0], [0.0, 1.0]], 1.0e-12, 1, [FirstVector, SecondVector], [FirstValue, SecondValue]).

	test(linear_algebra_symmetric_eigen_5_invalid_maximum_iterations, error(domain_error(positive_integer, 0))) :-
		linear_algebra::symmetric_eigen([[1.0, 0.0], [0.0, 1.0]], 1.0e-12, 0, _, _).

	test(linear_algebra_pseudo_inverse_2, deterministic(PseudoInverse == [[1.0, 0.0], [0.0, 1.0], [0.0, 0.0]])) :-
		linear_algebra::pseudo_inverse([[1.0, 0.0, 0.0], [0.0, 1.0, 0.0]], PseudoInverse).

	test(linear_algebra_pseudo_inverse_3_negative_tolerance, error(domain_error(non_negative_number, -1.0))) :-
		linear_algebra::pseudo_inverse([[1.0, 0.0], [0.0, 1.0]], -1.0, _).

	test(linear_algebra_null_space_2, deterministic(Basis =~= [[0.0, 0.0, 1.0]])) :-
		linear_algebra::null_space([[1.0, 0.0, 0.0], [0.0, 1.0, 0.0]], Basis).

	test(linear_algebra_null_space_2_full_rank, deterministic(Basis == [])) :-
		linear_algebra::null_space([[1.0, 0.0], [0.0, 1.0]], Basis).

	test(linear_algebra_null_space_3_negative_tolerance, error(domain_error(non_negative_number, -1.0))) :-
		linear_algebra::null_space([[1.0, 0.0], [0.0, 1.0]], -1.0, _).

	test(linear_algebra_matrix_matrix_product_3, deterministic(Product == [[19.0, 22.0], [43.0, 50.0]])) :-
		linear_algebra::matrix_matrix_product([[1.0, 2.0], [3.0, 4.0]], [[5.0, 6.0], [7.0, 8.0]], Product).

	test(linear_algebra_gram_matrix_2, deterministic(GramMatrix == [[5.0, 11.0], [11.0, 25.0]])) :-
		linear_algebra::gram_matrix([[1.0, 2.0], [3.0, 4.0]], GramMatrix).

	test(linear_algebra_gram_matrix_2_empty, deterministic(GramMatrix == [])) :-
		linear_algebra::gram_matrix([], GramMatrix).

	test(linear_algebra_gram_matrix_2_one_empty_row, deterministic(GramMatrix == [[0.0]])) :-
		linear_algebra::gram_matrix([[]], GramMatrix).

	test(linear_algebra_gram_matrix_2_empty_rows, deterministic(GramMatrix == [[0.0, 0.0], [0.0, 0.0]])) :-
		linear_algebra::gram_matrix([[], []], GramMatrix).

	test(linear_algebra_gram_matrix_2_malformed_empty_rows, fail) :-
		linear_algebra::gram_matrix([[], [1.0]], _).

	test(linear_algebra_gram_matrix_2_malformed_empty_rows_reverse, fail) :-
		linear_algebra::gram_matrix([[1.0], []], _).

	test(linear_algebra_matrix_row_means_2, deterministic(Means == [1.5, 3.5])) :-
		linear_algebra::matrix_row_means([[1.0, 2.0], [3.0, 4.0]], Means).

	test(linear_algebra_matrix_column_means_2, deterministic(Means == [2.0, 3.0])) :-
		linear_algebra::matrix_column_means([[1.0, 2.0], [3.0, 4.0]], Means).

	test(linear_algebra_center_gram_matrix_4, deterministic((CenteredGramMatrix == [[0.5, -0.5], [-0.5, 0.5]], RowMeans == [1.5, 3.5], TotalMean == 2.5))) :-
		linear_algebra::center_gram_matrix([[1.0, 2.0], [2.0, 5.0]], CenteredGramMatrix, RowMeans, TotalMean).

	test(linear_algebra_center_gram_vector_4, deterministic(CenteredGramVector == [-1.0, 1.0])) :-
		linear_algebra::center_gram_vector([3.0, 7.0], [1.5, 3.5], 2.5, CenteredGramVector).

	test(linear_algebra_frobenius_norm_2, deterministic(Norm =~= 5.477225575051661)) :-
		linear_algebra::frobenius_norm([[1.0, 2.0], [3.0, 4.0]], Norm).

	test(linear_algebra_solve_lower_triangular_matrix_3, deterministic(Solution == [[1.0, 2.0], [2.0, 5.0]])) :-
		linear_algebra::solve_lower_triangular_matrix([[2.0, 0.0], [3.0, 1.0]], [[2.0, 4.0], [5.0, 11.0]], Solution).

	test(linear_algebra_solve_upper_triangular_3, deterministic((X =~= 1.5, Y =~= 2.0))) :-
		linear_algebra::solve_upper_triangular([[2.0, 1.0], [0.0, 3.0]], [5.0, 6.0], [X, Y]).

	test(linear_algebra_solve_upper_triangular_matrix_3, deterministic(Solution == [[1.5, 2.0], [2.0, 3.0]])) :-
		linear_algebra::solve_upper_triangular_matrix([[2.0, 1.0], [0.0, 3.0]], [[5.0, 7.0], [6.0, 9.0]], Solution).

	test(linear_algebra_backward_substitution_3, deterministic((X =~= 1.0, Y =~= 2.0))) :-
		linear_algebra::backward_substitution([[2.0, 0.0], [1.0, 1.0]], [4.0, 2.0], [X, Y]).

	test(linear_algebra_covariance_matrix_2, deterministic((Covariance11 =~= 10.0, Covariance12 =~= 10.0, Covariance22 =~= 10.0))) :-
		linear_algebra::covariance_matrix([[1.0, 1.0], [3.0, 3.0]], CovarianceMatrix),
		linear_algebra::matrix_value(CovarianceMatrix, 1, 1, Covariance11),
		linear_algebra::matrix_value(CovarianceMatrix, 1, 2, Covariance12),
		linear_algebra::matrix_value(CovarianceMatrix, 2, 2, Covariance22).

	test(linear_algebra_cholesky_update_3_01, deterministic(Updated =~= Expected)) :-
		linear_algebra::cholesky_decomposition([[4.0, 2.0, 0.6], [2.0, 5.0, 1.0], [0.6, 1.0, 3.0]], Factor),
		linear_algebra::cholesky_update(Factor, [1.0, -2.0, 0.5], Updated),
		linear_algebra::cholesky_decomposition([[5.0, 0.0, 1.1], [0.0, 9.0, 0.0], [1.1, 0.0, 3.25]], Expected).

	test(linear_algebra_cholesky_update_3_02, deterministic(Updated =~= Expected)) :-
		linear_algebra::cholesky_update([[2.0]], [3.0], Updated),
		Expected = [[3.605551275463989]].

	test(linear_algebra_cholesky_update_3_03, deterministic(Updated =~= Expected)) :-
		linear_algebra::cholesky_update([[1.0, 0.0], [0.0, 1.0]], [0.0, 0.0], Updated),
		Expected = [[1.0, 0.0], [0.0, 1.0]].

	test(linear_algebra_cholesky_update_3_04, false) :-
		linear_algebra::cholesky_update([[1.0, 0.0], [0.0, 1.0]], [1.0], _).

	test(linear_algebra_cholesky_downdate_3_01, deterministic(Downdated =~= Expected)) :-
		linear_algebra::cholesky_decomposition([[5.0, 0.0, 1.1], [0.0, 9.0, 0.0], [1.1, 0.0, 3.25]], Factor),
		linear_algebra::cholesky_downdate(Factor, [1.0, 0.0, 0.5], Downdated),
		linear_algebra::cholesky_decomposition([[4.0, 0.0, 0.6], [0.0, 9.0, 0.0], [0.6, 0.0, 3.0]], Expected).

	test(linear_algebra_cholesky_downdate_3_02, deterministic(Restored =~= Factor)) :-
		linear_algebra::cholesky_decomposition([[4.0, 2.0, 0.6], [2.0, 5.0, 1.0], [0.6, 1.0, 3.0]], Factor),
		linear_algebra::cholesky_update(Factor, [1.0, -2.0, 0.5], Updated),
		linear_algebra::cholesky_downdate(Updated, [1.0, -2.0, 0.5], Restored).

	test(linear_algebra_cholesky_downdate_3_03, error(domain_error(positive_definite_downdate, [2.0]))) :-
		linear_algebra::cholesky_downdate([[1.0]], [2.0], _).

	test(linear_algebra_cholesky_downdate_3_04, error(domain_error(positive_definite_downdate, [1.0, 0.0]))) :-
		linear_algebra::cholesky_downdate([[1.0, 0.0], [0.0, 1.0]], [1.0, 0.0], _).

	test(linear_algebra_cholesky_downdate_3_05, false) :-
		linear_algebra::cholesky_downdate([[1.0, 0.0], [0.0, 1.0]], [0.1], _).

	test(linear_algebra_solve_cholesky_3, deterministic((X =~= 1.0, Y =~= 2.0))) :-
		linear_algebra::cholesky_decomposition([[4.0, 2.0], [2.0, 2.0]], CholeskyFactor),
		linear_algebra::solve_cholesky(CholeskyFactor, [8.0, 6.0], [X, Y]).

	test(linear_algebra_partial_diagonal, deterministic(Values =~= [3.0, 1.0])) :-
		linear_algebra::symmetric_eigen_partial([[3.0, 0.0], [0.0, 1.0]], 2, 1.0e-10, 100, _, Values, Diagnostics),
		list::memberchk(convergence(tolerance), Diagnostics).

	test(linear_algebra_partial_indefinite, deterministic(Values =~= [-4.0])) :-
		linear_algebra::symmetric_eigen_partial([[1.0, 0.0], [0.0, -4.0]], 1, 1.0e-10, 100, _, Values, Diagnostics),
		list::memberchk(convergence(tolerance), Diagnostics).

	test(linear_algebra_partial_single_nondiagonal, deterministic) :-
		linear_algebra::symmetric_eigen_partial([[2.0, 1.0], [1.0, 2.0]], 1, 1.0e-10, 100, [Vector], [Value], Diagnostics),
		Expected is sqrt(0.5),
		assertion(Value =~= 3.0),
		assertion(Vector =~= [Expected, Expected]),
		list::memberchk(convergence(tolerance), Diagnostics),
		list::memberchk(maximum_residual(Residual), Diagnostics),
		Residual =< 3.0e-10.

	test(linear_algebra_partial_zero_count, deterministic((Vectors == [], Values == []))) :-
		linear_algebra::symmetric_eigen_partial([], 0, 0.0, 1, Vectors, Values, _).

	test(linear_algebra_partial_repeated, deterministic(Values =~= [1.0, 1.0])) :-
		linear_algebra::symmetric_eigen_partial([[1.0, 0.0], [0.0, 1.0]], 2, 1.0e-10, 100, _, Values, Diagnostics),
		list::memberchk(convergence(tolerance), Diagnostics).

	test(linear_algebra_partial_null, deterministic(Values =~= [0.0, 0.0])) :-
		linear_algebra::symmetric_eigen_partial([[0.0, 0.0], [0.0, 0.0]], 2, 1.0e-10, 10, _, Values, Diagnostics),
		list::memberchk(convergence(tolerance), Diagnostics).

	test(linear_algebra_partial_nonconvergence, deterministic) :-
		linear_algebra::symmetric_eigen_partial([[2.0, 1.0], [1.0, 3.0]], 1, 1.0e-12, 1, _, _, Diagnostics),
		list::memberchk(convergence(maximum_iterations), Diagnostics),
		list::memberchk(component_iterations([1]), Diagnostics).

	test(linear_algebra_partial_residuals, deterministic) :-
		linear_algebra::symmetric_eigen_partial([[2.0, 1.0], [1.0, 3.0]], 2, 1.0e-10, 100, Vectors, Values, Diagnostics),
		list::memberchk(convergence(tolerance), Diagnostics),
		list::memberchk(maximum_residual(Residual), Diagnostics),
		Residual =< 4.0e-10,
		linear_algebra::symmetric_eigen_partial([[2.0, 1.0], [1.0, 3.0]], 2, 1.0e-10, 100, Vectors, Values, Diagnostics).

	test(linear_algebra_partial_projected_null, deterministic(Value =~= 0.0)) :-
		linear_algebra<<partial_iterate([[0.0, 1.0], [1.0, 0.0]], [[1.0, 0.0]], 0.0, 1, 0, [0.0, 1.0], Value, _, _).

	test(linear_algebra_partial_rank_deficient, deterministic(Values =~= [2.0, 0.0])) :-
		linear_algebra::symmetric_eigen_partial([[2.0, 0.0], [0.0, 0.0]], 2, 1.0e-10, 100, _, Values, Diagnostics),
		list::memberchk(convergence(tolerance), Diagnostics).

	test(linear_algebra_partial_equal_magnitude, deterministic(Values =~= [1.0, -1.0])) :-
		linear_algebra::symmetric_eigen_partial([[0.0, 1.0], [1.0, 0.0]], 2, 1.0e-10, 100, _, Values, Diagnostics),
		list::memberchk(convergence(tolerance), Diagnostics).

	test(linear_algebra_partial_exact_tolerance, deterministic(Values =~= [2.0])) :-
		linear_algebra::symmetric_eigen_partial([[2.0]], 1, 0.0, 1, _, Values, Diagnostics),
		list::memberchk(convergence(tolerance), Diagnostics).

	test(linear_algebra_partial_budget_type, error(type_error(integer, x))) :-
		linear_algebra::symmetric_eigen_partial([[1.0]], 1, 1.0e-8, x, _, _, _).

	test(linear_algebra_partial_budget_variable, error(instantiation_error)) :-
		linear_algebra::symmetric_eigen_partial([[1.0]], 1, 1.0e-8, _, _, _, _).

	test(linear_algebra_partial_tolerance_type, error(type_error(number, x))) :-
		linear_algebra::symmetric_eigen_partial([[1.0]], 1, x, 1, _, _, _).

	test(linear_algebra_partial_tolerance_variable, error(instantiation_error)) :-
		linear_algebra::symmetric_eigen_partial([[1.0]], 1, _, 1, _, _, _).

	test(linear_algebra_partial_count_bounds, error(domain_error(component_count(0, 1), 2))) :-
		linear_algebra::symmetric_eigen_partial([[1.0]], 2, 1.0e-8, 1, _, _, _).

	test(linear_algebra_partial_negative_count, error(domain_error(non_negative_integer, -1))) :-
		linear_algebra::symmetric_eigen_partial([[1.0]], -1, 1.0e-8, 1, _, _, _).

	test(linear_algebra_partial_count_type, error(type_error(integer, x))) :-
		linear_algebra::symmetric_eigen_partial([[1.0]], x, 1.0e-8, 1, _, _, _).

	test(linear_algebra_partial_count_variable, error(instantiation_error)) :-
		linear_algebra::symmetric_eigen_partial([[1.0]], _, 1.0e-8, 1, _, _, _).

	test(linear_algebra_partial_budget, error(domain_error(positive_integer, 0))) :-
		linear_algebra::symmetric_eigen_partial([[1.0]], 1, 1.0e-8, 0, _, _, _).

	test(linear_algebra_partial_tolerance, error(domain_error(non_negative_number, -1.0))) :-
		linear_algebra::symmetric_eigen_partial([[1.0]], 1, -1.0, 1, _, _, _).

	test(linear_algebra_partial_nonsymmetric, error(domain_error(symmetric_matrix, _))) :-
		linear_algebra::symmetric_eigen_partial([[1.0, 2.0], [0.0, 1.0]], 1, 1.0e-8, 10, _, _, _).

	test(linear_algebra_partial_nonsquare, error(domain_error(square_matrix, _))) :-
		linear_algebra::symmetric_eigen_partial([[1.0, 2.0]], 1, 1.0e-8, 10, _, _, _).

:- end_object.
