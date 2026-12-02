________________________________________________________________________

This file is part of Logtalk <https://logtalk.org/>
SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
SPDX-License-Identifier: Apache-2.0

Licensed under the Apache License, Version 2.0 (the "License");
you may not use this file except in compliance with the License.
You may obtain a copy of the License at

    http://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License.
________________________________________________________________________


`linear_algebra`
================

This library provides predicates for numeric vectors and matrices, including
vector construction and scaling, general vector norms, matrix construction and transformation,
matrix-matrix products, row Gram matrices and Gram-centering helpers, offset diagonal helpers,
triangular-part extraction, diagonal shifts, lower- and upper-triangular matrix solves,
direct row and column lookup, tolerance-aware vector normalization and sign stabilization,
generic dense square-system solves, determinants, matrix inversion,
thin QR decomposition, QR-backed least-squares solving, tolerance-aware rank estimation,
real symmetric eigendecomposition, pseudo-inverse and null-space helpers,
covariance helpers, Cholesky-based linear solves, and rank-one Cholesky
updates and downdates.

Vectors are represented as lists of numbers. Matrices are represented as lists
of row lists, where each row is a numeric vector.


Empty vector semantics
----------------------

The `linear_algebra` library treats the empty list as a valid zero-dimensional
vector. Consequently, the dot product and all supported norms of an empty
vector return the floating-point identity `0.0`. These semantics also apply to
derived operations such as vector normalization, difference norms, zero-width
matrix-vector products, and Gram matrices of zero-width rows.

This differs intentionally from the `numberlist` library, whose
`scalar_product/3` and norm predicates fail for empty lists. Those predicates
preserve an integer or floating-point result according to their input element
types, but an empty list provides no element type from which to choose the
result representation. For non-empty vectors, `linear_algebra` delegates to
`numberlist` and preserves its result-type semantics.

Predicates whose result inherently requires an observation or an index, such
as `matrix_row_means/2`, Gram centering predicates, and `vector_value/3`, still
require non-empty input where applicable.

Predicates that index into vectors or matrices use one-based indices. Matrix
access predicates use one-based row and column indices.

Square-system predicates include `solve_linear_system/3`,
`solve_linear_systems/3`, `determinant/2`, and `inverse_matrix/2`.
Rectangular-system predicates include `qr_decomposition/3` and
`least_squares/3`, `pseudo_inverse/2-3`, and `null_space/2-3`.
Row-matrix structural predicates include `gram_matrix/2`,
`matrix_row_means/2`, `matrix_column_means/2`, `center_gram_matrix/4`, and
`center_gram_vector/4`.
Diagonal and triangular helpers include `matrix_diagonal/2-3`,
`diagonal_matrix/2-4`, `upper_triangular_part/2-3`, and
`lower_triangular_part/2-3`.
Norm helpers include `vector_norm/3` and `frobenius_norm/2`.
Real symmetric spectral predicates include `symmetric_eigen/3-5`.
Tolerance-sensitive numerical predicates include
`normalize_vector/2-3`, `first_significant_component/2-3`,
`stabilize_vector_sign/2-3`, `matrix_rank/2-3`,
	`symmetric_eigen/3-5`, `pseudo_inverse/2-3`, and `null_space/2-3`.

The `symmetric_eigen/5` predicate can be used when callers need to control
the power-iteration budget explicitly instead of relying on the default
iteration bound.

The `symmetric_eigen_partial/7` predicate computes a requested number of
largest-magnitude eigenpairs, returned in descending algebraic order. The
count ranges from zero to the matrix dimension. Largest magnitude is not
largest algebraic value for an indefinite matrix. Existing full-spectrum
predicates retain their interfaces and behavior.

The returned diagnostics contain `convergence/1`, `component_iterations/1`,
`component_residuals/1`, `maximum_residual/1`, and `orthogonality_error/1`.
Residuals are measured against the original matrix and compared with tolerance
times the greater of one and the matrix infinity norm. Orthogonality error
includes squared unit-norm error and pairwise inner products. Component
iteration counts describe selected candidates and never exceed the budget;
other initial candidates also consume work. Completing the requested count
does not imply convergence. A zero tolerance requires exact residuals and
orthogonality. Exhaustion returns diagnostics rather than raising an error.


API documentation
-----------------

Open the [../../apis/library_index.html#linear-algebra](../../apis/library_index.html#linear-algebra)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(linear_algebra(loader)).


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(linear_algebra(tester)).
