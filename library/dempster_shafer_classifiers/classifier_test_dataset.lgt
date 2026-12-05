%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(classifier_test_dataset,
	implements(dataset_protocol)).

	attribute_values(x, continuous).
	attribute_values(y, continuous).

	class(species).

	class_values([alpha, beta]).

	example(1, alpha, [x-0.0, y-0.0]).
	example(2, alpha, [x-0.1, y-0.0]).
	example(3, beta,  [x-9.9, y-10.0]).
	example(4, beta,  [x-10.0, y-10.0]).

:- end_object.
