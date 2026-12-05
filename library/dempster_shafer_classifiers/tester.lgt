%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- initialization((
	set_logtalk_flag(report, warnings),
	logtalk_load(dempster_shafer(loader)),
	logtalk_load(classification_protocols(loader)),
	logtalk_load(knn_classifier(loader)),
	logtalk_load(evidential_classifier_protocol, [
		source_data(on),
		debug(on)
	]),
	logtalk_load(evidential_knn_classifier, [
		source_data(on),
		debug(on)
	]),
	logtalk_load(lgtunit(loader)),
	logtalk_load(classifier_test_dataset),
	logtalk_load(tests, [hook(lgtunit)]),
	tests::run
)).
