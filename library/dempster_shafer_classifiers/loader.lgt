%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- initialization((
	logtalk_load(dempster_shafer(loader)),
	logtalk_load(classification_protocols(loader)),
	logtalk_load(knn_classifier(loader)),
	logtalk_load(evidential_classifier_protocol, [optimize(on)]),
	logtalk_load(evidential_knn_classifier, [
		optimize(on)
	])
)).
