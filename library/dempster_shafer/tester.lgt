%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- initialization((
	set_logtalk_flag(report, warnings),
	logtalk_load(types(loader)),
	logtalk_load(options(loader)),
	logtalk_load(sets(loader)),
	logtalk_load(dictionaries(loader)),
	logtalk_load(dempster_shafer_protocols(loader)),
	logtalk_load([
		dempster_shafer,
		dempster_rule,
		conjunctive_rule,
		disjunctive_rule,
		yager_rule,
		dubois_prade_rule,
		weighted_evidence_common,
		joussel_distance,
		deng_rule,
		zhang_rule,
		murphy_averaging,
		pignistic_decision_rule,
		plausibility_decision_rule,
		hurwicz_decision_rule,
		interval_dominance_decision_rule
	], [
		source_data(on),
		debug(on)
	]),
	logtalk_load(lgtunit(loader)),
	logtalk_load(tests, [hook(lgtunit)]),
	tests::run
)).
