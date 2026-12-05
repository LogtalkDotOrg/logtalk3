%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- initialization((
	logtalk_load(options(loader)),
	logtalk_load([
		mass_function_protocol,
		combination_rule_protocol,
		decision_rule_protocol,
		partial_decision_rule_protocol,
		evidence_distance_protocol,
		combination_rule_common,
		decision_rule_common
	], [
		optimize(on)
	])
)).
