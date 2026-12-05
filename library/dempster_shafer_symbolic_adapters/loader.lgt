%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- initialization((
	logtalk_load(dempster_shafer(loader)),
	logtalk_load(sets(loader)),
	logtalk_load(atms(loader)),
	logtalk_load(problog(loader)),
	logtalk_load(sat(loader)),
	logtalk_load(wmc(loader)),
	logtalk_load([
		dempster_shafer_atms_adapter,
		dempster_shafer_sat_adapter,
		dempster_shafer_wmc_adapter,
		dempster_shafer_problog_adapter
	], [
		optimize(on)
	])
)).
