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


:- object(tests_w3c,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-17,
		comment is 'W3C JSON-LD expansion, compaction, flattening, and framing tests.'
	]).

	:- uses(list, [
		length/2, member/2
	]).

	test(json_ld_w3c_expansion, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		suite(expand, 371, 18).

	test(json_ld_w3c_compaction, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		suite(compact, 234, 13).

	test(json_ld_w3c_flattening, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		suite(flatten, 55, 3).

	test(json_ld_w3c_framing, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		suite(frame, 73, 19).

	suite(Suite, ExpectedPassed, ExpectedSkipped) :-
		json_ld_w3c::run(Suite, Results),
		findall(Id-Reason, member(Id-fail(Reason), Results), Failures),
		findall(Id, member(Id-pass, Results), Passes),
		findall(Id, member(Id-skip(processing_mode('1.0')), Results), Skips),
		length(Passes, Passed),
		length(Skips, Skipped),
		^^assertion(Failures == []),
		^^assertion(Passed == ExpectedPassed),
		^^assertion(Skipped == ExpectedSkipped).

:- end_object.
