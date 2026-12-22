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


:- if(current_prolog_flag(bounded, false)).

	:- initialization((
		logtalk_load(basic_types(loader)),
		logtalk_load(byte_order(loader)),
		logtalk_load([
			hash_protocol,
			hash_digest_protocol,
			hash_state_protocol,
			hash_xof_protocol,
			hash_common_32,
			hash_common_64,
			hash_32,
			hash_sha_32,
			hash_64
		], [
			optimize(on)
		])
	)).

:- else.

	:- initialization((
		logtalk_load(basic_types(loader)),
		logtalk_load(byte_order(loader)),
		logtalk_load([
			hash_protocol,
			hash_digest_protocol,
			hash_state_protocol,
			hash_xof_protocol,
			hash_common_32,
			hash_32
		], [
			optimize(on)
		])
	)).

	:- if((current_prolog_flag(max_integer, Maximum), Maximum >= 0x7FFFFFFFF)).
		:- initialization(logtalk_load([hash_sha_32, hash_sha_64_bounded], [optimize(on)])).
	:- endif.

:- endif.
