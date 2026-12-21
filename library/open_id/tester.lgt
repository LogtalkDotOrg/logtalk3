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


:- if((
	current_logtalk_flag(sockets, supported),
	current_prolog_flag(bounded, false)
)).

	:- initialization((
		set_logtalk_flag(events, allow),
		logtalk_load(basic_types(loader)),
		logtalk_load(base64(loader)),
		logtalk_load(crypto(loader)),
		logtalk_load(hashes(loader)),
		logtalk_load(http_client(loader)),
		logtalk_load(jwt(loader)),
		logtalk_load(json(loader)),
		logtalk_load(options(loader)),
		logtalk_load(process(loader)),
		logtalk_load(url(loader)),
		logtalk_load([
			open_id_helpers,
			open_id_discovery,
			open_id_pkce,
			open_id_logout,
			open_id_response,
			open_id_client,
			open_id_jwks,
			open_id_der,
			open_id_openssl,
			open_id_jwt,
			open_id_jwks_cache,
			open_id
		], [
			debug(on),
			source_data(on)
		]),
		logtalk_load(test_objects),
		logtalk_load(lgtunit(loader)),
		logtalk_load([tests, tests_representation], [hook(lgtunit)]),
		lgtunit::run_test_sets([tests, tests(atom), tests(chars), tests(codes)])
	)).

:- else.

	:- initialization((write('(not applicable)'), nl)).

:- endif.
