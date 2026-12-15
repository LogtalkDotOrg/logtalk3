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
		set_logtalk_flag(report, warnings),
		logtalk_load(basic_types(loader)),
		logtalk_load(base64(loader)),
		logtalk_load(crypto(loader)),
		logtalk_load(options(loader)),
		logtalk_load(reader(loader)),
		logtalk_load(hashes(loader)),
		logtalk_load(json(loader)),
		logtalk_load(term_io(loader)),
		logtalk_load(http_client(loader)),
		logtalk_load(http_server_core(loader)),
		logtalk_load(http_websocket_messages(loader)),
		logtalk_load(http_websocket_session(loader)),
		logtalk_load(http_websocket_service(loader)),
		logtalk_load([http_websocket, test_objects], [debug(on), source_data(on)]),
		logtalk_load(lgtunit(loader)),
		logtalk_load(tests, [hook(lgtunit)]),
		lgtunit::run_test_sets([
			tests(http_socket_transport),
			tests(http_process_transport)
		])
	)).

:- else.

	:- initialization((
		write('(not applicable)'), nl
	)).

:- endif.
