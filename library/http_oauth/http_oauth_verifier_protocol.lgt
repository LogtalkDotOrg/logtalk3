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


:- protocol(http_oauth_verifier_protocol).

	:- info([
		version is 1:0:1,
		author is 'Paulo Moura',
		date is 2026-12-20,
		comment is 'Protocol for OAuth access-token verifier objects.'
	]).

	:- public(verify/3).
	:- mode(verify(++atom, ++atom, -compound), zero_or_one_or_error).
	:- info(verify/3, [
		comment is 'Verifies an access token for the expected protected-resource identifier and returns normalized token information. Fails for invalid, inactive, or wrong-audience tokens.',
		argnames is ['Token', 'ProtectedResource', 'TokenInfo'],
		exceptions is [
			'The verifier uses chunked transfer encoding with HTTP/1.0 for OAuth token introspection' - consistency_error(http_request_framing, version(http(1,0)), transfer_encoding([chunked])),
			'The verifier requests ``verify_peer(true)`` on a process-backed TCP connection for OAuth token introspection' - consistency_error(http_process_transport_connection_options, connection_transport(tcp), verify_peer(true))
		]
	]).

:- end_protocol.
