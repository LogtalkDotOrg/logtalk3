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
	current_prolog_flag(bounded, false)
)).

	:- initialization((
		logtalk_load(base64(loader)),
		logtalk_load(character_sets(loader)),
		logtalk_load(crypto(loader)),
		logtalk_load(der(loader)),
		logtalk_load(hashes(loader)),
		logtalk_load(hmac(loader)),
		logtalk_load(json(loader)),
		logtalk_load(options(loader)),
		logtalk_load(os(loader)),
		logtalk_load(strings(loader)),
		logtalk_load([
			jwt_json,
			jwt_helpers,
			jwt_compact,
			jwt_jwa,
			jwt_claims,
			jwt_der_encoder,
			jwt_der,
			jwt_openssl,
			jwt_jwk,
			jwt_jwks,
			jwt_jws,
			jwt
		], [
			optimize(on)
		])
	)).

:- else.

	:- initialization((write('(jwt library not available for your backend Prolog compiler)'), nl)).

:- endif.
