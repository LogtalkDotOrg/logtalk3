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


:- initialization(logtalk_load([kem_protocol, signature_protocol], [optimize(on)])).

:- if(current_prolog_flag(bounded, false)).

	:- initialization((
		logtalk_load(basic_types(loader)),
		logtalk_load(byte_order(loader)),
		logtalk_load(base64(loader)),
		logtalk_load(block_ciphers(loader)),
		logtalk_load(der(loader)),
		logtalk_load(grammars(loader)),
		logtalk_load(pem(loader)),
		logtalk_load(x509(loader)),
		logtalk_load(hmac(loader)),
		logtalk_load(os(loader)),
		logtalk_load(random(loader)),
		logtalk_load(secure_random(loader)),
		logtalk_load(crypto_random, [optimize(on)]),
		logtalk_load(crypto, [optimize(on), complements(restrict)]),
		logtalk_load(xchacha20_poly1305, [optimize(on)]),
		logtalk_load(crypto_ed25519, [optimize(on)]),
		logtalk_load(ed25519, [optimize(on)]),
		logtalk_load(crypto_mldsa65, [optimize(on)]),
		logtalk_load(mldsa65, [optimize(on)]),
		logtalk_load(crypto_mldsa65_ed25519, [optimize(on)]),
		logtalk_load(mldsa65_ed25519, [optimize(on)]),
		logtalk_load(x25519, [optimize(on)]),
		logtalk_load(crypto_mlkem768, [optimize(on)]),
		logtalk_load(crypto_xwing, [optimize(on)]),
		logtalk_load(mlkem768, [optimize(on)]),
		logtalk_load(xwing, [optimize(on)]),
		logtalk_load(crypto_key_der, [optimize(on)]),
		logtalk_load(crypto_key_pem, [optimize(on)]),
		logtalk_load(crypto_key_pbes2, [optimize(on)]),
		logtalk_load(crypto_x509, [optimize(on)]),
		logtalk_load(crypto_pkcs10, [optimize(on)]),
		logtalk_load(crypto_x509_validation, [optimize(on)]),
		logtalk_load(crypto_x509_issuance, [optimize(on)]),
		logtalk_load(crypto_x509_crl, [optimize(on)]),
		logtalk_load(authenticated_channel, [optimize(on)]),
		logtalk_load(authenticated_channel_binary, [optimize(on)])
	)).

:- else.

	:- initialization((
		logtalk_load(basic_types(loader)),
		logtalk_load(byte_order(loader)),
		logtalk_load(base64(loader)),
		logtalk_load(hmac(loader)),
		logtalk_load(os(loader)),
		logtalk_load(random(loader)),
		logtalk_load(secure_random(loader)),
		logtalk_load(crypto_random, [optimize(on)]),
		logtalk_load(crypto, [optimize(on)])
	)).

:- endif.
