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


	hs256_key('0123456789abcdef0123456789abcdef').

	hs256_wrong_key('abcdef0123456789abcdef0123456789').

	hs256_oct_key('MDEyMzQ1Njc4OWFiY2RlZjAxMjM0NTY3ODlhYmNkZWY').

	hs256_token_from_json(HeaderJSON, ClaimsJSON, Key, Token) :-
		atom_codes(HeaderJSON, HeaderCodes),
		base64url_no_padding::generate(codes(HeaderSegmentCodes), HeaderCodes),
		atom_codes(HeaderSegment, HeaderSegmentCodes),
		atom_codes(ClaimsJSON, ClaimsCodes),
		base64url_no_padding::generate(codes(ClaimsSegmentCodes), ClaimsCodes),
		atom_codes(ClaimsSegment, ClaimsSegmentCodes),
		atomic_list_concat([HeaderSegment, ClaimsSegment], '.', SigningInput),
		atom_codes(Key, KeyBytes),
		atom_codes(SigningInput, MessageBytes),
		hmac::digest(sha256, KeyBytes, MessageBytes, Signature),
		base64url_no_padding::generate(codes(SignatureSegmentCodes), Signature),
		atom_codes(SignatureSegment, SignatureSegmentCodes),
		atomic_list_concat([SigningInput, SignatureSegment], '.', Token).
