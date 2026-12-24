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


:- object(authenticated_channel_binary_tests,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-22,
		comment is 'Authenticated channel binary framing and input validation tests.'
	]).

	cover(authenticated_channel_binary).

	:- uses(crypto, [
		authenticated_channel_encode/2, authenticated_channel_decode/2,
		authenticated_channel_decode/3, authenticated_channel_frame_size/2
	]).

	% distinct field values and literal headers check offsets independently
	% of both the encoder and the decoder
	test(channel_binary_v1_handshake, deterministic) :-
		fill(32, 1, Identity),
		fill(32, 2, Public),
		fill(64, 3, Signature),
		list::append([Identity,Public,Signature], Body),
		frame(authenticated_channel_offer(1,Identity,Public,Signature), [76,67,1,1,0,0,0,128| Body]),
		frame(authenticated_channel_response(1,Identity,Public,Signature), [76,67,1,2,0,0,0,128| Body]).

	test(channel_binary_v2_handshake, deterministic) :-
		fill(32, 1, Identity),
		fill(1216, 2, Public),
		fill(64, 3, Signature),
		fill(1120, 4, Ciphertext),
		fill(32, 5, Tag),
		list::append([Identity,Public,Signature], Offer),
		list::append([Identity,Ciphertext,Signature,Tag], Response),
		frame(authenticated_channel_offer(2,xwing,Identity,Public,Signature), [76,67,2,1,0,0,5,32| Offer]),
		frame(authenticated_channel_response(2,xwing,Identity,Ciphertext,Signature,Tag), [76,67,2,2,0,0,4,224| Response]).

	test(channel_binary_v3_handshake, deterministic) :-
		fill(1984, 1, Identity),
		fill(1216, 2, Public),
		fill(3373, 3, Signature),
		fill(1120, 4, Ciphertext),
		fill(32, 5, Tag),
		list::append([Identity,Public,Signature], Offer),
		list::append([Identity,Ciphertext,Signature,Tag], Response),
		frame(authenticated_channel_offer(3,xwing,mldsa65_ed25519,Identity,Public,Signature), [76,67,3,1,0,0,25,173| Offer]),
		frame(authenticated_channel_response(3,xwing,mldsa65_ed25519,Identity,Ciphertext,Signature,Tag), [76,67,3,2,0,0,25,109| Response]),
		frame(authenticated_channel_response(3,xwing,mldsa65_ed25519,x509,Identity,Ciphertext,Signature,Tag), [76,67,3,5,0,0,25,109| Response]).

	test(channel_binary_certificate_offer, deterministic) :-
		certificate_offer(Message, Bytes),
		frame(Message, Bytes).

	test(channel_binary_v1_record, deterministic) :-
		integer::sequence(0, 15, C),
		frame(authenticated_channel_message(1,0x0102030405060708,C), [76,67,1,3,0,0,0,24,8,7,6,5,4,3,2,1| C]).

	test(channel_binary_v2_confirmation, deterministic) :-
		integer::sequence(0, 31, Tag),
		integer::sequence(32, 47, C),
		integer::sequence(0, 47, Body),
		frame(authenticated_channel_message(2,xwing,0,Tag,C), [76,67,2,3,0,0,0,57,0,0,0,0,0,0,0,0,32| Body]),
		frame(authenticated_channel_message(2,xwing,0,[],C), [76,67,2,3,0,0,0,25,0,0,0,0,0,0,0,0,0| C]).

	test(channel_binary_v3_record, deterministic) :-
		integer::sequence(0, 16, C),
		Message = authenticated_channel_message(3,xwing,mldsa65_ed25519,0xfffffffffffffffe,[],C),
		frame(Message, [76,67,3,3,0,0,0,26,254,255,255,255,255,255,255,255,0| C]).

	test(channel_binary_multiple, deterministic) :-
		integer::sequence(0, 15, C),
		First = authenticated_channel_message(1,0,C),
		Second = authenticated_channel_message(1,1,C),
		authenticated_channel_encode(First, A),
		authenticated_channel_encode(Second, B),
		list::append(A, B, Bytes),
		\+ authenticated_channel_decode(Bytes, _),
		authenticated_channel_decode(Bytes, Decoded, Rest),
		^^assertion(Decoded == First),
		^^assertion(Rest == B),
		authenticated_channel_decode(Rest, Next, []),
		^^assertion(Next == Second).

	test(channel_binary_incomplete_header, fail) :-
		authenticated_channel_frame_size([76,67,1,3,0,0,0], _).

	test(channel_binary_long_header, fail) :-
		authenticated_channel_frame_size([76,67,1,3,0,0,0,24,0], _).

	test(channel_binary_bad_magic, fail) :-
		authenticated_channel_frame_size([76,68,1,1,0,0,0,128], _).

	test(channel_binary_bad_version, fail) :-
		authenticated_channel_frame_size([76,67,4,1,0,0,0,128], _).

	test(channel_binary_bad_kind, fail) :-
		authenticated_channel_frame_size([76,67,3,6,0,0,0,128], _).

	test(channel_binary_v2_certificates, fail) :-
		authenticated_channel_frame_size([76,67,2,4,0,0,25,109], _).

	test(channel_binary_wrong_fixed_size, fail) :-
		authenticated_channel_frame_size([76,67,2,2,0,0,4,225], _).

	test(channel_binary_truncated, fail) :-
		authenticated_channel_decode([76,67,3,3,0,0,0,25,1], _, _).

	test(channel_binary_large_length, fail) :-
		authenticated_channel_decode([76,67,3,3,255,255,255,255,1], _, _).

	test(channel_binary_counter_exhaustion, fail) :-
		integer::sequence(0, 15, C),
		authenticated_channel_decode([76,67,1,3,0,0,0,24,255,255,255,255,255,255,255,255| C], _).

	test(channel_binary_counter_range, deterministic) :-
		integer::sequence(0, 15, C),
		\+ authenticated_channel_encode(authenticated_channel_message(1,-1,C), _),
		\+ authenticated_channel_encode(authenticated_channel_message(1,0xffffffffffffffff,C), _),
		\+ authenticated_channel_encode(authenticated_channel_message(1,0x10000000000000000,C), _).

	test(channel_binary_short_record, fail) :-
		integer::sequence(0, 14, C),
		authenticated_channel_encode(authenticated_channel_message(1,0,C), _).

	test(channel_binary_missing_tag, fail) :-
		integer::sequence(0, 31, Tag),
		authenticated_channel_decode([76,67,2,3,0,0,0,41,0,0,0,0,0,0,0,0,32| Tag], _).

	test(channel_binary_bad_tag_size, fail) :-
		integer::sequence(0, 47, Body),
		authenticated_channel_decode([76,67,2,3,0,0,0,57,0,0,0,0,0,0,0,0,31| Body], _).

	test(channel_binary_late_confirmation, deterministic) :-
		integer::sequence(0, 31, Tag),
		integer::sequence(32, 47, C),
		integer::sequence(0, 47, Body),
		\+ authenticated_channel_encode(authenticated_channel_message(2,xwing,1,Tag,C), _),
		\+ authenticated_channel_decode([76,67,3,3,0,0,0,57,1,0,0,0,0,0,0,0,32| Body], _).

	test(channel_binary_invalid_field, deterministic) :-
		fill(32, 1, Identity),
		fill(1216, 2, Public),
		fill(63, 3, Short),
		\+ authenticated_channel_encode(authenticated_channel_offer(2,xwing,Identity,Public,Short), _),
		\+ authenticated_channel_encode(authenticated_channel_offer(2,xwing,Identity,Public,[256| Short]), _),
		\+ authenticated_channel_encode(authenticated_channel_offer(2,mlkem768,Identity,Public,[3| Short]), _).

	test(channel_binary_secret_terms, deterministic) :-
		\+ authenticated_channel_encode(authenticated_channel_pending(1,[],[],[],[],[]), _),
		\+ authenticated_channel_encode(authenticated_channel_state(1,initiator,[],[],[],[],[],0,0), _),
		\+ authenticated_channel_encode(peer(dns_name([]),[],utc_time([])), _).

	test(channel_binary_invalid_path, deterministic) :-
		certificate_offer(authenticated_channel_offer(3,xwing,mldsa65_ed25519,x509,[DER],P,S), _),
		\+ authenticated_channel_encode(authenticated_channel_offer(3,xwing,mldsa65_ed25519,x509,[],P,S), _),
		\+ authenticated_channel_encode(authenticated_channel_offer(3,xwing,mldsa65_ed25519,x509,[[48,0]],P,S), _),
		fill(256, DER, TooMany),
		\+ authenticated_channel_encode(authenticated_channel_offer(3,xwing,mldsa65_ed25519,x509,TooMany,P,S), _).

	test(channel_binary_certificate_lengths, deterministic) :-
		certificate_offer(_, [76,67,3,4,0,0,19,229,1,0,0,1,243,48| Rest]),
		\+ authenticated_channel_decode([76,67,3,4,0,0,19,229,0,0,0,1,243,48| Rest], _),
		\+ authenticated_channel_decode([76,67,3,4,0,0,19,229,1,0,0,0,0,48| Rest], _),
		\+ authenticated_channel_decode([76,67,3,4,0,0,19,229,1,255,255,255,255,48| Rest], _),
		\+ authenticated_channel_decode([76,67,3,4,0,0,19,229,1,0,0,1,243,49| Rest], _).

	test(channel_binary_partial_message, error(instantiation_error)) :-
		authenticated_channel_encode(authenticated_channel_message(1,0,[_]), _).

	test(channel_binary_message_type, error(type_error(compound, bad))) :-
		authenticated_channel_encode(bad, _).

	test(channel_binary_partial_frame, error(instantiation_error)) :-
		authenticated_channel_decode([76,67| _], _).

	test(channel_binary_variable_byte, error(instantiation_error)) :-
		authenticated_channel_decode([76,67,_], _, _).

	test(channel_binary_frame_type, error(type_error(list(byte), bad))) :-
		authenticated_channel_decode(bad, _).

	test(channel_binary_byte_type, error(type_error(integer, bad))) :-
		authenticated_channel_frame_size([76,67,bad], _).

	test(channel_binary_byte_range, error(domain_error(byte, 256))) :-
		authenticated_channel_decode([76,67,256], _, _).

	% auxiliary predicates

	frame(Message, Expected) :-
		authenticated_channel_encode(Message, Encoded),
		^^assertion(Encoded == Expected),
		list::take(8, Expected, Header),
		authenticated_channel_frame_size(Header, Size),
		list::length(Expected, Actual),
		^^assertion(Size == Actual),
		authenticated_channel_decode(Expected, Parsed),
		^^assertion(Parsed == Message),
		authenticated_channel_decode(Expected, First, Rest),
		^^assertion(First == Message),
		^^assertion(Rest == []).

	certificate_offer(authenticated_channel_offer(3,xwing,mldsa65_ed25519,x509,[DER],P,S), Bytes) :-
		^^file_path('../x509/test_files/extensions.pem', Path),
		pem::parse(file(Path), 'CERTIFICATE', DER),
		fill(1216, 2, P),
		fill(3373, 3, S),
		list::append([[76,67,3,4,0,0,19,229,1,0,0,1,243],DER,P,S], Bytes).

	fill(0, _, []) :-
		!.
	fill(N, Value, [Value| Values]) :-
		M is N - 1,
		fill(M, Value, Values).

:- end_object.
