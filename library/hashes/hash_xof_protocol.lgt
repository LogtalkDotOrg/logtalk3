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


:- protocol(hash_xof_protocol,
	extends(hash_state_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-22,
		comment is 'Extensible-output functions (XOFs) with raw byte digests and incremental output. Use new_hash_state/1 and update_hash_state/3 for input, final_xof_state/2 to finish input, and squeeze/4 to read successive chunks.'
	]).

	:- public(digest/2).
	:- mode(digest(+list(byte), --list(byte)), one_or_error).
	:- info(digest/2, [
		comment is 'Returns the same output as hash/2 as a list of bytes, using the output length of this instance.',
		argnames is ['Bytes', 'Digest'],
		exceptions is [
			'The SHAKE parameter ``OutputBytes`` is not ground' - instantiation_error,
			'The SHAKE parameter ``OutputBytes`` is ground but not a nonnegative integer' - domain_error(shake_output_size, 'OutputBytes')
		]
	]).

	:- public(final_xof_state/2).
	:- mode(final_xof_state(+nonvar, --nonvar), one_or_error).
	:- info(final_xof_state/2, [
		comment is 'Finishes absorbing input and returns an opaque output state positioned at the first byte. Pass this state only to squeeze/4 on the same object.',
		argnames is ['HashState', 'OutputState'],
		exceptions is [
			'The SHAKE parameter ``OutputBytes`` is not ground' - instantiation_error,
			'The SHAKE parameter ``OutputBytes`` is ground but not a nonnegative integer' - domain_error(shake_output_size, 'OutputBytes')
		]
	]).

	:- public(squeeze/4).
	:- mode(squeeze(+nonvar, +non_negative_integer, --list(byte), --nonvar), one_or_error).
	:- info(squeeze/4, [
		comment is 'Reads the next Count bytes and returns the advanced output state. A zero count returns an empty list and leaves the state unchanged. The output length of the instance does not limit cumulative output.',
		argnames is ['OutputState', 'Count', 'Bytes', 'NewOutputState'],
		exceptions is [
			'``Count`` is not ground' - instantiation_error,
			'``Count`` is ground but not a nonnegative integer' - domain_error(shake_output_size, 'Count')
		]
	]).

:- end_protocol.
