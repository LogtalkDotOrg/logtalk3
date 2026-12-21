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


:- object(jwt_openssl).

	:- info([
		version is 1:0:1,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'OpenSSL-backed JWS signature verification helpers.'
	]).

	:- public(verify/5).
	:- mode(verify(+atom, +atom, +atom, +list(byte), +list(compound)), zero_or_one_or_error).
	:- info(verify/5, [
		comment is 'Verifies a JWS signing input and signature using OpenSSL and a PEM public key.',
		argnames is ['Algorithm', 'PEM', 'SigningInput', 'Signature', 'Options'],
		exceptions is [
			'The OpenSSL executable does not exist' - existence_error(os_command, 'Executable'),
			'``Signature`` is not a 64-byte raw ES256 signature' - domain_error(jwt_es256_signature, 'Signature')
		]
	]).

	:- uses(crypto, [
		random_bytes/2, hex_bytes/2
	]).

	:- uses(list, [
		member/2
	]).

	:- uses(os, [
		delete_file/1, operating_system_type/1, path_concat/3, resolve_command_path/2,
		shell/2, temporary_directory/1
	]).

	:- uses(user, [
		atomic_list_concat/2, setup_call_cleanup/3
	]).

	verify(Algorithm, PEM, SigningInput, Signature0, Options) :-
		openssl_executable(Options, OpenSSL),
		signature_bytes(Algorithm, Signature0, Signature),
		temporary_files(PublicKeyFile, DataFile, SignatureFile),
		setup_call_cleanup(
			true,
			(	write_verification_files(PublicKeyFile, PEM, DataFile, SigningInput, SignatureFile, Signature),
				run_openssl_verify(OpenSSL, Algorithm, PublicKeyFile, DataFile, SignatureFile)
			),
			cleanup_temporary_files([PublicKeyFile, DataFile, SignatureFile])
		).

	openssl_executable(Options, Path) :-
		(	member(openssl_executable(Executable), Options) ->
			true
		;	Executable = openssl
		),
		(	resolve_command_path(Executable, Path) ->
			true
		;	existence_error(os_command, Executable)
		).

	signature_bytes('RS256', Signature, Signature).
	signature_bytes('ES256', Signature, DER) :-
		jwt_der::es256_signature_der(Signature, DER).

	temporary_files(PublicKeyFile, DataFile, SignatureFile) :-
		temporary_directory(Directory),
		random_bytes(8, Bytes),
		hex_bytes(Prefix, Bytes),
		path_concat(Directory, Prefix, Base),
		atom_concat(Base, '_jwt_key.pem', PublicKeyFile),
		atom_concat(Base, '_jwt_data.bin', DataFile),
		atom_concat(Base, '_jwt_sig.bin', SignatureFile).

	write_verification_files(PublicKeyFile, PEM, DataFile, SigningInput, SignatureFile, Signature) :-
		write_atom_file(PublicKeyFile, PEM),
		write_atom_file(DataFile, SigningInput),
		write_bytes_file(SignatureFile, Signature).

	run_openssl_verify(OpenSSL, Algorithm, PublicKeyFile, DataFile, SignatureFile) :-
		openssl_digest_argument(Algorithm, DigestArgument),
		output_redirection(Redirection),
		atomic_list_concat([
			'"', OpenSSL, '" dgst ', DigestArgument, ' -verify "', PublicKeyFile,
			'" -signature "', SignatureFile, '" "', DataFile, '"', Redirection
		], Command),
		shell(Command, Status),
		Status == 0.

	output_redirection(' > nul 2>&1') :-
		operating_system_type(windows),
		!.
	output_redirection(' > /dev/null 2>&1').

	openssl_digest_argument('RS256', '-sha256').
	openssl_digest_argument('ES256', '-sha256').

	cleanup_temporary_files([]).
	cleanup_temporary_files([File| Files]) :-
		catch(delete_file(File), _, true),
		cleanup_temporary_files(Files).

	write_atom_file(File, Atom) :-
		atom_codes(Atom, Codes),
		write_bytes_file(File, Codes).

	write_bytes_file(File, Bytes) :-
		setup_call_cleanup(
			open(File, write, Stream, [type(binary)]),
			write_bytes(Bytes, Stream),
			close(Stream)
		).

	write_bytes([], _Stream).
	write_bytes([Byte| Bytes], Stream) :-
		put_byte(Stream, Byte),
		write_bytes(Bytes, Stream).

:- end_object.
