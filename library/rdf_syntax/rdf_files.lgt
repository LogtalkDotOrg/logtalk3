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


:- object(rdf_files).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-07,
		comment is 'Predicates for opening and reading RDF documents stored in files as UTF-8 (the encoding required by the RDF syntaxes).',
		remarks is [
			'Backend support' - 'The UTF-8 encoding is selected using the ``encoding(''UTF-8'')`` stream option and line break translations are disabled using the ``eol(lf)`` stream option when supported by the backend. When the options are not supported, the backend defaults are used.'
		]
	]).

	:- public(open_file/3).
	:- mode(open_file(+atom, +atom, -stream), one_or_error).
	:- info(open_file/3, [
		comment is 'Opens a file in the given mode (``read`` or ``write``) using the UTF-8 encoding when supported by the backend.',
		argnames is ['File', 'Mode', 'Stream'],
		exceptions is [
			'``File`` is a variable' - instantiation_error,
			'The file cannot be opened' - permission_error(open, source_sink, 'File'),
			'The file does not exist (read mode)' - existence_error(source_sink, 'File')
		]
	]).

	:- public(file_to_codes/2).
	:- mode(file_to_codes(+atom, -list(integer)), one_or_error).
	:- info(file_to_codes/2, [
		comment is 'Reads a UTF-8 file into backend-native character codes. GNU Prolog uses bytes so that U+0000 can be read.',
		argnames is ['File', 'Codes'],
		exceptions is [
			'``File`` is a variable' - instantiation_error,
			'The file cannot be opened' - permission_error(open, source_sink, 'File'),
			'The file does not exist' - existence_error(source_sink, 'File')
		]
	]).

	:- uses(reader, [
		stream_to_codes/2
	]).

	% not all backends support all stream options; eol(lf) prevents line break translations
	open_file(File, Mode, Stream) :-
		catch(
			open(File, Mode, Stream, [encoding('UTF-8'), eol(lf)]),
			_,
			catch(
				open(File, Mode, Stream, [encoding('UTF-8')]),
				_,
				open(File, Mode, Stream)
			)
		).

	:- if(current_logtalk_flag(prolog_dialect, gnu)).

		file_to_codes(File, Codes) :-
			reader::file_to_bytes(File, Codes).

	:- else.

	file_to_codes(File, Codes) :-
		open_file(File, read, Stream),
		catch(
			stream_to_codes(Stream, Codes),
			Error,
			(	catch(close(Stream), _, true),
				throw(Error)
			)
		),
		close(Stream).

	:- endif.

:- end_object.
