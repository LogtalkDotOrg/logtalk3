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


:- category(svg_hover_support).

	:- info([
		version is 1:0:0,
		date is 2026-12-14,
		comment is 'CSS classes and selectors for highlighting a node and its neighborhood in rendered diagrams.'
	]).

	:- protected(write_node_hover_selector/4).
	:- mode(write_node_hover_selector(+stream_or_alias, +atom, +pair(list(atom), nonvar), -atom), one).
	:- info(write_node_hover_selector/4, [
		comment is 'Writes a CSS selector as a source comment and returns the node CSS class. The vertex is a container path paired with a node identifier.',
		argnames is ['Stream', 'CommentPrefix', 'Vertex', 'NodeClass']
	]).

	:- protected(write_edge_hover_selectors/5).
	:- mode(write_edge_hover_selectors(+stream_or_alias, +atom, +pair(list(atom), nonvar), +pair(list(atom), nonvar), -atom), one).
	:- info(write_edge_hover_selectors/5, [
		comment is 'Writes CSS selectors as source comments for hovering over either endpoint and returns the edge CSS class. Each endpoint is a container path paired with a node identifier.',
		argnames is ['Stream', 'CommentPrefix', 'Source', 'Destination', 'EdgeClass']
	]).

	:- uses(list, [
		append/3
	]).

	:- uses(term_io, [
		write_term_to_chars/3
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	write_node_hover_selector(Stream, Comment, Path-Node, NodeClass) :-
		hover_identifier(Path, Node, Identifier),
		atom_concat('logtalk-svg-node-', Identifier, NodeClass),
		atom_concat('.', NodeClass, Selection),
		write_hover_selector(Stream, Comment, NodeClass, Selection).

	write_edge_hover_selectors(Stream, Comment, SourcePath-Source, DestinationPath-Destination, EdgeClass) :-
		hover_identifier(SourcePath, Source, SourceIdentifier),
		hover_identifier(DestinationPath, Destination, DestinationIdentifier),
		atomic_list_concat(['logtalk-svg-edge-', SourceIdentifier, '-', DestinationIdentifier], EdgeClass),
		atom_concat('logtalk-svg-node-', SourceIdentifier, SourceClass),
		atom_concat('logtalk-svg-node-', DestinationIdentifier, DestinationClass),
		atomic_list_concat([':is(.', DestinationClass, ', .', EdgeClass, ')'], SourceSelection),
		write_hover_selector(Stream, Comment, SourceClass, SourceSelection),
		(	SourceIdentifier == DestinationIdentifier ->
			true
		;	atomic_list_concat([':is(.', SourceClass, ', .', EdgeClass, ')'], DestinationSelection),
			write_hover_selector(Stream, Comment, DestinationClass, DestinationSelection)
		).

	% Conversion to SVG copies these selectors from source comments into CSS.
	write_hover_selector(Stream, Comment, HoveredClass, Selection) :-
		write(Stream, Comment),
		write(Stream, ' logtalk-hover: svg:has(.'),
		write(Stream, HoveredClass),
		write(Stream, ':hover) '),
		write(Stream, Selection),
		nl(Stream).

	% Encode the qualified vertex identifier using only CSS class name characters.
	hover_identifier(Path, Node, Identifier) :-
		write_term_to_chars([Node| Path], Chars, [quoted(true), ignore_ops(true)]),
		hover_identifier_chars(Chars, Encoded),
		atom_chars(Identifier, Encoded).

	hover_identifier_chars([], []).
	hover_identifier_chars([Char| Chars], Encoded) :-
		char_code(Char, Code),
		(	( Code >= 0'a, Code =< 0'z
			; Code >= 0'A, Code =< 0'Z
			; Code >= 0'0, Code =< 0'9
			) ->
			Encoded = [Char| Rest]
		;	number_chars(Code, Digits),
			append(Digits, ['_'| Rest], Escaped),
			Encoded = ['_'| Escaped]
		),
		hover_identifier_chars(Chars, Rest).

:- end_category.
