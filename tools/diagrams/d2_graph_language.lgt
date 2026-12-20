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


:- object(d2_graph_language,
	implements(graph_language_protocol),
	imports((options, svg_hover_support))).

	:- info([
		version is 1:9:1,
		author is 'Paulo Moura',
		date is 2026-12-20,
		comment is 'Predicates for generating graph files in the D2 language (version 0.9.0 or later).'
	]).

	:- uses(list, [
		member/2, reverse/2
	]).

	:- uses(term_io, [
		write_term_to_chars/3
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	:- multifile(graph_language_registry::language_object/2).
	:- if(current_logtalk_flag(prolog_dialect, qp)).
		:- dynamic(graph_language_registry::language_object/2).
	:- endif.
	graph_language_registry::language_object(d2, d2_graph_language).

	output_file_name(Name, File) :-
		atom_concat(Name, '.d2', File).

	file_header(Stream, Identifier, Options) :-
		^^option(layout(Layout), Options),
		convert_layout(Layout, Direction),
		write_key_value(Stream, direction, Direction),
		write(Stream, '"'),
		write(Stream, Identifier),
		write(Stream, '": {\n'),
		diagram_label(Options, Label),
		write_key_value(Stream, label, Label),
		write_key_value(Stream, 'label.near', 'outside-bottom-left'),
		nl(Stream).

	convert_layout(top_to_bottom, down).
	convert_layout(bottom_to_top, up).
	convert_layout(left_to_right, right).
	convert_layout(right_to_left, left).

	diagram_label(Options, Label) :-
		^^option(title(Title), Options),
		^^option(description(Description), Options),
		(	Title \== '' ->
			atomic_list_concat([Title, '\\n', Description, '\\n'], Label0)
		;	atomic_list_concat([Description, '\\n'], Label0)
		),
		(	^^option(date(true), Options),
			catch(os::date_time(Year, Month, Day, Hours, Minutes, _, _), _, fail) ->
			integer_to_padded_atom(Month, PaddedMonth),
			integer_to_padded_atom(Day, PaddedDay),
			integer_to_padded_atom(Hours, PaddedHours),
			integer_to_padded_atom(Minutes, PaddedMinutes),
			atomic_list_concat([Label0, 'Generated on ', Year, '-', PaddedMonth, '-', PaddedDay, ', ', PaddedHours, ':', PaddedMinutes, '\\n'], Label1)
		;	Label1 = Label0
		),
		(	^^option(versions(true), Options) ->
			current_logtalk_flag(version_data, logtalk(LogtalkMajor, LogtalkMinor, LogtalkPatch, LogtalkStatus)),
			current_logtalk_flag(prolog_dialect, BackendId),
			backend(BackendId, BackendName),
			current_logtalk_flag(prolog_version, v(BackendMajor, BackendMinor, BackendPatch)),
			atomic_list_concat([
				Label1,
				'Generated with Logtalk ', LogtalkMajor, '.', LogtalkMinor, '.', LogtalkPatch, '-', LogtalkStatus,
				' running on ', BackendName, ' ', BackendMajor, '.', BackendMinor, '.', BackendPatch
			], Label)
		;	Label = Label1
		).

	integer_to_padded_atom(Integer, Atom) :-
		number_codes(Integer, Codes),
		(	Integer < 10 ->
			atom_codes(Atom, [0'0| Codes])
		;	atom_codes(Atom, Codes)
		).

	% Prolog backend identifier table
	backend(b,       'B-Prolog').
	backend(ciao,    'Ciao Prolog').
	backend(cx,      'CxProlog').
	backend(eclipse, 'ECLiPSe').
	backend(gnu,     'GNU Prolog').
	backend(ji,      'JIProlog').
	backend(quintus, 'Quintus Prolog').
	backend(sicstus, 'SICStus Prolog').
	backend(shumway, 'Shumway Prolog').
	backend(swi,     'SWI-Prolog').
	backend(tau,     'Tau Prolog').
	backend(trealla, 'Trealla Prolog').
	backend(xsb,     'XSB').
	backend(xvm,     'XVM').
	backend(yap,     'YAP').

	file_footer(Stream, _Identifier, _Options) :-
		write(Stream, '}\n').

	graph_header(Stream, Identifier, Label, Kind, Options) :-
		graph_style_color(Kind, Style, Color),
		write(Stream, '"'),
		write(Stream, Identifier),
		write(Stream, '_": {\n'),
		write_key_value(Stream, label, Label),
		write_key_value(Stream, 'label.near', 'bottom-center'),
		write_key_value(Stream, 'style.border-radius', Style),
		write_key_value(Stream, 'style.fill', Color),
		(	member(url(URL), Options) ->
			(	URL \== '' ->
				write_key_value_quoted(Stream, link, URL),
				write(Stream, 'tooltip: "'),
				write_term_to_chars(Label, LabelChars, []),
				write_quoted_chars(LabelChars, Stream),
				write(Stream, '"\n')
			;	member(tooltip(Tooltip), Options) ->
				write_key_value(Stream, tooltip, Tooltip)
			;	write_key_value(Stream, tooltip, Label)
			)
		;	member(tooltip(Tooltip), Options) ->
			write_key_value(Stream, tooltip, Tooltip)
		;	write_key_value(Stream, tooltip, Label)
		).

	graph_footer(Stream, _Identifier, _Label, _Kind, _Options) :-
		write(Stream, '}\n\n').

	graph_style_color(rlibrary,    8, lightgray).
	graph_style_color(libraries,   8, lightgray).
	graph_style_color(library,     8, whitesmoke).
	graph_style_color(rdirectory,  8, lightgray).
	graph_style_color(directories, 8, lightgray).
	graph_style_color(directory,   8, whitesmoke).
	graph_style_color(files,       8, whitesmoke).
	graph_style_color(file,        8, snow).
	graph_style_color(external,    8, white).
	graph_style_color(entity,      8, snow).

	node(Stream, Identifier, Label, Caption, Contents, Kind, Options) :-
		node_shape_dash_color_quoted(Kind, Shape, Dash, Color, Quoted),
		findall(Container, member(container(Container), Options), Containers),
		reverse(Containers, Path),
		^^write_node_hover_selector(Stream, '#', Path-Identifier, NodeClass),
		atomic_list_concat(['[logtalk-svg-node; ', NodeClass, ']'], Classes),
		write(Stream, '"'),
		write(Stream, Identifier),
		write(Stream, '_": {\n'),
		write_key_value(Stream, class, Classes),
		write_key_value(Stream, shape, Shape),
		write_key_value(Stream, 'style.fill', Color),
		write_key_value(Stream, 'style.stroke-dash', Dash),
		(	member(comment(Comment), Options),
			Comment \== '' ->
			write(Stream, 'tooltip: "'),
			write_term_to_chars(Comment, CommentChars, []),
			write_quoted_chars(CommentChars, Stream),
			write(Stream, '"\n')
		;	true
		),
		write(Stream, 'label: ""\n'),
		write(Stream, 'text: |md\n'),
		(	member(zoom_url(Diagram), Options) ->
			write(Stream, '[&#128269;]('),
			write_markdown_destination(Diagram, Stream),
			write(Stream, ' "Zoom")\n\n')
		;	true
		),
		write(Stream, '## '),
		(	^^option(url(URL), Options),
			URL \== '' ->
			LabelTooltip = '',
			write(Stream, '['),
			write_node_line(Label, Stream, [quoted(Quoted)]),
			write(Stream, ']('),
			write_markdown_destination(URL, Stream),
			write(Stream, ' "'),
			write_markdown_title(URL, Stream),
			write(Stream, '")')
		;	member(tooltip(Tooltip), Options) ->
			LabelTooltip = Tooltip,
			write_node_line(Label, Stream, [quoted(Quoted)])
		;	LabelTooltip = '',
			write_node_line(Label, Stream, [quoted(Quoted)])
		),
		write(Stream, '\n'),
		(	^^option(node_type_captions(true), Options),
			Caption \== '' ->
			write(Stream, '#### '),
			write(Stream, Caption),
			write(Stream, '\n')
		;	true
		),
		(	Contents == [] ->
			true
		;	write_node_lines(Contents, Stream, [quoted(Quoted)])
		),
		(	member(metrics_overlay(Ce,Ca,I,A,D), Options) ->
			write(Stream, '\n'),
			write(Stream, '#### Ce: '),
			write(Stream, Ce),
			write(Stream, ' Ca: '),
			write(Stream, Ca),
			write(Stream, '\n'),
			write(Stream, '#### I: '),
			write(Stream, I),
			write(Stream, ' A: '),
			write(Stream, A),
			write(Stream, ' D: '),
			write(Stream, D),
			write(Stream, '\n')
		;	true
		),
		write(Stream, '|\n'),
		write_key_value(Stream, 'text.class', Classes),
		write(Stream, '}\n'),
		(	LabelTooltip \== '' ->
			write(Stream, '"'),
			write(Stream, Identifier),
			write(Stream, '_".text: {\n'),
			write(Stream, 'tooltip: "'),
			write_term_to_chars(LabelTooltip, TooltipChars, []),
			write_quoted_chars(TooltipChars, Stream),
			write(Stream, '"\n}\n')
		;	true
		).

	% entities belonging to the file or library being documented
	node_shape_dash_color_quoted(prototype,                   rectangle, 0, cornsilk,             false).
	node_shape_dash_color_quoted(class,                       rectangle, 0, yellow,               false).
	node_shape_dash_color_quoted(instance,                    rectangle, 0, yellow,               false).
	node_shape_dash_color_quoted(instance_and_class,          rectangle, 0, yellow,               false).
	node_shape_dash_color_quoted(protocol,                    page,      0, aquamarine,           false).
	node_shape_dash_color_quoted(category,                    rectangle, 0, lightcyan,            false).
	node_shape_dash_color_quoted(module,                      rectangle,   0, plum,                 false).
	node_shape_dash_color_quoted(file,                        rectangle, 0, paleturquoise,        false).
	node_shape_dash_color_quoted(directory,                   package,   0, lightsalmon,          false).
	node_shape_dash_color_quoted(library,                     package,   0, lightsalmon,          false).
	% external entities to the file or library being documented
	node_shape_dash_color_quoted(external_prototype,          rectangle, 2, beige,                false).
	node_shape_dash_color_quoted(external_class,              rectangle, 2, lightgoldenrodyellow, false).
	node_shape_dash_color_quoted(external_instance,           rectangle, 2, lightgoldenrodyellow, false).
	node_shape_dash_color_quoted(external_instance_and_class, rectangle, 2, lightgoldenrodyellow, false).
	node_shape_dash_color_quoted(external_protocol,           page,      2, mediumaquamarine,     false).
	node_shape_dash_color_quoted(external_category,           rectangle, 2, cyan,                 false).
	node_shape_dash_color_quoted(external_module,             rectangle, 2, thistle,              false).
	node_shape_dash_color_quoted(external_file,               rectangle, 2, powderblue,           false).
	node_shape_dash_color_quoted(external_directory,          package,   2, salmon,               false).
	node_shape_dash_color_quoted(external_library,            package,   2, salmon,               false).
	% predicates of the entities being documented
	node_shape_dash_color_quoted(directive,                   rectangle, 0, bisque,               true).
	node_shape_dash_color_quoted(predicate,                   rectangle, 0, cornsilk,             true).
	node_shape_dash_color_quoted(public_predicate,            rectangle, 0, springgreen,          true).
	node_shape_dash_color_quoted(protected_predicate,         rectangle, 0, yellow,               true).
	node_shape_dash_color_quoted(private_predicate,           rectangle, 0, indianred,            true).
	node_shape_dash_color_quoted(local_predicate,             rectangle, 0, cornsilk,             true).
	node_shape_dash_color_quoted(multifile_predicate,         rectangle, 0, skyblue,              true).
	node_shape_dash_color_quoted(exported_predicate,          rectangle, 0, springgreen,          true).
	% external predicates to the entities being documented
	node_shape_dash_color_quoted(external_predicate,          rectangle, 2, beige,                true).

	edge(Stream, Source, Destination, Labels, Kind, Options) :-
		edge_arrow_filled(Kind, ArrowHead, Filled),
		vertex_path(Source, SourcePath, SourceNode),
		vertex_path(Destination, DestinationPath, DestinationNode),
		^^write_edge_hover_selectors(Stream, '#', SourcePath-SourceNode, DestinationPath-DestinationNode, EdgeClass),
		write_vertex(SourcePath, SourceNode, Stream),
		write(Stream, ' -> '),
		write_vertex(DestinationPath, DestinationNode, Stream),
		(	^^option(url(URL), Options),
			URL \== '' ->
			write(Stream, ': {\nlabel: |md\n*['),
			write_markdown_edge_lines(Labels, Stream),
			write(Stream, ']('),
			write_markdown_destination(URL, Stream),
			write(Stream, ' "'),
			write_markdown_title(URL, Stream),
			write(Stream, '")*\n|\n')
		;	write(Stream, ': "'),
			write_edge_lines(Labels, Stream),
			write(Stream, '" {\n')
		),
		atomic_list_concat(['[logtalk-svg-edge; ', EdgeClass, ']'], Classes),
		write_key_value(Stream, class, Classes),
		write_key_value(Stream, 'target-arrowhead.shape', ArrowHead),
		write_key_value(Stream, 'target-arrowhead.style.filled', Filled),
		(	member(color(Color), Options) ->
			write_key_value(Stream, 'style.stroke', Color)
		;	true
		),
		write(Stream, '}\n').

	vertex_path([Container| Containers]-Node, [Container| Containers], Node) :-
		!.
	vertex_path([]-Node, [], Node) :-
		!.
	vertex_path(Node, [], Node).

	write_vertex([Container| Containers], Node, Stream) :-
		write(Stream, '"'),
		write(Stream, Container),
		write(Stream, '_".'),
		write_vertex(Containers, Node, Stream).
	write_vertex([], Node, Stream) :-
		write(Stream, '"'),
		write(Stream, Node),
		write(Stream, '_"').

	% entity relations
	edge_arrow_filled(extends_object,         arrow,    true).
	edge_arrow_filled(extends_protocol,       arrow,    true).
	edge_arrow_filled(extends_category,       arrow,    true).
	edge_arrow_filled(instantiates_class,     triangle, true).
	edge_arrow_filled(specializes_class,      triangle, false).
	edge_arrow_filled(implements_protocol,    circle,   true).
	edge_arrow_filled(imports_category,       box,      true).
	edge_arrow_filled(complements_object,     box,      false).
	% multifile predicates
	edge_arrow_filled(provides_clauses,       circle,   true).
	% cross-referencing predicate calls
	edge_arrow_filled(calls_predicate,        triangle, true).
	edge_arrow_filled(calls_super_predicate,  triangle, true).
	edge_arrow_filled(calls_self_predicate,   triangle, true).
	% dynamic predicate updates
	edge_arrow_filled(updates_predicate,      diamond,  true).
	edge_arrow_filled(updates_this_predicate, diamond,  true).
	edge_arrow_filled(updates_self_predicate, diamond,  true).
	% file relations
	edge_arrow_filled(depends_on_file,        triangle, true).
	edge_arrow_filled(loads_file,             triangle, true).
	edge_arrow_filled(includes_file,          triangle, true).
	% directory relations
	edge_arrow_filled(depends_on_directory,   triangle, true).
	edge_arrow_filled(loads_directory,        triangle, true).
	% library relations
	edge_arrow_filled(depends_on_library,     triangle, true).
	edge_arrow_filled(loads_library,          triangle, true).

	write_key_value_quoted(Stream, Key, Value) :-
		write(Stream, Key),
		write(Stream, ': "'),
		write(Stream, Value),
		write(Stream, '"'),
		nl(Stream).

	write_key_value(Stream, Key, Value) :-
		(	Value == '' ->
			write_key_value_quoted(Stream, Key, Value)
		;	write(Stream, Key),
			write(Stream, ': '),
			write(Stream, Value),
			nl(Stream)
		).

	% handle D2 quoted strings
	write_quoted_chars([], _).
	write_quoted_chars([Char| Chars], Stream) :-
		(	Char == '\n' ->
			write(Stream, '\\n')
		;	Char == '\r' ->
			write(Stream, '\\r')
		;	Char == '\t' ->
			write(Stream, '\\t')
		;	(Char == ('\\'); Char == '"'; Char == '$') ->
			put_char(Stream, '\\'),
			put_char(Stream, Char)
		;	put_char(Stream, Char)
		),
		write_quoted_chars(Chars, Stream).

	write_markdown_destination(Destination, Stream) :-
		write_term_to_chars(Destination, Chars, []),
		write_markdown_destination_chars(Chars, Stream).

	write_markdown_destination_chars([], _).
	write_markdown_destination_chars([Char| Chars], Stream) :-
		(	Char == ' ' ->
			write(Stream, '%20')
		;	Char == '\n' ->
			write(Stream, '%0A')
		;	Char == '\r' ->
			write(Stream, '%0D')
		;	Char == '\t' ->
			write(Stream, '%09')
		;	Char == '&' ->
			write(Stream, '&amp;')
		;	(Char == ('\\'); Char == '('; Char == ')'; Char == ('<'); Char == ('>'); Char == '"') ->
			put_char(Stream, '\\'),
			put_char(Stream, Char)
		;	put_char(Stream, Char)
		),
		write_markdown_destination_chars(Chars, Stream).

	write_markdown_title(Title, Stream) :-
		write_term_to_chars(Title, Chars, []),
		write_markdown_title_chars(Chars, Stream).

	write_markdown_title_chars([], _).
	write_markdown_title_chars([Char| Chars], Stream) :-
		(	Char == '&' ->
			write(Stream, '&amp;')
		;	Char == '\n' ->
			write(Stream, '&#10;')
		;	Char == '\r' ->
			write(Stream, '&#13;')
		;	Char == '\t' ->
			write(Stream, '&#9;')
		;	(Char == ('\\'); Char == '"') ->
			put_char(Stream, '\\'),
			put_char(Stream, Char)
		;	put_char(Stream, Char)
		),
		write_markdown_title_chars(Chars, Stream).

	write_node_lines([], _, _).
	write_node_lines([Line| Lines], Stream, Options) :-
		write_node_line(Line, Stream, Options),
		write(Stream, '  \n'),
		write_node_lines(Lines, Stream, Options).

	write_node_line(Line, Stream, Options) :-
		write_term_to_chars(Line, Chars, Options),
		write_escaped_chars(Chars, Stream).

	% handle Markdown content
	write_escaped_chars([], _).
	write_escaped_chars([Char| Chars], Stream) :-
		(	escaped_char(Char) ->
			put_char(Stream, '\\')
		;	true
		),
		put_char(Stream, Char),
		write_escaped_chars(Chars, Stream).

	escaped_char('\\').
	escaped_char('`').
	escaped_char('*').
	escaped_char('_').
	escaped_char('{').
	escaped_char('}').
	escaped_char('[').
	escaped_char(']').
	escaped_char('<').
	escaped_char('>').
	escaped_char('(').
	escaped_char(')').
	escaped_char('#').
	escaped_char('+').
	escaped_char('-').
	escaped_char('.').
	escaped_char('!').
	escaped_char('|').
	escaped_char('~').

	write_markdown_edge_lines([], _).
	write_markdown_edge_lines([Line| Lines], Stream) :-
		write_term_to_chars(Line, Chars, []),
		write_markdown_edge_chars(Chars, Stream),
		(	Lines == [] ->
			true
		;	write(Stream, '  \n'),
			write_markdown_edge_lines(Lines, Stream)
		).

	write_markdown_edge_chars([], _).
	write_markdown_edge_chars([Char| Chars], Stream) :-
		(	Char == '&' ->
			write(Stream, '&amp;')
		;	Char == '\n' ->
			write(Stream, '&#10;')
		;	Char == '\r' ->
			write(Stream, '&#13;')
		;	Char == '\t' ->
			write(Stream, '&#9;')
		;	write_escaped_chars([Char], Stream)
		),
		write_markdown_edge_chars(Chars, Stream).

	write_edge_lines([], _).
	write_edge_lines([Line| Lines], Stream) :-
		write_edge_lines(Lines, Line, Stream).

	write_edge_lines([], Line, Stream) :-
		write(Stream, Line).
	write_edge_lines([Next| Lines], Line, Stream) :-
		write(Stream, Line),
		write(Stream, '\\n'),
		write_edge_lines(Lines, Next, Stream).

:- end_object.
