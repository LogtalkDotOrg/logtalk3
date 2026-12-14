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


:- object(mermaid_graph_language,
	implements(graph_language_protocol),
	imports((options, svg_hover_support))).

	:- info([
		version is 0:9:1,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'Predicates for generating graph files using Mermaid. Requires Mermaid 12 or later.'
	]).

	:- uses(list, [
		member/2
	]).

	:- uses(term_io, [
		write_term_to_chars/3
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	:- private(edge_index_/1).
	:- dynamic(edge_index_/1).
	:- mode(edge_index_(?integer), zero_or_one).
	:- info(edge_index_/1, [
		comment is 'Current edge index counter.',
		argnames is ['Index']
	]).

	:- multifile(graph_language_registry::language_object/2).
	:- if(current_logtalk_flag(prolog_dialect, qp)).
		:- dynamic(graph_language_registry::language_object/2).
	:- endif.
	graph_language_registry::language_object(mermaid, mermaid_graph_language).

	output_file_name(Name, File) :-
		atom_concat(Name, '.html', File).

	file_header(Stream, _Identifier, Options) :-
		retractall(edge_index_(_)),
		asserta(edge_index_(0)),
		% override Mermaid's inline tooltip width and font size and wrap long text and paths
		write(Stream, '<html>\n<head>\n<style>\ndiv.mermaidTooltip { width: max-content; max-width: min(22.5rem, calc(100vw - 16px)) !important; box-sizing: border-box; font-size: 1rem !important; white-space: pre-wrap; overflow-wrap: anywhere; }\nbody:has(.node.hover) div.mermaidTooltip { opacity: 1 !important; }\n.nodeLabel a[title="Zoom"] { float: left; }\nbody:has(.nodeLabel b[title]:hover, .nodeLabel a[title]:hover) div.mermaidTooltip { visibility: hidden; }\n'),
		write(Stream, '.mermaid path.flowchart-link:hover { stroke: #060000 !important; stroke-width: 3px !important; }\n'),
		write(Stream, 'svg:has(.logtalk-svg-node:hover) :where(.logtalk-svg-node, .logtalk-svg-edge) { opacity: 0.22; }\n@media (prefers-reduced-motion: no-preference) {\n  svg :is(.logtalk-svg-node, .logtalk-svg-edge) { transition: opacity 120ms ease-out; }\n}\n</style>\n</head>\n<body>\n'),
		write(Stream, '<script type="module">\nimport mermaid from \'https://cdn.jsdelivr.net/npm/mermaid@12/dist/mermaid.esm.min.mjs\';\nwindow.noop = function() {};\n// keep tooltips, which Mermaid anchors at the node center, inside the window\ndocument.addEventListener(\'mouseover\', function() { var t = document.querySelector(\'.mermaidTooltip\'); if (t) { var m = window.scrollX + document.documentElement.clientWidth - t.offsetWidth - 4, l = parseFloat(t.style.left); if (l > m) { t.style.left = Math.max(window.scrollX, m) + \'px\'; } } });\nmermaid.initialize({ securityLevel: \'loose\', startOnLoad: false, htmlLabels: true, dompurifyConfig: { ALLOW_UNKNOWN_PROTOCOLS: true }, flowchart: { useMaxWidth: false } });\n'),
		write(Stream, 'const diagram = document.querySelector(\'.mermaid\');\n'),
		write(Stream, 'const selectors = diagram.textContent.matchAll(/^%% logtalk-hover: (svg:has[(][.][A-Za-z0-9_.,:() -]+)$/gm);\n'),
		write(Stream, 'const style = document.createElement(\'style\');\n'),
		write(Stream, 'style.textContent = Array.from(selectors, match => match[1] + \' { opacity: 1; }\').join(\'\\n\');\n'),
		write(Stream, 'document.head.appendChild(style);\n'),
		write(Stream, 'await mermaid.run({ nodes: [diagram] });\n'),
		write(Stream, '// The edge path and its label are rendered in separate SVG groups.\n'),
		write(Stream, 'for (const part of diagram.querySelectorAll(\'[data-id^="logtalk-svg-edge-"]\')) {\n'),
		write(Stream, '  const id = part.dataset.id;\n'),
		write(Stream, '  part.classList.add(\'logtalk-svg-edge\', id.slice(0, id.lastIndexOf(\'-\')));\n'),
		write(Stream, '}\n</script>\n'),
		write(Stream, '<pre class="mermaid">\n'),
		write(Stream, 'graph '),
		^^option(layout(Layout), Options),
		convert_layout(Layout, RankDir),
		write(Stream, RankDir),
		nl(Stream),
		write(Stream, 'classDef default stroke:#000,font-size:11pt\n'),
		write(Stream, 'classDef filled stroke:#000\n'),
		write(Stream, 'classDef dashed stroke:#000,stroke-dasharray: 5 5\n').

	convert_layout(top_to_bottom, 'TB').
	convert_layout(bottom_to_top, 'BT').
	convert_layout(left_to_right, 'LR').
	convert_layout(right_to_left, 'RL').

	diagram_label(Options, Label) :-
		^^option(title(Title), Options),
		^^option(description(Description), Options),
		(	Title \== '' ->
			atomic_list_concat([Title, ' - ', Description], Label0)
		;	Label0 = Description
		),
		(	^^option(date(true), Options),
			catch(os::date_time(Year, Month, Day, Hours, Minutes, _, _), _, fail) ->
			integer_to_padded_atom(Month, PaddedMonth),
			integer_to_padded_atom(Day, PaddedDay),
			integer_to_padded_atom(Hours, PaddedHours),
			integer_to_padded_atom(Minutes, PaddedMinutes),
			atomic_list_concat([Label0, '<br/ >Generated on ', Year, '-', PaddedMonth, '-', PaddedDay, ', ', PaddedHours, ':', PaddedMinutes, '<br/ >'], Label1)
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

	file_footer(Stream, _Identifier, Options) :-
		write(Stream, '</pre>\n<p>\n'),
		diagram_label(Options, Label),
		write(Stream, Label),
		write(Stream, '</p></body>\n</html>\n').

	graph_header(Stream, Identifier, Label, Kind, Options) :-
		graph_style_margin_color(Kind, _Style, _Margin, Color),
		write(Stream, 'subgraph '),
		write_safe_identifier(Stream, Identifier),
		write(Stream, ' ["'),
		(	member(url(URL), Options), URL \== '' ->
			write(Stream, '<a href=\''),
			write_html_escaped(Stream, URL, false),
			write(Stream, '\' title=\''),
			write_html_escaped(Stream, URL, false),
			write(Stream, '\'>'),
			write_html_escaped(Stream, Label, false),
			write(Stream, '</a>')
		;	member(tooltip(Tooltip), Options) ->
			write(Stream, '<span title=\''),
			write_html_escaped(Stream, Tooltip, false),
			write(Stream, '\'>'),
			write_html_escaped(Stream, Label, false),
			write(Stream, '</span>')
		;	write_html_escaped(Stream, Label, false)
		),
		write(Stream, '"]\nstyle '),
		write_safe_identifier(Stream, Identifier),
		write(Stream, ' fill:'),
		write(Stream, Color),
		nl(Stream).

	graph_footer(Stream, _Identifier, _Label, _Kind, _Options) :-
		write(Stream, 'end\n\n').

	graph_style_margin_color(rlibrary, rounded, 10, '#808080').
	graph_style_margin_color(libraries, rounded, 10, '#808080').
	graph_style_margin_color(library, rounded, 10, '#f5f5f5').
	graph_style_margin_color(rdirectory, rounded, 10, '#808080').
	graph_style_margin_color(directories, rounded, 10, '#808080').
	graph_style_margin_color(directory, rounded, 10, '#f5f5f5').
	graph_style_margin_color(files, rounded, 10, '#f5f5f5').
	graph_style_margin_color(file, rounded, 10, '#fffafa').
	graph_style_margin_color(external, rounded, 10, '#ffffff').
	graph_style_margin_color(entity, rounded, 10, '#fffafa').

	% nodes use the Mermaid 12 "id@{ shape: Shape, label: Label }" syntax with an
	% HTML label (bold title, optional italic caption, one line per content item);
	% label text is escaped using Mermaid entity codes; Mermaid lays out the diagram
	% using its default ELK layout engine
	node(Stream, Identifier, Label, Caption, Contents, Kind, Options) :-
		node_shape_style_color(Kind, Shape, Style, Color),
		^^write_node_hover_selector(Stream, '%%', []-Identifier, NodeClass),
		write_escaped_identifier(Stream, Identifier),
		write(Stream, '@{ shape: '),
		write(Stream, Shape),
		write(Stream, ', label: "'),
		(	member(zoom_url(Diagram), Options) ->
			normalize_zoom_url(Diagram, ZoomURL),
			write(Stream, '<a href=\''),
			write_html_escaped(Stream, ZoomURL, false),
			write(Stream, '\' title=\'Zoom\'>&#128269;</a><br/>')
		;	true
		),
		write(Stream, '<b'),
		(	member(comment(Comment), Options),
			Comment \== '',
			(	^^option(url(URL), Options),
				URL \== '' ->
				LabelTooltip = URL
			;	member(tooltip(Tooltip), Options),
				Tooltip \== '',
				LabelTooltip = Tooltip
			) ->
			write(Stream, ' title=\''),
			write_html_escaped(Stream, LabelTooltip, false),
			write(Stream, '\'')
		;	true
		),
		write(Stream, '><u>'),
		write_html_escaped(Stream, Label, false),
		write(Stream, '</u></b>'),
		(	^^option(node_type_captions(true), Options),
			Caption \== '' ->
			write(Stream, '<br/><i>'),
			write_html_escaped(Stream, Caption, false),
			write(Stream, '</i>')
		;	true
		),
		write_node_lines(Contents, Stream),
		(	member(metrics_overlay(Ce,Ca,I,A,D), Options) ->
			write(Stream, '<br/><i>Ce: '),
			write_html_escaped(Stream, Ce, false),
			write(Stream, ' Ca: '),
			write_html_escaped(Stream, Ca, false),
			write(Stream, '</i><br/><i>I: '),
			write_html_escaped(Stream, I, false),
			write(Stream, ' A: '),
			write_html_escaped(Stream, A, false),
			write(Stream, ' D: '),
			write_html_escaped(Stream, D, false),
			write(Stream, '</i>')
		;	true
		),
		write(Stream, '" }\nclass '),
		write_escaped_identifier(Stream, Identifier),
		write(Stream, ' '),
		write(Stream, Style),
		nl(Stream),
		write(Stream, 'class '),
		write_escaped_identifier(Stream, Identifier),
		write(Stream, ' logtalk-svg-node'),
		nl(Stream),
		write(Stream, 'class '),
		write_escaped_identifier(Stream, Identifier),
		write(Stream, ' '),
		write(Stream, NodeClass),
		nl(Stream),
		node_click(Stream, Identifier, Options),
		write(Stream, 'style '),
		write_escaped_identifier(Stream, Identifier),
		write(Stream, ' fill:'),
		write(Stream, Color),
		nl(Stream).

	% clickable nodes: a URL, with an optional tooltip, becomes a link; a tooltip
	% alone must use the callback form as a single quoted string is always read
	% by Mermaid as a link; the "noop" callback is defined in the page header
	node_click(Stream, Identifier, Options) :-
		(	member(comment(Comment), Options),
			Comment \== '' ->
			NodeTooltip = Comment,
			CommentTooltip = true
		;	^^option(url(URL), Options),
			URL \== '' ->
			NodeTooltip = URL,
			CommentTooltip = false
		;	member(tooltip(Tooltip), Options),
			Tooltip \== '' ->
			NodeTooltip = Tooltip,
			CommentTooltip = false
		;	NodeTooltip = '',
			CommentTooltip = false
		),
		(	^^option(url(URL), Options),
			URL \== '' ->
			write(Stream, 'click '),
			write_escaped_identifier(Stream, Identifier),
			write(Stream, ' "'),
			write_html_escaped(Stream, URL, false),
			write(Stream, '"'),
			(	NodeTooltip \== '' ->
				write(Stream, ' "'),
				write_node_tooltip(Stream, NodeTooltip, CommentTooltip),
				write(Stream, '"')
			;	true
			),
			nl(Stream)
		;	NodeTooltip \== '' ->
			write(Stream, 'click '),
			write_escaped_identifier(Stream, Identifier),
			write(Stream, ' noop "'),
			write_node_tooltip(Stream, NodeTooltip, CommentTooltip),
			write(Stream, '"'),
			nl(Stream)
		;	true
		).

	% entities belonging to the file or library being documented
	node_shape_style_color(prototype, rect, filled, '#fff8dc').
	node_shape_style_color(class, rect, filled, '#ffff00').
	node_shape_style_color(instance, rect, filled, '#ffff00').
	node_shape_style_color(instance_and_class, rect, filled, '#ffff00').
	node_shape_style_color(protocol, 'notch-rect', filled, '#7fffd4').
	node_shape_style_color(category, 'lin-rect', filled, '#00ffff').
	node_shape_style_color(module, 'tag-rect', filled, '#dda0dd').
	node_shape_style_color(file, rect, filled, '#30d5c8').
	node_shape_style_color(directory, 'tag-rect', filled, '#ff8c69').
	node_shape_style_color(library, 'tag-rect', filled, '#ff8c69').
	% external entities to the file or library being documented
	node_shape_style_color(external_prototype, rect, dashed, '#f5f5dc').
	node_shape_style_color(external_class, rect, dashed, '#daa520').
	node_shape_style_color(external_instance, rect, dashed, '#daa520').
	node_shape_style_color(external_instance_and_class, rect, dashed, '#daa520').
	node_shape_style_color(external_protocol, 'notch-rect', dashed, '#7fffd4').
	node_shape_style_color(external_category, 'lin-rect', dashed, '#00ffff').
	node_shape_style_color(external_module, 'tag-rect', dashed, '#d8bfd8').
	node_shape_style_color(external_file, rect, dashed, '#87ceeb').
	node_shape_style_color(external_directory, 'tag-rect', dashed, '#fa8072').
	node_shape_style_color(external_library, 'tag-rect', dashed, '#fa8072').
	% predicates of the entities being documented
	node_shape_style_color(directive, rect, filled, '#ffe4c4').
	node_shape_style_color(predicate, rect, filled, '#fff8dc').
	node_shape_style_color(public_predicate, rect, filled, '#00ff00').
	node_shape_style_color(protected_predicate, rect, filled, '#ffff00').
	node_shape_style_color(private_predicate, rect, filled, '#ff0000').
	node_shape_style_color(local_predicate, rect, filled, '#fff8dc').
	node_shape_style_color(multifile_predicate, rect, filled, '#87ceeb').
	node_shape_style_color(exported_predicate, rect, filled, '#00ff00').
	% external predicates to the entities being documented
	node_shape_style_color(external_predicate, rect, dashed, '#f5f5dc').

	edge(Stream, Start, End, Labels, Kind, Options) :-
		retract(edge_index_(N)),
		N1 is N + 1,
		asserta(edge_index_(N1)),
		vertex_node(Start, Source),
		vertex_node(End, Destination),
		^^write_edge_hover_selectors(Stream, '%%', []-Source, []-Destination, EdgeClass),
		write_vertex(Start, Stream),
		write(Stream, ' '),
		write(Stream, EdgeClass),
		write(Stream, '-'),
		write(Stream, N),
		write(Stream, '@'),
		edge_arrow(Kind, ArrowHead),
		write(Stream, ArrowHead),
		write(Stream, ' |'),
		write_edge_lines(Labels, Stream),
		write(Stream, '| '),
		write_vertex(End, Stream),
		nl(Stream),
		(	^^option(url(URL), Options),
			URL \== '' ->
			write(Stream, 'click '),
			write_vertex(Start, Stream),
			write(Stream, '-->'),
			write_vertex(End, Stream),
			write(Stream, ' "'),
			write(Stream, URL),
			write(Stream, '"'),
			(	member(tooltip(Tooltip), Options) ->
				write(Stream, ' "'),
				write(Stream, Tooltip),
				write(Stream, '"')
			;	true
			),
			nl(Stream)
		;	true
		),
		(	member(color(Color), Options) ->
			write(Stream, 'linkStyle '),
			write(Stream, N),
			write(Stream, ' stroke:'),
			write(Stream, Color),
			write(Stream, ',stroke-width:2px'),
			nl(Stream)
		;	true
		).

	write_vertex(Vertex, Stream) :-
		vertex_node(Vertex, Node),
		write_escaped_identifier(Stream, Node).

	vertex_node(_-Node, Node) :-
		!.
	vertex_node(Node, Node).

	% entity relations
	edge_arrow(extends_object, '-->').
	edge_arrow(extends_protocol, '-->').
	edge_arrow(extends_category, '-->').
	edge_arrow(instantiates_class, '-->').
	edge_arrow(specializes_class, '-->').
	edge_arrow(implements_protocol, '--o').
	edge_arrow(imports_category, '--x').
	edge_arrow(complements_object, '--x').
	% multifile predicates
	edge_arrow(provides_clauses, '-->').
	% cross-referencing predicate calls
	edge_arrow(calls_predicate, '-->').
	edge_arrow(calls_super_predicate, '-->').
	edge_arrow(calls_self_predicate, '-->').
	% dynamic predicate updates
	edge_arrow(updates_predicate, '--o').
	edge_arrow(updates_this_predicate, '--o').
	edge_arrow(updates_self_predicate, '--o').
	% file relations
	edge_arrow(depends_on_file, '-->').
	edge_arrow(loads_file, '-->').
	edge_arrow(includes_file, '-->').
	% directory relations
	edge_arrow(depends_on_directory, '-->').
	edge_arrow(loads_directory, '-->').
	% library relations
	edge_arrow(depends_on_library, '-->').
	edge_arrow(loads_library, '-->').

	% node and edge identifiers are written between single quotes; subgraph
	% identifiers are written as is; in both cases, only characters that are safe
	% in a Mermaid identifier are kept (any other character, e.g. ^ ~ | = < > @ ; [
	% ] { } or a space, would be a syntax error or would silently split the
	% identifier) and all other characters are replaced by their character code
	% between underscores, which keeps distinct identifiers distinct
	write_escaped_identifier(Stream, Identifier) :-
		put_char(Stream, '\''),
		write_safe_identifier(Stream, Identifier),
		put_char(Stream, '\'').

	write_safe_identifier(Stream, Identifier) :-
		write_term_to_chars(Identifier, Chars, [quoted(false)]),
		write_safe_chars(Chars, Stream).

	write_safe_chars([], _).
	write_safe_chars([Char| Chars], Stream) :-
		char_code(Char, Code),
		(	safe_identifier_code(Code) ->
			put_char(Stream, Char)
		;	write(Stream, '_'),
			write(Stream, Code),
			write(Stream, '_')
		),
		write_safe_chars(Chars, Stream).

	% letters, digits, underscore, slash, and period
	safe_identifier_code(Code) :-
		Code >= 0'a, Code =< 0'z, !.
	safe_identifier_code(Code) :-
		Code >= 0'A, Code =< 0'Z, !.
	safe_identifier_code(Code) :-
		Code >= 0'0, Code =< 0'9, !.
	safe_identifier_code(0'_).
	safe_identifier_code(0'/).
	safe_identifier_code(0'.).

	normalize_zoom_url(ZoomURL, NormalizedZoomURL) :-
		(	atom(ZoomURL),
			atom_concat(Base, '.svg', ZoomURL) ->
			atom_concat(Base, '.html', NormalizedZoomURL)
		;	NormalizedZoomURL = ZoomURL
		).

	write_node_lines([], _).
	write_node_lines([Line| Lines], Stream) :-
		write(Stream, '<br/>'),
		write_html_escaped(Stream, Line, true),
		write_node_lines(Lines, Stream).

	% writes a term as text safe for use inside a Mermaid double-quoted HTML label
	% (or URL/tooltip string) by using Mermaid entity codes for the characters
	% that would otherwise be interpreted as markup, as string delimiters, or as
	% escape sequences (the label is a double-quoted string in the @{ ... } syntax)
	write_html_escaped(Stream, Term, Quoted) :-
		write_term_to_chars(Term, Chars, [quoted(Quoted)]),
		write_html_escaped_chars(Chars, Stream).

	write_html_escaped_chars([], _).
	write_html_escaped_chars([Char| Chars], Stream) :-
		(	html_entity(Char, Entity) ->
			write(Stream, Entity)
		;	put_char(Stream, Char)
		),
		write_html_escaped_chars(Chars, Stream).

	html_entity('#',  '#35;').
	html_entity('<',  '#lt;').
	html_entity('>',  '#gt;').
	html_entity('&',  '#amp;').
	html_entity('"',  '#quot;').
	html_entity('\\',  '#92;').
	html_entity('\'', '#39;').
	html_entity('\n', '#10;').
	html_entity('\r', '#13;').
	html_entity('\t', '#9;').

	write_node_tooltip(Stream, Tooltip, true) :-
		write_term_to_chars(Tooltip, Chars, [quoted(false)]),
		write_node_tooltip_chars(Chars, Stream).
	write_node_tooltip(Stream, Tooltip, false) :-
		write_html_escaped(Stream, Tooltip, false).

	write_node_tooltip_chars([], _).
	write_node_tooltip_chars([Char| Chars], Stream) :-
		(	Char == ('<') ->
			write(Stream, '#amp;lt;')
		;	Char == ('>') ->
			write(Stream, '#amp;gt;')
		;	Char == '&' ->
			write(Stream, '#amp;amp;')
		;	html_entity(Char, Entity) ->
			write(Stream, Entity)
		;	put_char(Stream, Char)
		),
		write_node_tooltip_chars(Chars, Stream).

	write_edge_lines([], _).
	write_edge_lines([Line| Lines], Stream) :-
		write_edge_lines(Lines, Line, Stream).

	write_edge_lines([], Line, Stream) :-
		write(Stream, Line).
	write_edge_lines([Next| Lines], Line, Stream) :-
		write(Stream, Line),
		nl(Stream),
		write_edge_lines(Lines, Next, Stream).

:- end_object.
