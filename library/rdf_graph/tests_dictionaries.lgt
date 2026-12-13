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


:- object(tests_avltree,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-07,
		comment is 'Unit tests for the "rdf_graph" library using the AVL tree dictionary representation.'
	]).

	:- uses([
		rdf_graph(avltree) as graph,
		unweighted_directed_graph(avltree) as directed_graph
	]).


	:- include(tests).

:- end_object.


:- object(tests_rbtree,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'Unit tests for the "rdf_graph" library using the Red-Black tree dictionary representation.'
	]).

	:- uses([
		rdf_graph(rbtree) as graph,
		unweighted_directed_graph(rbtree) as directed_graph
	]).

	:- include(tests).

:- end_object.


:- object(tests_bintree,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'Unit tests for the "rdf_graph" library using the binary tree dictionary representation.'
	]).

	:- uses([
		rdf_graph(bintree) as graph,
		unweighted_directed_graph(bintree) as directed_graph
	]).

	:- include(tests).

:- end_object.


:- object(tests_splaytree,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'Unit tests for the "rdf_graph" library using the splay tree dictionary representation.'
	]).

	:- uses([
		rdf_graph(splaytree) as graph,
		unweighted_directed_graph(splaytree) as directed_graph
	]).

	:- include(tests).

:- end_object.


:- object(tests_two3tree,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'Unit tests for the "rdf_graph" library using the 2-3 tree dictionary representation.'
	]).

	:- uses([
		rdf_graph(two3tree) as graph,
		unweighted_directed_graph(two3tree) as directed_graph
	]).

	:- include(tests).

:- end_object.


:- object(tests_codes,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'Tests using code-list literal lexical forms.'
	]).

	test(codes_graph_null_literal, true) :-
		Statement = t(iri('http://e/s'), iri('http://e/p'), lang_literal([0, 0xE9], en)),
		rdf_graph(avltree, codes)::new(Graph),
		rdf_graph(avltree, codes)::add(Graph, Statement, Updated),
		rdf_graph(avltree, codes)::match(Updated, Statement).


:- end_object.
