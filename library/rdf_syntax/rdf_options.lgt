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


:- category(rdf_options,
	extends(options)).

	:- info([
		version is 2:0:1,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'Default and valid options of the RDF syntax parsers and serializers (see the ``rdf_parser_protocol`` and ``rdf_serializer_protocol`` protocols) using the ``options`` library. The parser and serializer categories extend this category, which means that the objects that implement a syntax provide the ``options`` library predicates.',
		remarks is [
			'Options' - 'The parser options are ``version/1``, ``base/1``, ``bnode_prefix/1``, ``bnode_labels/1``, ``validate_iris/1``, and ``validate_datatypes/1``. The serializer options are ``order/1``, ``version/1``, ``base/1``, ``prefixes/1``, ``pretty/1``, and ``directive_style/1``. All the options are valid for both parsers and serializers: the options that do not apply are ignored, with the exception of the ``version/1`` option value ``''1.2-basic''``, which is rejected by the serializers.'
		]
	]).

	:- uses(list, [
		memberchk/2
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	default_option(version(auto)).
	default_option(bnode_prefix(b)).
	default_option(bnode_labels(rename)).
	default_option(validate_iris(true)).
	default_option(validate_datatypes(false)).
	default_option(order(insertion)).
	default_option(prefixes([])).
	default_option(pretty(false)).
	default_option(directive_style(turtle)).

	valid_option(version(Version)) :-
		atom(Version),
		memberchk(Version, [auto, '1.1', '1.2', '1.2-basic']).
	valid_option(base(Base)) :-
		atom(Base),
		catch(rdf::new_iri(Base, _), _, fail).
	valid_option(bnode_prefix(Prefix)) :-
		atom(Prefix),
		atomic_list_concat([Prefix, '1'], Label),
		catch(rdf::new_bnode(Label, _), _, fail).
	valid_option(bnode_labels(Mode)) :-
		once((Mode == rename; Mode == keep)).
	valid_option(validate_iris(Boolean)) :-
		once((Boolean == true; Boolean == false)).
	valid_option(validate_datatypes(Boolean)) :-
		once((Boolean == true; Boolean == false)).
	valid_option(order(Order)) :-
		once((Order == insertion; Order == sorted)).
	valid_option(prefixes(Prefixes)) :-
		prefix_list(Prefixes).
	valid_option(pretty(Boolean)) :-
		once((Boolean == true; Boolean == false)).
	valid_option(directive_style(Style)) :-
		once((Style == turtle; Style == sparql; Style == none)).

	prefix_list(Prefixes) :-
		nonvar(Prefixes),
		prefix_list_(Prefixes).

	prefix_list_([]).
	prefix_list_([Prefix-Namespace| Prefixes]) :-
		atom(Prefix),
		atom(Namespace),
		prefix_list(Prefixes).

:- end_category.
