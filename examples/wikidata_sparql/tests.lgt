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


:- object(tests,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Tests for the Wikidata SPARQL example.'
	]).

	cover(wikidata_sparql).

	test(multilingual_fallback, deterministic(JSON == {
		head-{vars-[label]},
		results-{bindings-[{label-{type-literal, value-'Douglas Adams', 'xml:lang'-mul}}]}
	})) :-
		mock_wikidata_store::clear,
		mock_wikidata_store::add(t(iri('http://www.wikidata.org/entity/Q42'), iri('http://www.w3.org/2000/01/rdf-schema#label'), lang_literal('Bengali label', bn))),
		mock_wikidata_store::add(t(iri('http://www.wikidata.org/entity/Q42'), iri('http://www.w3.org/2000/01/rdf-schema#label'), lang_literal('Douglas Adams', mul))),
		mock_wikidata_sparql::douglas_adams_label(JSON).

	test(english_preferred_to_multilingual, deterministic(JSON == {
		head-{vars-[label]},
		results-{bindings-[{label-{type-literal, value-'English label', 'xml:lang'-en}}]}
	})) :-
		mock_wikidata_store::clear,
		mock_wikidata_store::add(t(iri('http://www.wikidata.org/entity/Q42'), iri('http://www.w3.org/2000/01/rdf-schema#label'), lang_literal('Multilingual label', mul))),
		mock_wikidata_store::add(t(iri('http://www.wikidata.org/entity/Q42'), iri('http://www.w3.org/2000/01/rdf-schema#label'), lang_literal('English label', en))),
		mock_wikidata_sparql::douglas_adams_label(JSON).

	test(no_english_or_multilingual_label, deterministic(JSON == {
		head-{vars-[label]},
		results-{bindings-[]}
	})) :-
		mock_wikidata_store::clear,
		mock_wikidata_store::add(t(iri('http://www.wikidata.org/entity/Q42'), iri('http://www.w3.org/2000/01/rdf-schema#label'), lang_literal('Bengali label', bn))),
		mock_wikidata_sparql::douglas_adams_label(JSON).

	test(endpoint_error_propagates, error(resource_error(mock_endpoint))) :-
		failing_wikidata_sparql::douglas_adams_label(_).

:- end_object.
