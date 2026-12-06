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


:- object(owl_vocabulary,
	imports(rdf_vocabulary_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'OWL 2 vocabulary (``owl:`` namespace) with the classes and properties used in OWL 2 RDF graphs.'
	]).

	prefix(owl).

	namespace('http://www.w3.org/2002/07/owl#').

	local_name('AllDifferent').
	local_name('AllDisjointClasses').
	local_name('AllDisjointProperties').
	local_name('Annotation').
	local_name('AnnotationProperty').
	local_name('AsymmetricProperty').
	local_name('Axiom').
	local_name('Class').
	local_name('DataRange').
	local_name('DatatypeProperty').
	local_name('DeprecatedClass').
	local_name('DeprecatedProperty').
	local_name('FunctionalProperty').
	local_name('InverseFunctionalProperty').
	local_name('IrreflexiveProperty').
	local_name('NamedIndividual').
	local_name('NegativePropertyAssertion').
	local_name('Nothing').
	local_name('ObjectProperty').
	local_name('Ontology').
	local_name('OntologyProperty').
	local_name('ReflexiveProperty').
	local_name('Restriction').
	local_name('SymmetricProperty').
	local_name('Thing').
	local_name('TransitiveProperty').
	local_name(allValuesFrom).
	local_name(annotatedProperty).
	local_name(annotatedSource).
	local_name(annotatedTarget).
	local_name(assertionProperty).
	local_name(backwardCompatibleWith).
	local_name(bottomDataProperty).
	local_name(bottomObjectProperty).
	local_name(cardinality).
	local_name(complementOf).
	local_name(datatypeComplementOf).
	local_name(deprecated).
	local_name(differentFrom).
	local_name(disjointUnionOf).
	local_name(disjointWith).
	local_name(distinctMembers).
	local_name(equivalentClass).
	local_name(equivalentProperty).
	local_name(hasKey).
	local_name(hasSelf).
	local_name(hasValue).
	local_name(imports).
	local_name(incompatibleWith).
	local_name(intersectionOf).
	local_name(inverseOf).
	local_name(maxCardinality).
	local_name(maxQualifiedCardinality).
	local_name(members).
	local_name(minCardinality).
	local_name(minQualifiedCardinality).
	local_name(onClass).
	local_name(onDataRange).
	local_name(onDatatype).
	local_name(onProperties).
	local_name(onProperty).
	local_name(oneOf).
	local_name(priorVersion).
	local_name(propertyChainAxiom).
	local_name(propertyDisjointWith).
	local_name(qualifiedCardinality).
	local_name(rational).
	local_name(real).
	local_name(sameAs).
	local_name(someValuesFrom).
	local_name(sourceIndividual).
	local_name(targetIndividual).
	local_name(targetValue).
	local_name(topDataProperty).
	local_name(topObjectProperty).
	local_name(unionOf).
	local_name(versionIRI).
	local_name(versionInfo).
	local_name(withRestrictions).

:- end_object.
