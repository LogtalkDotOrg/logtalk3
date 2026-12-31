%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 2017-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-FileCopyrightText: 2017 Ebrahim Azarisooreh <ebrahim.azarisooreh@gmail.com>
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


:- object(coupling_metric,
	imports((code_metrics_utilities, code_metric))).

	:- info([
		version is 0:15:1,
		author is 'Ebrahim Azarisooreh and Paulo Moura',
		date is 2026-12-31,
		comment is 'Computes entity efferent coupling, afferent coupling, instability, abstractness, and distance from the main sequence.',
		remarks is [
			'Efferent coupling (Ce)' - 'Number of entities that an entity depends on.',
			'Afferent coupling (Ca)' - 'Number of entities that depend on an entity.',
			'Instability (I)' - 'Computed as ``Ce / (Ce + Ca)``. Measures the entity resilience to change. Ranging from 0 to 1, with 0 indicating a maximally stable entity and 1 indicating a maximally unstable entity. Ideally, an entity is either maximally stable or maximally unstable.',
			'Abstractness (A)' - 'Computed as the ratio between the number of static predicates with scope directives without a local definition and the number of static predicates with scope directives. Measures the rigidity of an entity. Ranging from 0 to 1, with 0 indicating a fully concrete entity and 1 indicating a fully abstract entity.',
			'Distance from main sequence (D)' - 'Computed as ``abs(A + I - 1)``. Measures how far an entity is from the idealized line ``A + I = 1``. Ranging from 0 to 1, with 0 indicating the entity is on the main sequence and 1 indicating it is as far as possible (either maximally abstract and stable, or maximally concrete and unstable).',
			'Entity score' - 'Represented as the compound term ``ce_ca_i_a_d(Ce,Ca,I,A,D)``.',
			'Dependencies count' - 'Includes direct entity relations plus calls or dynamic updates to predicates in external objects or categories.'
		]
	]).

	:- uses(list, [
		length/2, member/2, memberchk/2
	]).

	entity_score(Entity, ce_ca_i_a_d(Efferent,Afferent,Instability,Abstractness,Distance)) :-
		(	var(Entity) ->
			^^current_entity(Entity)
		;	true
		),
		^^entity_kind(Entity, Kind),
		efferent_coupling(Kind, Entity, Efferent),
		afferent_coupling(Kind, Entity, Afferent),
		(	Efferent =:= 0 ->
			Instability = 0.0
		;	Instability is float(Efferent / (Efferent + Afferent))
		),
		abstractness(Kind, Entity, Abstractness),
		Distance is abs(Abstractness + Instability - 1.0).

	% count each entity once, independent of its parameter values and
	% of the number of relations, calls, and updates involving it
	efferent_coupling(Kind, Entity, Score) :-
		findall(
			Functor/Arity,
			(	dependency(Kind, Entity, Dependency),
				functor(Dependency, Functor, Arity)
			),
			Dependencies
		),
		sort(Dependencies, Distinct),
		length(Distinct, Score).

	dependency(Kind, Entity, Ancestor) :-
		^^ancestor(Kind, Entity, _, Ancestor).
	dependency(Kind, Entity, Target) :-
		Kind \== protocol,
		(	^^entity_calls(Entity, _, Call)
		;	^^entity_updates(Entity, _, Call)
		),
		external_target(Call, Entity, Target).

	external_target(Target::_/_, Entity, Target) :-
		% exclude explicit self messages
		functor(Entity, Functor, Arity),
		\+ functor(Target, Functor, Arity).
	external_target(':'(Module,_/_), _, Module) :-
		atom(Module).

	afferent_coupling(Kind, Entity, Score) :-
		functor(Entity, Name, NumberOfParameters),
		functor(Template, Name, NumberOfParameters),
		findall(
			Functor/Arity,
			(	dependent(Kind, Template, Dependent),
				functor(Dependent, Functor, Arity)
			),
			Dependents
		),
		sort(Dependents, Distinct),
		length(Distinct, Score).

	dependent(protocol, Protocol, Entity) :-
		implements_protocol(Entity, Protocol).
	dependent(protocol, Protocol, Descendant) :-
		extends_protocol(Descendant, Protocol).
	dependent(category, Category, Object) :-
		imports_category(Object, Category).
	dependent(category, Category, Descendant) :-
		extends_category(Descendant, Category).
	dependent(category, Category, Object) :-
		complements_object(Category, Object).
	dependent(object, Object, Prototype) :-
		extends_object(Prototype, Object).
	dependent(object, Object, Instance) :-
		instantiates_class(Instance, Object),
		Instance \= Object.
	dependent(object, Object, Subclass) :-
		specializes_class(Subclass, Object).
	dependent(object, Object, Entity) :-
		functor(Object, Functor, Arity),
		(	object_property(Entity, calls(Target::_, _))
		;	category_property(Entity, calls(Target::_, _))
		;	object_property(Entity, updates(Target::_, _))
		;	category_property(Entity, updates(Target::_, _))
		),
		nonvar(Target),
		functor(Target, Functor, Arity),
		\+ functor(Entity, Functor, Arity).

	% abstractness

	abstractness(protocol, _, 1.0).
	abstractness(category, Entity, Abstractness) :-
		findall(
			DeclaredPredicate,
			(	category_property(Entity, declares(DeclaredPredicate, Properties)),
				memberchk(static, Properties)
			),
			DeclaredPredicates
		),
		length(DeclaredPredicates, Declared),
		findall(
			DefinedPredicate,
			(	member(DefinedPredicate, DeclaredPredicates),
				category_property(Entity, defines(DefinedPredicate, DefinesProperties)),
				\+ member(auxiliary, DefinesProperties)
			),
			DefinedPredicates
		),
		length(DefinedPredicates, Defined),
		(	Declared =:= 0 ->
			Abstractness is 0.0
		;	Abstractness is float((Declared - Defined) / Declared)
		).
	abstractness(object, Entity, Abstractness) :-
		findall(
			DeclaredPredicate,
			(	object_property(Entity, declares(DeclaredPredicate, Properties)),
				memberchk(static, Properties)
			),
			DeclaredPredicates
		),
		length(DeclaredPredicates, Declared),
		findall(
			DefinedPredicate,
			(	member(DefinedPredicate, DeclaredPredicates),
				object_property(Entity, defines(DefinedPredicate, DefinesProperties)),
				\+ member(auxiliary, DefinesProperties)
			),
			DefinedPredicates
		),
		length(DefinedPredicates, Defined),
		(	Declared =:= 0 ->
			Abstractness is 0.0
		;	Abstractness is float((Declared - Defined) / Declared)
		).

	format_entity_score(_Entity, ce_ca_i_a_d(Efferent,Afferent,Instability,Abstractness,Distance)) -->
		['Efferent coupling: ~w'-[Efferent], nl],
		['Afferent coupling: ~w'-[Afferent], nl],
		['Instability: ~w'-[Instability], nl],
		['Abstractness: ~w'-[Abstractness], nl],
		['Distance from main sequence: ~w'-[Distance], nl].

:- end_object.
