%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(dempster_shafer,
	implements(mass_function_protocol),
	imports(options)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Portable Dempster-Shafer mass functions, measures, discounting, conditioning, and probability transforms.'
	]).

	:- public(operation_tolerance/4).
	:- mode(operation_tolerance(+mass_function, +mass_function, -float, +list(compound)), one_or_error).
	:- info(operation_tolerance/4, [
		comment is 'Returns the explicit operation tolerance or the maximum stored tolerance of two operands.',
		argnames is ['MassFunction1', 'MassFunction2', 'Tolerance', 'Options'],
		exceptions is [
			'An operand is insufficiently instantiated' - instantiation_error,
			'An operand is not a valid mass function' - domain_error(mass_function, 'MassFunction'),
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(operation_tolerance/3).
	:- mode(operation_tolerance(+list(mass_function), -float, +list(compound)), one_or_error).
	:- info(operation_tolerance/3, [
		comment is 'Returns the explicit operation tolerance or the maximum stored tolerance in a mass-function list.',
		argnames is ['MassFunctions', 'Tolerance', 'Options'],
		exceptions is [
			'``MassFunctions`` is insufficiently instantiated' - instantiation_error,
			'``MassFunctions`` is empty or not a list' - type_error(list, 'MassFunctions'),
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(belief/3).
	:- mode(belief(+list(ground), +mass_function, -number), one_or_error).
	:- info(belief/3, [
		comment is 'Computes the belief of a subset.',
		argnames is ['Subset', 'MassFunction', 'Belief'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'``Subset`` is not a list or the mass function is malformed' - type_error(list, 'Subset'),
			'``Subset`` contains an element outside the frame' - domain_error(invalid_subset, 'Element')
		]
	]).

	:- public(plausibility/3).
	:- mode(plausibility(+list(ground), +mass_function, -number), one_or_error).
	:- info(plausibility/3, [
		comment is 'Computes the plausibility of a subset.',
		argnames is ['Subset', 'MassFunction', 'Plausibility'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'``Subset`` is not a list or the mass function is malformed' - type_error(list, 'Subset'),
			'``Subset`` contains an element outside the frame' - domain_error(invalid_subset, 'Element')
		]
	]).

	:- public(commonality/3).
	:- mode(commonality(+list(ground), +mass_function, -number), one_or_error).
	:- info(commonality/3, [
		comment is 'Computes the commonality of a subset.',
		argnames is ['Subset', 'MassFunction', 'Commonality'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'``Subset`` is not a list or the mass function is malformed' - type_error(list, 'Subset'),
			'``Subset`` contains an element outside the frame' - domain_error(invalid_subset, 'Element')
		]
	]).

	:- public(doubt/3).
	:- mode(doubt(+list(ground), +mass_function, -number), one_or_error).
	:- info(doubt/3, [
		comment is 'Computes the belief in the complement of a subset.',
		argnames is ['Subset', 'MassFunction', 'Doubt'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'``Subset`` is not a list or the mass function is malformed' - type_error(list, 'Subset'),
			'``Subset`` contains an element outside the frame' - domain_error(invalid_subset, 'Element')
		]
	]).

	:- public(interval/3).
	:- mode(interval(+list(ground), +mass_function, -pair), one_or_error).
	:- info(interval/3, [
		comment is 'Returns the belief-plausibility interval of a subset.',
		argnames is ['Subset', 'MassFunction', 'Interval'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'``Subset`` or the mass function is malformed' - type_error(list, 'Subset'),
			'``Subset`` contains an element outside the frame' - domain_error(invalid_subset, 'Element')
		]
	]).

	:- public(belief_table/2).
	:- mode(belief_table(+mass_function, -list(pair)), one_or_error).
	:- info(belief_table/2, [
		comment is 'Returns the bounded full subset-lattice belief table.',
		argnames is ['MassFunction', 'BeliefTable'],
		exceptions is [
			'``MassFunction`` is insufficiently instantiated' - instantiation_error,
			'``MassFunction`` is malformed or open-world' - domain_error(open_world_mass_function, 'World'),
			'The lattice exceeds the configured frame or subset bound' - domain_error(lattice_bound, 'Size')
		]
	]).

	:- public(belief_table/3).
	:- mode(belief_table(+mass_function, -list(pair), +list(compound)), one_or_error).
	:- info(belief_table/3, [
		comment is 'Returns the full belief table using explicit lattice bounds and tolerance.',
		argnames is ['MassFunction', 'BeliefTable', 'Options'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'The mass function is open-world or the lattice exceeds a bound' - domain_error(lattice_bound, 'Size'),
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(commonality_table/2).
	:- mode(commonality_table(+mass_function, -list(pair)), one_or_error).
	:- info(commonality_table/2, [
		comment is 'Returns the bounded full subset-lattice commonality table.',
		argnames is ['MassFunction', 'CommonalityTable'],
		exceptions is [
			'``MassFunction`` is insufficiently instantiated' - instantiation_error,
			'``MassFunction`` is malformed or open-world' - domain_error(open_world_mass_function, 'World'),
			'The lattice exceeds the configured frame or subset bound' - domain_error(lattice_bound, 'Size')
		]
	]).

	:- public(commonality_table/3).
	:- mode(commonality_table(+mass_function, -list(pair), +list(compound)), one_or_error).
	:- info(commonality_table/3, [
		comment is 'Returns the full commonality table using explicit lattice bounds and tolerance.',
		argnames is ['MassFunction', 'CommonalityTable', 'Options'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'The mass function is open-world or the lattice exceeds a bound' - domain_error(lattice_bound, 'Size'),
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(mass_from_belief/3).
	:- mode(mass_from_belief(+list(ground), +list(pair), -mass_function), one_or_error).
	:- info(mass_from_belief/3, [
		comment is 'Recovers a closed-world mass function from a complete belief table by Möbius inversion.',
		argnames is ['Frame', 'BeliefTable', 'MassFunction'],
		exceptions is [
			'An input or table value is insufficiently instantiated' - instantiation_error,
			'``Frame`` or ``BeliefTable`` is not a list' - type_error(list, 'List'),
			'The table is incomplete, duplicated, invalid, or yields a negative/non-normal mass' - domain_error(lattice_table, 'Term')
		]
	]).

	:- public(mass_from_belief/4).
	:- mode(mass_from_belief(+list(ground), +list(pair), -mass_function, +list(compound)), one_or_error).
	:- info(mass_from_belief/4, [
		comment is 'Recovers a mass function from a complete belief table using the given options.',
		argnames is ['Frame', 'BeliefTable', 'MassFunction', 'Options'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'``Frame`` or ``BeliefTable`` is not a list' - type_error(list, 'List'),
			'An entry is not a ``Subset-Value`` pair' - type_error(pair, 'Entry'),
			'The table is incomplete or duplicated' - domain_error(lattice_table, 'Table'),
			'A lattice value or reconstructed mass is invalid' - domain_error(mass, 'Mass'),
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(mass_from_commonality/3).
	:- mode(mass_from_commonality(+list(ground), +list(pair), -mass_function), one_or_error).
	:- info(mass_from_commonality/3, [
		comment is 'Recovers a closed-world mass function from a complete commonality table by Möbius inversion.',
		argnames is ['Frame', 'CommonalityTable', 'MassFunction'],
		exceptions is [
			'An input or table value is insufficiently instantiated' - instantiation_error,
			'``Frame`` or ``CommonalityTable`` is not a list' - type_error(list, 'List'),
			'The table is incomplete, duplicated, invalid, or yields an invalid mass' - domain_error(lattice_table, 'Term')
		]
	]).

	:- public(mass_from_commonality/4).
	:- mode(mass_from_commonality(+list(ground), +list(pair), -mass_function, +list(compound)), one_or_error).
	:- info(mass_from_commonality/4, [
		comment is 'Recovers a mass function from a complete commonality table using the given options.',
		argnames is ['Frame', 'CommonalityTable', 'MassFunction', 'Options'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'``Frame`` or ``CommonalityTable`` is not a list' - type_error(list, 'List'),
			'An entry is not a ``Subset-Value`` pair' - type_error(pair, 'Entry'),
			'The table is incomplete or duplicated' - domain_error(lattice_table, 'Table'),
			'A lattice value or reconstructed mass is invalid' - domain_error(mass, 'Mass'),
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(discount/3).
	:- mode(discount(+mass_function, +number, -mass_function), one_or_error).
	:- info(discount/3, [
		comment is 'Discounts a mass function by the reliability factor using default options.',
		argnames is ['MassFunction', 'Reliability', 'Discounted'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'``Reliability`` is not numeric' - type_error(number, 'Reliability'),
			'The mass function is invalid or ``Reliability`` is outside ``[0,1]``' - domain_error(reliability, 'Reliability')
		]
	]).

	:- public(discount/4).
	:- mode(discount(+mass_function, +number, -mass_function, +list(compound)), one_or_error).
	:- info(discount/4, [
		comment is 'Discounts a mass function by the reliability factor using the given options.',
		argnames is ['MassFunction', 'Reliability', 'Discounted', 'Options'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'``Reliability`` is not numeric' - type_error(number, 'Reliability'),
			'The mass function is invalid' - domain_error(mass_function, 'MassFunction'),
			'The tolerance or an option is invalid' - domain_error(option, 'Option'),
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(contextual_discount/3).
	:- mode(contextual_discount(+mass_function, +list(pair), -mass_function), one_or_error).
	:- info(contextual_discount/3, [
		comment is 'Discounts evidence independently in every context of a disjoint frame partition.',
		argnames is ['MassFunction', 'ContextReliabilities', 'Discounted'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'``ContextReliabilities`` is not a list' - type_error(list, 'ContextReliabilities'),
			'A context is empty/invalid/outside the frame, overlaps another context, has invalid reliability, or does not cover the frame' - domain_error(context, 'Term')
		]
	]).

	:- public(contextual_discount/4).
	:- mode(contextual_discount(+mass_function, +list(pair), -mass_function, +list(compound)), one_or_error).
	:- info(contextual_discount/4, [
		comment is 'Contextually discounts evidence using the given options.',
		argnames is ['MassFunction', 'ContextReliabilities', 'Discounted', 'Options'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'``ContextReliabilities`` is not a list' - type_error(list, 'ContextReliabilities'),
			'A context entry is not a pair or a reliability is not numeric' - type_error(pair, 'Pair'),
			'The context partition, reliability, mass function, or option is invalid' - domain_error(context, 'Term'),
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(condition/3).
	:- mode(condition(+list(ground), +mass_function, -mass_function), one_or_error).
	:- info(condition/3, [
		comment is 'Dempster-conditions a mass function on evidence using default options.',
		argnames is ['Evidence', 'MassFunction', 'Conditioned'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'``Evidence`` is not a list' - type_error(list, 'Evidence'),
			'The evidence is outside the frame or has zero plausibility' - domain_error(zero_plausibility, 'Evidence')
		]
	]).

	:- public(condition/4).
	:- mode(condition(+list(ground), +mass_function, -mass_function, +list(compound)), one_or_error).
	:- info(condition/4, [
		comment is 'Dempster-conditions a mass function on evidence using the given options.',
		argnames is ['Evidence', 'MassFunction', 'Conditioned', 'Options'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'``Evidence`` is not a list' - type_error(list, 'Evidence'),
			'The evidence is outside the frame' - domain_error(invalid_evidence, 'Element'),
			'The mass function is invalid' - domain_error(mass_function, 'MassFunction'),
			'The evidence has zero plausibility' - domain_error(zero_plausibility, 'Evidence'),
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(pignistic/2).
	:- mode(pignistic(+mass_function, -list(pair)), one_or_error).
	:- info(pignistic/2, [
		comment is 'Returns the pignistic probability transform in canonical frame order.',
		argnames is ['MassFunction', 'Probabilities'],
		exceptions is [
			'``MassFunction`` is insufficiently instantiated' - instantiation_error,
			'``MassFunction`` is malformed' - domain_error(mass_function, 'MassFunction'),
			'The open-world mass leaves no normalizing non-conflict mass' - domain_error(total_open_world_mass, 'Mass')
		]
	]).

	:- public(pignistic/3).
	:- mode(pignistic(+mass_function, -list(pair), +list(compound)), one_or_error).
	:- info(pignistic/3, [
		comment is 'Returns the pignistic probability transform using the given options.',
		argnames is ['MassFunction', 'Probabilities', 'Options'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'The mass function is invalid' - domain_error(mass_function, 'MassFunction'),
			'The open-world mass leaves no normalizing mass' - domain_error(total_open_world_mass, 'Mass'),
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(plausibility_transform/2).
	:- mode(plausibility_transform(+mass_function, -list(pair)), one_or_error).
	:- info(plausibility_transform/2, [
		comment is 'Returns normalized singleton plausibilities.',
		argnames is ['MassFunction', 'Probabilities'],
		exceptions is [
			'``MassFunction`` is insufficiently instantiated' - instantiation_error,
			'``MassFunction`` is malformed' - domain_error(mass_function, 'MassFunction'),
			'All singleton plausibilities sum to zero' - domain_error(plausibility_transform_total, 'Total')
		]
	]).

	:- public(interval_dominance/3).
	:- mode(interval_dominance(+mass_function, +ground, +ground), zero_or_one).
	:- info(interval_dominance/3, [
		comment is 'True when the first singleton belief interval strictly dominates the second.',
		argnames is ['MassFunction', 'Hypothesis1', 'Hypothesis2']
	]).

	:- public(interval_dominance/4).
	:- mode(interval_dominance(+mass_function, +ground, +ground, +list(compound)), zero_or_one).
	:- info(interval_dominance/4, [
		comment is 'Tests interval dominance using the given tolerance.',
		argnames is ['MassFunction', 'Hypothesis1', 'Hypothesis2', 'Options'],
		exceptions is [
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(nonspecificity/2).
	:- mode(nonspecificity(+mass_function, -number), one_or_error).
	:- info(nonspecificity/2, [
		comment is 'Computes generalized Hartley nonspecificity for a closed-world mass function.',
		argnames is ['MassFunction', 'Nonspecificity'],
		exceptions is [
			'``MassFunction`` is insufficiently instantiated' - instantiation_error,
			'``MassFunction`` is open-world where a closed-world measure is required' - domain_error(open_world_mass_function, 'World')
		]
	]).

	:- public(discord/2).
	:- mode(discord(+mass_function, -number), one_or_error).
	:- info(discord/2, [
		comment is 'Computes the standard focal-set discord measure for a closed-world mass function.',
		argnames is ['MassFunction', 'Discord'],
		exceptions is [
			'``MassFunction`` is insufficiently instantiated' - instantiation_error,
			'``MassFunction`` is open-world or malformed' - domain_error(mass_function, 'MassFunction')
		]
	]).

	:- public(strife/2).
	:- mode(strife(+mass_function, -number), one_or_error).
	:- info(strife/2, [
		comment is 'Computes the standard focal-set strife measure for a closed-world mass function.',
		argnames is ['MassFunction', 'Strife'],
		exceptions is [
			'``MassFunction`` is insufficiently instantiated' - instantiation_error,
			'``MassFunction`` is open-world or malformed' - domain_error(mass_function, 'MassFunction')
		]
	]).

	:- public(total_uncertainty/2).
	:- mode(total_uncertainty(+mass_function, -number), one_or_error).
	:- info(total_uncertainty/2, [
		comment is 'Returns pignistic Shannon entropy plus generalized Hartley nonspecificity.',
		argnames is ['MassFunction', 'TotalUncertainty'],
		exceptions is [
			'``MassFunction`` is insufficiently instantiated' - instantiation_error,
			'``MassFunction`` is open-world or malformed' - domain_error(mass_function, 'MassFunction')
		]
	]).

	:- public(vacuous_extension/3).
	:- mode(vacuous_extension(+mass_function, +list(ground), -mass_function), one_or_error).
	:- info(vacuous_extension/3, [
		comment is 'Reinterprets a mass function on a superset frame without changing its focal masses.',
		argnames is ['MassFunction', 'ExtendedFrame', 'ExtendedMassFunction'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'``ExtendedFrame`` is not a list' - type_error(list, 'ExtendedFrame'),
			'``ExtendedFrame`` is not a superset of the original frame' - domain_error(frame_superset, 'ExtendedFrame')
		]
	]).

	:- public(marginalize/3).
	:- mode(marginalize(+mass_function, +list(pair), -mass_function), one_or_error).
	:- info(marginalize/3, [
		comment is 'Coarsens a mass function with a complete ``OldHypothesis-NewHypothesis`` mapping.',
		argnames is ['MassFunction', 'Mapping', 'Marginalized'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'``Mapping`` is not a list' - type_error(list, 'Mapping'),
			'The mapping is incomplete, contains duplicates, or names an unknown frame element' - domain_error(frame_mapping, 'Term')
		]
	]).

	:- public(bayesian_approximation/2).
	:- mode(bayesian_approximation(+mass_function, -mass_function), one_or_error).
	:- info(bayesian_approximation/2, [
		comment is 'Returns a Bayesian mass function using the pignistic transform.',
		argnames is ['MassFunction', 'Approximation'],
		exceptions is [
			'``MassFunction`` is insufficiently instantiated' - instantiation_error,
			'``MassFunction`` is malformed or cannot be pignistically normalized' - domain_error(mass_function, 'MassFunction')
		]
	]).

	:- public(summarize/3).
	:- mode(summarize(+mass_function, +positive_integer, -mass_function), one_or_error).
	:- info(summarize/3, [
		comment is 'Caps the focal-element count by assigning unretained mass to the frame.',
		argnames is ['MassFunction', 'MaximumFocalElements', 'Summary'],
		exceptions is [
			'``MassFunction`` or ``MaximumFocalElements`` is insufficiently instantiated' - instantiation_error,
			'``MaximumFocalElements`` is not an integer' - type_error(integer, 'MaximumFocalElements'),
			'``MaximumFocalElements`` is not positive or the mass is open-world' - domain_error(positive_integer, 'MaximumFocalElements')
		]
	]).

	:- uses(avltree, [
		as_list/2 as dictionary_as_list/2, insert/4 as dictionary_insert/4, lookup/3 as dictionary_lookup/3,
		new/1 as dictionary_new/1, update/4 as dictionary_update/4
	]).

	:- uses(list, [
		append/3, delete/3, length/2, member/2, memberchk/2, valid/1 as is_list/1
	]).

	:- uses(set, [
		insert/3, intersect/2, intersection/3, powerset/2, subset/2, subtract/3
	]).

	new(Frame0, FocalElements0, MassFunction) :-
		new(Frame0, FocalElements0, MassFunction, []).

	new(Frame0, FocalElements0, MassFunction, UserOptions) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		^^option(tolerance(Tolerance), Options),
		^^option(world(World), Options),
		canonical_frame(Frame0, Frame),
		canonical_focal_elements(FocalElements0, Frame, World, Tolerance, FocalElements),
		MassFunction = dempster_shafer_mass(Frame, FocalElements, Options).

	vacuous(Frame, MassFunction) :-
		vacuous(Frame, MassFunction, []).

	vacuous(Frame0, MassFunction, Options) :-
		canonical_frame(Frame0, Frame),
		new(Frame, [Frame-1.0], MassFunction, Options).

	simple_support(FocalSet, Support, Frame, MassFunction) :-
		simple_support(FocalSet, Support, Frame, MassFunction, []).

	simple_support(FocalSet0, Support, Frame0, MassFunction, Options) :-
		^^check_options(Options),
		^^merge_options(Options, EffectiveOptions),
		^^option(world(World), EffectiveOptions),
		^^option(tolerance(Tolerance), EffectiveOptions),
		(	World == closed ->
			true
		;	domain_error(world, World)
		),
		canonical_frame(Frame0, Frame),
		canonical_subset(FocalSet0, Frame, FocalSet, invalid_focal_set),
		check_unit_mass(Support),
		Remainder is 1.0 - Support,
		(	FocalSet == Frame ->
			FocalElements = [Frame-1.0]
		;	Support =< Tolerance ->
			FocalElements = [Frame-1.0]
		;	abs(Remainder) =< Tolerance ->
			FocalElements = [FocalSet-Support]
		;	FocalElements = [FocalSet-Support, Frame-Remainder]
		),
		new(Frame, FocalElements, MassFunction, EffectiveOptions).

	bayesian(Probabilities, MassFunction) :-
		bayesian(Probabilities, MassFunction, []).

	bayesian(Probabilities, MassFunction, Options) :-
		bayesian_focal_elements(Probabilities, Frame0, FocalElements),
		new(Frame0, FocalElements, MassFunction, Options).

	bayesian_focal_elements(Probabilities, Frame, FocalElements) :-
		(	var(Probabilities) ->
			instantiation_error
		;	\+ is_list(Probabilities) ->
			type_error(list, Probabilities)
		;	Probabilities == [] ->
			domain_error(non_empty_list, Probabilities)
		;	true
		),
		bayesian_focal_elements_(Probabilities, [], [], Frame0, FocalElements),
		Frame = Frame0.

	bayesian_focal_elements_([], Frame, FocalElements, Frame, FocalElements).
	bayesian_focal_elements_([Pair| Pairs], Frame0, FocalElements0, Frame, FocalElements) :-
		(	var(Pair) ->
			instantiation_error
		;	Pair = Hypothesis-Probability,
			ground(Hypothesis) ->
			true
		;	compound(Pair) ->
			domain_error(hypothesis_probability_pair, Pair)
		;	type_error(pair, Pair)
		),
		(	memberchk(Hypothesis, Frame0) ->
			domain_error(duplicate_frame_element, Hypothesis)
		;	true
		),
		bayesian_focal_elements_(Pairs, [Hypothesis| Frame0], [[Hypothesis]-Probability| FocalElements0], Frame, FocalElements).

	categorical(Hypothesis, Frame, MassFunction) :-
		categorical(Hypothesis, Frame, MassFunction, []).

	categorical(Hypothesis, Frame0, MassFunction, Options) :-
		(	ground(Hypothesis) ->
			true
		;	instantiation_error
		),
		canonical_frame(Frame0, Frame),
		(	set::memberchk(Hypothesis, Frame) ->
			true
		;	domain_error(frame_element, Hypothesis)
		),
		new(Frame, [[Hypothesis]-1.0], MassFunction, Options).

	check_mass_function(MassFunction) :-
		(	MassFunction = dempster_shafer_mass(_Frame, _FocalElements, StoredOptions) ->
			check_mass_function(MassFunction, StoredOptions)
		;	check_mass_function(MassFunction, [])
		).

	check_mass_function(MassFunction, UserOptions) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		^^option(tolerance(Tolerance), Options),
		check_mass_function_(MassFunction, Tolerance).

	check_mass_function_(MassFunction, _Tolerance) :-
		var(MassFunction),
		instantiation_error.
	check_mass_function_(dempster_shafer_mass(Frame0, FocalElements0, StoredOptions), Tolerance) :-
		!,
		^^check_options(StoredOptions),
		^^merge_options(StoredOptions, EffectiveStoredOptions),
		^^option(world(World), EffectiveStoredOptions),
		canonical_frame(Frame0, Frame),
		Frame0 == Frame,
		canonical_focal_elements(FocalElements0, Frame, World, Tolerance, FocalElements),
		FocalElements0 == FocalElements.
	check_mass_function_(MassFunction, _Tolerance) :-
		domain_error(mass_function, MassFunction).

	valid_mass_function(MassFunction) :-
		catch(check_mass_function(MassFunction), _Error, fail).

	valid_mass_function(MassFunction, Options) :-
		catch(check_mass_function(MassFunction, Options), _Error, fail).

	operation_tolerance(MassFunction1, MassFunction2, Tolerance, UserOptions) :-
		operation_tolerance([MassFunction1, MassFunction2], Tolerance, UserOptions).

	operation_tolerance(MassFunctions, Tolerance, UserOptions) :-
		^^check_options(UserOptions),
		(	^^option(tolerance(Explicit), UserOptions) ->
			Tolerance = Explicit
		;	operation_stored_tolerances(MassFunctions, [], Tolerances),
			max_number(Tolerances, Tolerance)
		).

	operation_stored_tolerances([], Tolerances, Tolerances).
	operation_stored_tolerances([MassFunction| MassFunctions], Tolerances0, Tolerances) :-
		mass_data(MassFunction, _Frame, _FocalElements, Options),
		^^option(tolerance(Tolerance), Options),
		operation_stored_tolerances(MassFunctions, [Tolerance| Tolerances0], Tolerances).

	max_number([Number| Numbers], Maximum) :-
		max_number_(Numbers, Number, Maximum).

	max_number_([], Maximum, Maximum).
	max_number_([Number| Numbers], Maximum0, Maximum) :-
		(	Number > Maximum0 ->
			Maximum1 = Number
		;	Maximum1 = Maximum0
		),
		max_number_(Numbers, Maximum1, Maximum).

	frame(MassFunction, Frame) :-
		mass_data(MassFunction, Frame, _FocalElements, _Options).

	focal_elements(MassFunction, FocalElements) :-
		mass_data(MassFunction, _Frame, FocalElements, _Options).

	options(MassFunction, Options) :-
		mass_data(MassFunction, _Frame, _FocalElements, Options).

	world(MassFunction, World) :-
		mass_data(MassFunction, _Frame, _FocalElements, Options),
		^^option(world(World), Options).

	mass(MassFunction, Subset0, Mass) :-
		mass_data(MassFunction, Frame, FocalElements, _Options),
		canonical_subset(Subset0, Frame, Subset, invalid_subset),
		(	mass_lookup(Subset, FocalElements, Mass0) ->
			Mass = Mass0
		;	Mass = 0.0
		).

	equivalent(MassFunction1, MassFunction2, UserOptions) :-
		operation_tolerance(MassFunction1, MassFunction2, Tolerance, UserOptions),
		Options = [tolerance(Tolerance)],
		check_mass_function(MassFunction1, Options),
		check_mass_function(MassFunction2, Options),
		mass_data(MassFunction1, Frame1, FocalElements1, MassOptions1),
		mass_data(MassFunction2, Frame2, FocalElements2, MassOptions2),
		Frame1 == Frame2,
		^^option(world(World1), MassOptions1),
		^^option(world(World2), MassOptions2),
		World1 == World2,
		equivalent_focal_elements(FocalElements1, FocalElements2, Tolerance).

	equivalent_focal_elements(FocalElements1, FocalElements2, Tolerance) :-
		focal_keys(FocalElements1, Keys1),
		focal_keys(FocalElements2, Keys2),
		append(Keys1, Keys2, AllKeys0),
		sort(AllKeys0, AllKeys),
		equivalent_focal_elements_(AllKeys, FocalElements1, FocalElements2, Tolerance).

	equivalent_focal_elements_([], _FocalElements1, _FocalElements2, _Tolerance).
	equivalent_focal_elements_([Key| Keys], FocalElements1, FocalElements2, Tolerance) :-
		(	mass_lookup(Key, FocalElements1, Mass1) ->
			true
		;	Mass1 = 0.0
		),
		(	mass_lookup(Key, FocalElements2, Mass2) ->
			true
		;	Mass2 = 0.0
		),
		abs(Mass1 - Mass2) =< Tolerance,
		equivalent_focal_elements_(Keys, FocalElements1, FocalElements2, Tolerance).

	focal_keys([], []).
	focal_keys([Subset-_| FocalElements], [Subset| Subsets]) :-
		focal_keys(FocalElements, Subsets).

	mass_lookup(Subset, [Subset-Mass| _FocalElements], Mass) :-
		!.
	mass_lookup(Subset, [_FocalElement| FocalElements], Mass) :-
		mass_lookup(Subset, FocalElements, Mass).

	belief(Subset0, MassFunction, Belief) :-
		mass_data(MassFunction, Frame, FocalElements, _Options),
		canonical_subset(Subset0, Frame, Subset, invalid_subset),
		belief_(FocalElements, Subset, 0.0, Belief).

	belief_([], _Subset, Belief, Belief).
	belief_([FocalSet-Mass| FocalElements], Subset, Belief0, Belief) :-
		(	FocalSet \== [],
			subset(FocalSet, Subset) ->
			Belief1 is Belief0 + Mass
		;	Belief1 = Belief0
		),
		belief_(FocalElements, Subset, Belief1, Belief).

	plausibility(Subset0, MassFunction, Plausibility) :-
		mass_data(MassFunction, Frame, FocalElements, _Options),
		canonical_subset(Subset0, Frame, Subset, invalid_subset),
		plausibility_(FocalElements, Subset, 0.0, Plausibility).

	plausibility_([], _Subset, Plausibility, Plausibility).
	plausibility_([FocalSet-Mass| FocalElements], Subset, Plausibility0, Plausibility) :-
		(	intersect(FocalSet, Subset) ->
			Plausibility1 is Plausibility0 + Mass
		;	Plausibility1 = Plausibility0
		),
		plausibility_(FocalElements, Subset, Plausibility1, Plausibility).

	commonality(Subset0, MassFunction, Commonality) :-
		mass_data(MassFunction, Frame, FocalElements, _Options),
		canonical_subset(Subset0, Frame, Subset, invalid_subset),
		commonality_(FocalElements, Subset, 0.0, Commonality).

	commonality_([], _Subset, Commonality, Commonality).
	commonality_([FocalSet-Mass| FocalElements], Subset, Commonality0, Commonality) :-
		(	subset(Subset, FocalSet) ->
			Commonality1 is Commonality0 + Mass
		;	Commonality1 = Commonality0
		),
		commonality_(FocalElements, Subset, Commonality1, Commonality).

	doubt(Subset0, MassFunction, Doubt) :-
		mass_data(MassFunction, Frame, _FocalElements, _Options),
		canonical_subset(Subset0, Frame, Subset, invalid_subset),
		subtract(Frame, Subset, Complement),
		belief(Complement, MassFunction, Doubt).

	interval(Subset, MassFunction, Belief-Plausibility) :-
		belief(Subset, MassFunction, Belief),
		plausibility(Subset, MassFunction, Plausibility).

	belief_table(MassFunction, Table) :-
		belief_table(MassFunction, Table, []).

	belief_table(MassFunction, Table, UserOptions) :-
		lattice_mass_context(
			MassFunction, UserOptions, Frame, FocalElements, Subsets, _Tolerance, _Options
		),
		lattice_mass_dictionary(Subsets, FocalElements, Dictionary0),
		lattice_dimensions(Frame, Subsets, downward, add, Dictionary0, Dictionary),
		dictionary_as_list(Dictionary, Table).

	commonality_table(MassFunction, Table) :-
		commonality_table(MassFunction, Table, []).

	commonality_table(MassFunction, Table, UserOptions) :-
		lattice_mass_context(
			MassFunction, UserOptions, Frame, FocalElements, Subsets, _Tolerance, _Options
		),
		lattice_mass_dictionary(Subsets, FocalElements, Dictionary0),
		lattice_dimensions(Frame, Subsets, upward, add, Dictionary0, Dictionary),
		dictionary_as_list(Dictionary, Table).

	mass_from_belief(Frame, Table, MassFunction) :-
		mass_from_belief(Frame, Table, MassFunction, []).

	mass_from_belief(Frame0, Table, MassFunction, UserOptions) :-
		lattice_frame_context(
			Frame0, UserOptions, Frame, Subsets, Tolerance, Options
		),
		lattice_table_dictionary(Frame, Subsets, Table, Tolerance, Dictionary0),
		lattice_dimensions(Frame, Subsets, downward, subtract, Dictionary0, Dictionary),
		dictionary_as_list(Dictionary, Inverted),
		lattice_mass_pairs(Inverted, Tolerance, FocalElements),
		new(Frame, FocalElements, MassFunction, Options).

	mass_from_commonality(Frame, Table, MassFunction) :-
		mass_from_commonality(Frame, Table, MassFunction, []).

	mass_from_commonality(Frame0, Table, MassFunction, UserOptions) :-
		lattice_frame_context(
			Frame0, UserOptions, Frame, Subsets, Tolerance, Options
		),
		lattice_table_dictionary(Frame, Subsets, Table, Tolerance, Dictionary0),
		lattice_dimensions(Frame, Subsets, upward, subtract, Dictionary0, Dictionary),
		dictionary_as_list(Dictionary, Inverted),
		lattice_mass_pairs(Inverted, Tolerance, FocalElements),
		new(Frame, FocalElements, MassFunction, Options).

	lattice_mass_context(MassFunction, UserOptions, Frame, FocalElements, Subsets, Tolerance, Options) :-
		operation_tolerance(MassFunction, MassFunction, Tolerance, UserOptions),
		check_mass_function(MassFunction, [tolerance(Tolerance)]),
		mass_data(MassFunction, Frame, FocalElements, MassOptions),
		^^option(world(World), MassOptions),
		(	World == closed ->
			true
		;	domain_error(open_world_mass_function, World)
		),
		^^merge_options([tolerance(Tolerance)| UserOptions], Options),
		lattice_subsets(Frame, Options, Subsets).

	lattice_frame_context(Frame0, UserOptions, Frame, Subsets, Tolerance, Options) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		^^option(tolerance(Tolerance), Options),
		canonical_frame(Frame0, Frame),
		lattice_subsets(Frame, Options, Subsets).

	lattice_subsets(Frame, Options, Subsets) :-
		^^option(maximum_frame_size(MaximumFrameSize), Options),
		^^option(maximum_lattice_size(MaximumLatticeSize), Options),
		length(Frame, FrameSize),
		(	FrameSize =< MaximumFrameSize ->
			true
		;	domain_error(lattice_bound, FrameSize)
		),
		lattice_size(FrameSize, MaximumLatticeSize, 1),
		powerset(Frame, PowerSet),
		sort(PowerSet, Subsets).

	lattice_size(0, _Maximum, _Size) :-
		!.
	lattice_size(Dimensions, Maximum, Size0) :-
		Size is Size0 * 2,
		(	Size =< Maximum ->
			true
		;	domain_error(lattice_bound, Size)
		),
		NextDimensions is Dimensions - 1,
		lattice_size(NextDimensions, Maximum, Size).

	lattice_mass_dictionary(Subsets, FocalElements, Dictionary) :-
		dictionary_new(Dictionary0),
		lattice_mass_dictionary_(Subsets, FocalElements, Dictionary0, Dictionary).

	lattice_mass_dictionary_([], _FocalElements, Dictionary, Dictionary).
	lattice_mass_dictionary_([Subset| Subsets], FocalElements, Dictionary0, Dictionary) :-
		(	mass_lookup(Subset, FocalElements, Mass) ->
			true
		;	Mass = 0.0
		),
		dictionary_insert(Dictionary0, Subset, Mass, Dictionary1),
		lattice_mass_dictionary_(Subsets, FocalElements, Dictionary1, Dictionary).

	lattice_table_dictionary(Frame, Subsets, Table, Tolerance, Dictionary) :-
		(	is_list(Table) ->
			true
		;	var(Table) ->
			instantiation_error
		;	type_error(list, Table)
		),
		length(Subsets, ExpectedSize),
		length(Table, TableSize),
		(	TableSize =:= ExpectedSize ->
			true
		;	domain_error(lattice_table_size, ExpectedSize-TableSize)
		),
		dictionary_new(Dictionary0),
		lattice_table_dictionary_(Table, Frame, Subsets, Tolerance, Dictionary0, Dictionary),
		complete_lattice_dictionary(Subsets, Dictionary).

	lattice_table_dictionary_([], _Frame, _Subsets, _Tolerance, Dictionary, Dictionary).
	lattice_table_dictionary_([Pair| Pairs], Frame, Subsets, Tolerance, Dictionary0, Dictionary) :-
		(	Pair = Subset0-Value ->
			true
		;	domain_error(lattice_table_entry, Pair)
		),
		canonical_subset(Subset0, Frame, Subset, invalid_lattice_subset),
		(	memberchk(Subset, Subsets) ->
			true
		;	domain_error(lattice_subset, Subset)
		),
		(	number(Value), Value >= -Tolerance, Value =< 1.0 + Tolerance ->
			true
		;	var(Value) ->
			instantiation_error
		;	domain_error(lattice_value, Value)
		),
		(	dictionary_lookup(Subset, _, Dictionary0) ->
			domain_error(duplicate_lattice_subset, Subset)
		;	true
		),
		clamp_lattice_value(Value, Tolerance, Clamped),
		dictionary_insert(Dictionary0, Subset, Clamped, Dictionary1),
		lattice_table_dictionary_(Pairs, Frame, Subsets, Tolerance, Dictionary1, Dictionary).

	clamp_lattice_value(Value, Tolerance, Clamped) :-
		(	Value < 0.0,
			Value >= -Tolerance ->
			Clamped = 0.0
		;	Value > 1.0,
			Value =< 1.0 + Tolerance ->
			Clamped = 1.0
		;	Clamped = Value
		).

	complete_lattice_dictionary([], _Dictionary).
	complete_lattice_dictionary([Subset| Subsets], Dictionary) :-
		(	dictionary_lookup(Subset, _Value, Dictionary) ->
			true
		;	domain_error(incomplete_lattice_table, Subset)
		),
		complete_lattice_dictionary(Subsets, Dictionary).

	lattice_dimensions([], _Subsets, _Direction, _Operation, Dictionary, Dictionary).
	lattice_dimensions([Element| Elements], Subsets, Direction, Operation, Dictionary0, Dictionary) :-
		lattice_dimension(Subsets, Element, Direction, Operation, Dictionary0, Dictionary1),
		lattice_dimensions(Elements, Subsets, Direction, Operation, Dictionary1, Dictionary).

	lattice_dimension([], _Element, _Direction, _Operation, Dictionary, Dictionary).
	lattice_dimension([Subset| Subsets], Element, Direction, Operation, Dictionary0, Dictionary) :-
		(	lattice_source_subset(Direction, Subset, Element, SourceSubset) ->
			dictionary_lookup(Subset, Value, Dictionary0),
			dictionary_lookup(SourceSubset, SourceValue, Dictionary0),
			(	Operation == add ->
				UpdatedValue is Value + SourceValue
			;	UpdatedValue is Value - SourceValue
			),
			dictionary_update(Dictionary0, Subset, UpdatedValue, Dictionary1)
		;	Dictionary1 = Dictionary0
		),
		lattice_dimension(Subsets, Element, Direction, Operation, Dictionary1, Dictionary).

	lattice_source_subset(downward, Subset, Element, SourceSubset) :-
		memberchk(Element, Subset),
		delete(Subset, Element, SourceSubset).
	lattice_source_subset(upward, Subset, Element, SourceSubset) :-
		\+ memberchk(Element, Subset),
		insert(Subset, Element, SourceSubset).

	lattice_mass_pairs([], _Tolerance, []).
	lattice_mass_pairs([Subset-Mass0| Pairs], Tolerance, FocalElements) :-
		lattice_mass_value(Mass0, Tolerance, Mass),
		(	Mass > 0.0 ->
			FocalElements = [Subset-Mass| Rest]
		;	FocalElements = Rest
		),
		lattice_mass_pairs(Pairs, Tolerance, Rest).

	lattice_mass_value(Mass0, Tolerance, Mass) :-
		(	Mass0 < -Tolerance ->
			domain_error(negative_mobius_mass, Mass0)
		;	Mass0 > 1.0 + Tolerance ->
			domain_error(mass, Mass0)
		;	Mass0 =< Tolerance ->
			Mass = 0.0
		;	Mass0 > 1.0 ->
			Mass = 1.0
		;	Mass = Mass0
		).

	discount(MassFunction, Reliability, Discounted) :-
		discount(MassFunction, Reliability, Discounted, []).

	discount(MassFunction, Reliability, Discounted, UserOptions) :-
		check_reliability(Reliability),
		operation_tolerance(MassFunction, MassFunction, Tolerance, UserOptions),
		Options = [tolerance(Tolerance)],
		check_mass_function(MassFunction, Options),
		mass_data(MassFunction, Frame, FocalElements, MassOptions),
		^^option(world(World), MassOptions),
		discount_focal_elements(FocalElements, Frame, Reliability, Dictionary0),
		dictionary_as_list(Dictionary0, DiscountedFocalElements0),
		positive_focal_elements(DiscountedFocalElements0, DiscountedFocalElements),
		new(Frame, DiscountedFocalElements, Discounted, [tolerance(Tolerance), world(World)]).

	discount_focal_elements(FocalElements, Frame, Reliability, Dictionary) :-
		dictionary_new(Dictionary0),
		discount_focal_elements_(FocalElements, Reliability, Dictionary0, Dictionary1),
		Residual is 1.0 - Reliability,
		accumulate_mass(Frame, Residual, Dictionary1, Dictionary).

	discount_focal_elements_([], _Reliability, Dictionary, Dictionary).
	discount_focal_elements_([FocalSet-Mass| FocalElements], Reliability, Dictionary0, Dictionary) :-
		DiscountedMass is Reliability * Mass,
		accumulate_mass(FocalSet, DiscountedMass, Dictionary0, Dictionary1),
		discount_focal_elements_(FocalElements, Reliability, Dictionary1, Dictionary).

	contextual_discount(MassFunction, Contexts, Discounted) :-
		contextual_discount(MassFunction, Contexts, Discounted, []).

	contextual_discount(MassFunction, Contexts, Discounted, UserOptions) :-
		operation_tolerance(MassFunction, MassFunction, Tolerance, UserOptions),
		Options = [tolerance(Tolerance)],
		check_mass_function(MassFunction, Options),
		mass_data(MassFunction, Frame, FocalElements, MassOptions),
		^^option(world(World), MassOptions),
		^^merge_options([tolerance(Tolerance)| UserOptions], EffectiveOptions),
		validate_context_partition(Contexts, Frame, CanonicalContexts),
		apply_contexts(CanonicalContexts, FocalElements, DiscountedFocalElements),
		new(Frame, DiscountedFocalElements, Discounted, [
			tolerance(Tolerance), world(World)| EffectiveOptions
		]).

	validate_context_partition(Contexts0, Frame, Contexts) :-
		(	var(Contexts0) ->
			instantiation_error
		;	\+ is_list(Contexts0) ->
			type_error(list, Contexts0)
		;	Contexts0 == [] ->
			domain_error(non_empty_list, Contexts0)
		;	true
		),
		validate_contexts_(Contexts0, Frame, [], [], Contexts, Covered),
		(	Frame == Covered ->
			true
		;	consistency_error(context_partition, Frame, Covered)
		).

	validate_contexts_([], _Frame, Contexts, Covered, Contexts, Covered).
	validate_contexts_([Pair| Pairs], Frame, Contexts0, Covered0, Contexts, Covered) :-
		!,
		(	var(Pair) ->
			instantiation_error
		;	Pair = Context-Reliability ->
			canonical_subset(Context, Frame, CanonicalContext, invalid_context),
			(	CanonicalContext == [] ->
				domain_error(non_empty_context, CanonicalContext)
			;	true
			),
			check_reliability(Reliability),
			intersection(Covered0, CanonicalContext, Overlap),
			(	Overlap == [] ->
				true
			;	domain_error(overlapping_context, Overlap)
			),
			append(Covered0, CanonicalContext, Covered1),
			sort(Covered1, Covered2),
			validate_contexts_(
				Pairs,
				Frame,
				[CanonicalContext-Reliability| Contexts0],
				Covered2,
				Contexts,
				Covered
			)
		;	compound(Pair) ->
			domain_error(context_reliability_pair, Pair)
		;	type_error(pair, Pair)
		).

	apply_contexts([], FocalElements, FocalElements).
	apply_contexts([Context-Reliability| Contexts], FocalElements0, FocalElements) :-
		dictionary_new(Dictionary0),
		apply_context(FocalElements0, Context, Reliability, Dictionary0, Dictionary),
		dictionary_as_list(Dictionary, FocalElementsWithZero),
		positive_focal_elements(FocalElementsWithZero, FocalElements1),
		apply_contexts(Contexts, FocalElements1, FocalElements).

	apply_context([], _Context, _Reliability, Dictionary, Dictionary).
	apply_context([FocalSet-Mass| FocalElements], Context, Reliability, Dictionary0, Dictionary) :-
		RetainedMass is Reliability * Mass,
		TransferredMass is (1.0 - Reliability) * Mass,
		accumulate_mass(FocalSet, RetainedMass, Dictionary0, Dictionary1),
		set::union(FocalSet, Context, ExpandedFocalSet),
		accumulate_mass(ExpandedFocalSet, TransferredMass, Dictionary1, Dictionary2),
		apply_context(FocalElements, Context, Reliability, Dictionary2, Dictionary).

	interval_dominance(MassFunction, Hypothesis1, Hypothesis2) :-
		interval_dominance(MassFunction, Hypothesis1, Hypothesis2, []).

	interval_dominance(MassFunction, Hypothesis1, Hypothesis2, UserOptions) :-
		operation_tolerance(MassFunction, MassFunction, Tolerance, UserOptions),
		mass_data(MassFunction, Frame, _FocalElements, _Options),
		canonical_subset([Hypothesis1], Frame, [Canonical1], invalid_hypothesis),
		canonical_subset([Hypothesis2], Frame, [Canonical2], invalid_hypothesis),
		belief([Canonical1], MassFunction, Belief1),
		plausibility([Canonical2], MassFunction, Plausibility2),
		Belief1 > Plausibility2 + Tolerance.

	condition(Evidence0, MassFunction, Conditioned) :-
		condition(Evidence0, MassFunction, Conditioned, []).

	condition(Evidence0, MassFunction, Conditioned, UserOptions) :-
		operation_tolerance(MassFunction, MassFunction, Tolerance, UserOptions),
		Options = [tolerance(Tolerance)],
		check_mass_function(MassFunction, Options),
		mass_data(MassFunction, Frame, FocalElements, _MassOptions),
		canonical_subset(Evidence0, Frame, Evidence, invalid_evidence),
		condition_focal_elements(FocalElements, Evidence, 0.0, Conditioned0, NormalizingMass),
		(	NormalizingMass =< Tolerance ->
			domain_error(zero_plausibility, Evidence)
		;	true
		),
		normalize_focal_elements(Conditioned0, NormalizingMass, Conditioned1),
		new(Frame, Conditioned1, Conditioned, [tolerance(Tolerance), world(closed)]).

	condition_focal_elements([], _Evidence, Total, [], Total).
	condition_focal_elements([FocalSet-Mass| FocalElements], Evidence, Total0, Conditioned, Total) :-
		intersection(FocalSet, Evidence, Intersection),
		(	Intersection == [] ->
			Conditioned = ConditionedTail
		;	Conditioned = [Intersection-Mass| ConditionedTail]
		),
		(	Intersection == [] ->
			Total1 = Total0
		;	Total1 is Total0 + Mass
		),
		condition_focal_elements(FocalElements, Evidence, Total1, ConditionedTail, Total).

	normalize_focal_elements([], _NormalizingMass, []).
	normalize_focal_elements([FocalSet-Mass| FocalElements], NormalizingMass, [FocalSet-NormalizedMass| Normalized]) :-
		NormalizedMass is Mass / NormalizingMass,
		normalize_focal_elements(FocalElements, NormalizingMass, Normalized).

	pignistic(MassFunction, Probabilities) :-
		pignistic(MassFunction, Probabilities, []).

	pignistic(MassFunction, Probabilities, UserOptions) :-
		operation_tolerance(MassFunction, MassFunction, Tolerance, UserOptions),
		Options = [tolerance(Tolerance)],
		check_mass_function(MassFunction, Options),
		mass_data(MassFunction, Frame, FocalElements, _MassOptions),
		non_empty_mass(FocalElements, 0.0, RemainingMass),
		(	RemainingMass =< Tolerance ->
			domain_error(total_open_world_mass, RemainingMass)
		;	true
		),
		initialize_probability_dictionary(Frame, Dictionary0),
		pignistic_focal_elements(FocalElements, Dictionary0, Dictionary),
		dictionary_as_list(Dictionary, ProbabilityPairs0),
		normalize_probabilities(ProbabilityPairs0, RemainingMass, Probabilities).

	non_empty_mass([], RemainingMass, RemainingMass).
	non_empty_mass([[]-_| FocalElements], RemainingMass0, RemainingMass) :-
		!,
		non_empty_mass(FocalElements, RemainingMass0, RemainingMass).
	non_empty_mass([_-Mass| FocalElements], RemainingMass0, RemainingMass) :-
		RemainingMass1 is RemainingMass0 + Mass,
		non_empty_mass(FocalElements, RemainingMass1, RemainingMass).

	plausibility_transform(MassFunction, Probabilities) :-
		mass_data(MassFunction, Frame, _FocalElements, _Options),
		plausibility_scores(Frame, MassFunction, Scores, 0.0, Total),
		(	Total > 0.0 ->
			true
		;	domain_error(plausibility_transform_total, Total)
		),
		normalize_probabilities(Scores, Total, Probabilities).

	plausibility_scores([], _MassFunction, [], Total, Total).
	plausibility_scores([Hypothesis| Hypotheses], MassFunction, [Hypothesis-Score| Scores], Total0, Total) :-
		plausibility([Hypothesis], MassFunction, Score),
		Total1 is Total0 + Score,
		plausibility_scores(Hypotheses, MassFunction, Scores, Total1, Total).

	nonspecificity(MassFunction, Nonspecificity) :-
		closed_world(MassFunction, FocalElements),
		nonspecificity_(FocalElements, 0.0, Nonspecificity).

	nonspecificity_([], Nonspecificity, Nonspecificity).
	nonspecificity_([FocalSet-Mass| FocalElements], Nonspecificity0, Nonspecificity) :-
		length(FocalSet, Size),
		Contribution is Mass * log(Size) / log(2.0),
		Nonspecificity1 is Nonspecificity0 + Contribution,
		nonspecificity_(FocalElements, Nonspecificity1, Nonspecificity).

	discord(MassFunction, Discord) :-
		closed_world(MassFunction, FocalElements),
		discord_(FocalElements, FocalElements, 0.0, Discord).

	discord_([], _AllFocalElements, Discord, Discord).
	discord_([FocalSet-Mass| FocalElements], AllFocalElements, Discord0, Discord) :-
		overlap_sum(AllFocalElements, FocalSet, denominator_size, 0.0, Overlap),
		Contribution is -Mass * log(Overlap) / log(2.0),
		Discord1 is Discord0 + Contribution,
		discord_(FocalElements, AllFocalElements, Discord1, Discord).

	strife(MassFunction, Strife) :-
		closed_world(MassFunction, FocalElements),
		strife_(FocalElements, FocalElements, 0.0, Strife).

	strife_([], _AllFocalElements, Strife, Strife).
	strife_([FocalSet-Mass| FocalElements], AllFocalElements, Strife0, Strife) :-
		overlap_sum(AllFocalElements, FocalSet, numerator_size, 0.0, Overlap),
		Contribution is -Mass * log(Overlap) / log(2.0),
		Strife1 is Strife0 + Contribution,
		strife_(FocalElements, AllFocalElements, Strife1, Strife).

	overlap_sum([], _FocalSet, _Denominator, Overlap, Overlap).
	overlap_sum([OtherFocalSet-OtherMass| FocalElements], FocalSet, Denominator, Overlap0, Overlap) :-
		intersection(FocalSet, OtherFocalSet, Intersection),
		length(Intersection, IntersectionSize),
		(	Denominator == denominator_size ->
			length(OtherFocalSet, Cardinality)
		;	length(FocalSet, Cardinality)
		),
		Ratio is IntersectionSize / Cardinality,
		Overlap1 is Overlap0 + OtherMass * Ratio,
		overlap_sum(FocalElements, FocalSet, Denominator, Overlap1, Overlap).

	total_uncertainty(MassFunction, TotalUncertainty) :-
		nonspecificity(MassFunction, Nonspecificity),
		pignistic(MassFunction, Probabilities),
		probability_entropy(Probabilities, 0.0, Entropy),
		TotalUncertainty is Entropy + Nonspecificity.

	vacuous_extension(MassFunction, ExtendedFrame0, Extended) :-
		mass_data(MassFunction, Frame, FocalElements, Options),
		canonical_frame(ExtendedFrame0, ExtendedFrame),
		(	subset(Frame, ExtendedFrame) ->
			true
		;	domain_error(frame_superset, ExtendedFrame)
		),
		^^option(tolerance(Tolerance), Options),
		^^option(world(World), Options),
		new(ExtendedFrame, FocalElements, Extended, [tolerance(Tolerance), world(World)]).

	marginalize(MassFunction, Mapping, Marginalized) :-
		^^check_options([]),
		mass_data(MassFunction, Frame, FocalElements, Options),
		^^option(tolerance(Tolerance), Options),
		^^option(world(World), Options),
		check_mapping(Frame, Mapping, NewFrame),
		dictionary_new(Dictionary0),
		map_focal_elements(FocalElements, Mapping, Dictionary0, Dictionary),
		dictionary_as_list(Dictionary, MappedFocalElements),
		new(NewFrame, MappedFocalElements, Marginalized, [tolerance(Tolerance), world(World)]).

	bayesian_approximation(MassFunction, Approximation) :-
		mass_data(MassFunction, _Frame, _FocalElements, Options),
		^^option(tolerance(Tolerance), Options),
		pignistic(MassFunction, Probabilities),
		bayesian(Probabilities, Approximation, [tolerance(Tolerance)]).

	summarize(MassFunction, Maximum, Summary) :-
		(	integer(Maximum), Maximum > 0 ->
			true
		;	var(Maximum) ->
			instantiation_error
		;	domain_error(positive_integer, Maximum)
		),
		closed_world(MassFunction, FocalElements),
		length(FocalElements, Count),
		(	Count =< Maximum ->
			Summary = MassFunction
		;	mass_data(MassFunction, Frame, _AllFocalElements, Options),
			^^option(tolerance(Tolerance), Options),
			mass_rank_keys(FocalElements, Keys),
			keysort(Keys, Sorted),
			RetainedCount is Maximum - 1,
			take_ranked(RetainedCount, Sorted, Retained, Remaining),
			sum_ranked_mass(Remaining, 0.0, Residual),
			expand_ranked(Retained, RetainedPairs),
			dictionary_new(Dictionary0),
			add_pairs(RetainedPairs, Dictionary0, Dictionary1),
			accumulate_mass(Frame, Residual, Dictionary1, Dictionary),
			dictionary_as_list(Dictionary, SummaryFocalElements),
			new(Frame, SummaryFocalElements, Summary, [tolerance(Tolerance), world(closed)])
		).

	mass_rank_keys([], []).
	mass_rank_keys([Subset-Mass| FocalElements], [Negative-Subset| Keys]) :-
		Negative is -Mass,
		mass_rank_keys(FocalElements, Keys).

	take_ranked(0, Ranked, [], Ranked) :-
		!.
	take_ranked(_Count, [], [], []) :-
		!.
	take_ranked(Count, [Entry| Ranked], [Entry| Taken], Remaining) :-
		Next is Count - 1,
		take_ranked(Next, Ranked, Taken, Remaining).

	sum_ranked_mass([], Residual, Residual).
	sum_ranked_mass([Negative-_| Ranked], Residual0, Residual) :-
		Residual1 is Residual0 - Negative,
		sum_ranked_mass(Ranked, Residual1, Residual).

	expand_ranked([], []).
	expand_ranked([Negative-Subset| Ranked], [Subset-Mass| Pairs]) :-
		Mass is -Negative,
		expand_ranked(Ranked, Pairs).

	add_pairs([], Dictionary, Dictionary).
	add_pairs([Subset-Mass| Pairs], Dictionary0, Dictionary) :-
		accumulate_mass(Subset, Mass, Dictionary0, Dictionary1),
		add_pairs(Pairs, Dictionary1, Dictionary).

	check_mapping(Frame, Mapping, NewFrame) :-
		(	is_list(Mapping), Mapping \== [] ->
			true
		;	var(Mapping) ->
			instantiation_error
		;	domain_error(non_empty_list, Mapping)
		),
		length(Frame, FrameSize),
		length(Mapping, FrameSize),
		check_mapping_(Frame, Mapping, [], NewElements0),
		sort(NewElements0, NewFrame).

	check_mapping_([], Mapping, NewElements, NewElements) :-
		(	Mapping == [] ->
			true
		;	domain_error(frame_mapping, Mapping)
		).
	check_mapping_([Element| Elements], Mapping, NewElements0, NewElements) :-
		(	member(Element-NewElement, Mapping) ->
			ground(NewElement),
			delete(Mapping, Element-NewElement, RemainingMapping),
			check_mapping_(Elements, RemainingMapping, [NewElement| NewElements0], NewElements)
		;	domain_error(frame_mapping, Element)
		).

	map_focal_elements([], _Mapping, Dictionary, Dictionary).
	map_focal_elements([FocalSet-Mass| FocalElements], Mapping, Dictionary0, Dictionary) :-
		map_focal_set(FocalSet, Mapping, MappedSet0),
		sort(MappedSet0, MappedSet),
		accumulate_mass(MappedSet, Mass, Dictionary0, Dictionary1),
		map_focal_elements(FocalElements, Mapping, Dictionary1, Dictionary).

	map_focal_set([], _Mapping, []).
	map_focal_set([Element| Elements], Mapping, [Mapped| MappedElements]) :-
		memberchk(Element-Mapped, Mapping),
		map_focal_set(Elements, Mapping, MappedElements).

	probability_entropy([], Entropy, Entropy).
	probability_entropy([_-Probability| Probabilities], Entropy0, Entropy) :-
		(	Probability > 0.0 ->
			Contribution is -Probability * log(Probability) / log(2.0),
			Entropy1 is Entropy0 + Contribution
		;	Entropy1 = Entropy0
		),
		probability_entropy(Probabilities, Entropy1, Entropy).

	closed_world(MassFunction, FocalElements) :-
		mass_data(MassFunction, _Frame, FocalElements, Options),
		^^option(world(World), Options),
		(	World == closed ->
			true
		;	domain_error(open_world_mass_function, World)
		).

	initialize_probability_dictionary([], Dictionary) :-
		dictionary_new(Dictionary).
	initialize_probability_dictionary([Hypothesis| Hypotheses], Dictionary) :-
		initialize_probability_dictionary(Hypotheses, Dictionary0),
		dictionary_insert(Dictionary0, Hypothesis, 0.0, Dictionary).

	pignistic_focal_elements([], Dictionary, Dictionary).
	pignistic_focal_elements([[]-_| FocalElements], Dictionary0, Dictionary) :-
		pignistic_focal_elements(FocalElements, Dictionary0, Dictionary).
	pignistic_focal_elements([FocalSet-Mass| FocalElements], Dictionary0, Dictionary) :-
		length(FocalSet, Size),
		Contribution is Mass / Size,
		pignistic_hypotheses(FocalSet, Contribution, Dictionary0, Dictionary1),
		pignistic_focal_elements(FocalElements, Dictionary1, Dictionary).

	pignistic_hypotheses([], _Contribution, Dictionary, Dictionary).
	pignistic_hypotheses([Hypothesis| Hypotheses], Contribution, Dictionary0, Dictionary) :-
		accumulate_mass(Hypothesis, Contribution, Dictionary0, Dictionary1),
		pignistic_hypotheses(Hypotheses, Contribution, Dictionary1, Dictionary).

	normalize_probabilities([], _NormalizingMass, []).
	normalize_probabilities([Hypothesis-Probability| Pairs], NormalizingMass, [Hypothesis-Normalized| NormalizedPairs]) :-
		Normalized is Probability / NormalizingMass,
		normalize_probabilities(Pairs, NormalizingMass, NormalizedPairs).

	mass_data(MassFunction, Frame, FocalElements, Options) :-
		(	MassFunction = dempster_shafer_mass(_Frame0, _FocalElements0, StoredOptions) ->
			check_mass_function(MassFunction, StoredOptions)
		;	check_mass_function(MassFunction)
		),
		MassFunction = dempster_shafer_mass(Frame, FocalElements, Options0),
		^^merge_options(Options0, Options).

	canonical_frame(Frame0, Frame) :-
		(	var(Frame0) ->
			instantiation_error
		;	\+ is_list(Frame0) ->
			type_error(list, Frame0)
		;	Frame0 == [] ->
			domain_error(non_empty_list, Frame0)
		;	true
		),
		canonical_frame_elements(Frame0, Elements),
		sort(Elements, Frame).

	canonical_frame_elements([], []).
	canonical_frame_elements([Element| Elements], [Element| CanonicalElements]) :-
		(	ground(Element) ->
			true
		;	instantiation_error
		),
		(	memberchk(Element, Elements) ->
			domain_error(duplicate_frame_element, Element)
		;	true
		),
		canonical_frame_elements(Elements, CanonicalElements).

	canonical_focal_elements(FocalElements0, Frame, World, Tolerance, FocalElements) :-
		(	var(FocalElements0) ->
			instantiation_error
		;	\+ is_list(FocalElements0) ->
			type_error(list, FocalElements0)
		;	FocalElements0 == [] ->
			domain_error(non_empty_list, FocalElements0)
		;	true
		),
		canonical_focal_elements_(FocalElements0, Frame, World, [], 0.0, Tolerance, Canonical0),
		keysort(Canonical0, FocalElements).

	canonical_focal_elements_([], _Frame, _World, _Seen, Total, Tolerance, []) :-
		(	abs(Total - 1.0) =< Tolerance ->
			true
		;	domain_error(mass_sum, Total)
		).
	canonical_focal_elements_([FocalElement| FocalElements], Frame, World, Seen0, Total0, Tolerance, [Subset-Mass| Canonical]) :-
		(	var(FocalElement) ->
			instantiation_error
		;	FocalElement = Subset0-Mass ->
			true
		;	compound(FocalElement) ->
			domain_error(focal_element, FocalElement)
		;	type_error(pair, FocalElement)
		),
		canonical_subset(Subset0, Frame, Subset, invalid_focal_set),
		(	memberchk(Subset, Seen0) ->
			domain_error(duplicate_focal_set, Subset)
		;	true
		),
		(	World == closed, Subset == [] ->
			domain_error(closed_world_empty_mass, FocalElement)
		;	true
		),
		(	number(Mass), Mass > 0.0, Mass =< 1.0 ->
			true
		;	var(Mass) ->
			instantiation_error
		;	domain_error(mass, Mass)
		),
		Total1 is Total0 + Mass,
		canonical_focal_elements_(FocalElements, Frame, World, [Subset| Seen0], Total1, Tolerance, Canonical).

	canonical_subset(Subset0, Frame, Subset, ErrorType) :-
		(	var(Subset0) ->
			instantiation_error
		;	\+ is_list(Subset0) ->
			type_error(list, Subset0)
		;	true
		),
		check_subset_elements(Subset0, Frame, ErrorType),
		check_distinct_subset_elements(Subset0, ErrorType),
		sort(Subset0, Subset).

	check_subset_elements([], _Frame, _ErrorType).
	check_subset_elements([Element| Elements], Frame, ErrorType) :-
		(	ground(Element) ->
			true
		;	instantiation_error
		),
		(	set::memberchk(Element, Frame) ->
			true
		;	domain_error(ErrorType, Element)
		),
		check_subset_elements(Elements, Frame, ErrorType).

	check_distinct_subset_elements([], _ErrorType).
	check_distinct_subset_elements([Element| Elements], ErrorType) :-
		(	memberchk(Element, Elements) ->
			domain_error(ErrorType, Element)
		;	true
		),
		check_distinct_subset_elements(Elements, ErrorType).

	check_unit_mass(Mass) :-
		(	number(Mass), Mass >= 0.0, Mass =< 1.0 ->
			true
		;	var(Mass) ->
			instantiation_error
		;	type_error(number, Mass)
		).

	check_reliability(Reliability) :-
		(	number(Reliability), Reliability >= 0.0, Reliability =< 1.0 ->
			true
		;	var(Reliability) ->
			instantiation_error
		;	type_error(number, Reliability)
		).

	accumulate_mass(Key, Mass, Dictionary0, Dictionary) :-
		(	dictionary_lookup(Key, Previous, Dictionary0) ->
			Updated is Previous + Mass,
			dictionary_update(Dictionary0, Key, Updated, Dictionary)
		;	dictionary_insert(Dictionary0, Key, Mass, Dictionary)
		).

	positive_focal_elements([], []).
	positive_focal_elements([Subset-Mass| Pairs], FocalElements) :-
		(	Mass > 0.0 ->
			FocalElements = [Subset-Mass| Positive]
		;	FocalElements = Positive
		),
		positive_focal_elements(Pairs, Positive).

	valid_option(tolerance(Tolerance)) :-
		number(Tolerance),
		Tolerance > 0.0.
	valid_option(world(World)) :-
		once((World == closed; World == open)).
	valid_option(maximum_frame_size(Maximum)) :-
		integer(Maximum),
		Maximum > 0.
	valid_option(maximum_lattice_size(Maximum)) :-
		integer(Maximum),
		Maximum > 0.

	default_option(tolerance(1.0e-9)).
	default_option(world(closed)).
	default_option(maximum_frame_size(12)).
	default_option(maximum_lattice_size(65536)).

:- end_object.
