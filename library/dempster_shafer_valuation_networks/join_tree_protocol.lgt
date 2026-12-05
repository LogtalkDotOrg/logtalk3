%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- protocol(join_tree_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Protocol for functional Dempster-Shafer join-tree construction, calibration, and queries.',
		see_also is [valuation_protocol, valuation_combination_protocol]
	]).

	:- public(new/2).
	:- mode(new(+list(valuation), -join_tree), one_or_error).
	:- info(new/2, [
		comment is 'Builds an immutable join tree from valuations using default options.',
		argnames is ['Valuations', 'JoinTree'],
		exceptions is [
			'``Valuations`` or an element is insufficiently instantiated' - instantiation_error,
			'``Valuations`` is not a list' - type_error(list, 'Valuations'),
			'A valuation scope/domain is invalid, the graph is disconnected, or a clique exceeds the bound' - domain_error(join_tree, 'Term')
		]
	]).

	:- public(new/3).
	:- mode(new(+list(valuation), -join_tree, +list(compound)), one_or_error).
	:- info(new/3, [
		comment is 'Builds an immutable join tree using the given elimination and bound options.',
		argnames is ['Valuations', 'JoinTree', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'``Valuations`` or ``Options`` is not a list' - type_error(list, 'List'),
			'An option is not compound' - type_error(compound, 'Option'),
			'An option is unsupported' - domain_error(option, 'Option'),
			'The factor graph is disconnected' - domain_error(disconnected_join_tree, 'Components'),
			'A clique exceeds its configured bound' - domain_error(maximum_clique_size, 'Clique-Size'),
			'A running-intersection invariant is violated' - domain_error(running_intersection, 'Variable')
		]
	]).

	:- public(check_join_tree/1).
	:- mode(check_join_tree(@join_tree), one_or_error).
	:- info(check_join_tree/1, [
		comment is 'Checks clique, separator, and running-intersection invariants.',
		argnames is ['JoinTree'],
		exceptions is [
			'``JoinTree`` is a variable' - instantiation_error,
			'``JoinTree`` is malformed or violates the running-intersection property' - domain_error(join_tree, 'JoinTree')
		]
	]).

	:- public(valid_join_tree/1).
	:- mode(valid_join_tree(@join_tree), zero_or_one).
	:- info(valid_join_tree/1, [
		comment is 'True when the tree satisfies all structural invariants.',
		argnames is ['JoinTree']
	]).

	:- public(root/2).
	:- mode(root(+join_tree, -ground), one_or_error).
	:- info(root/2, [
		comment is 'Returns the stable root clique identifier.',
		argnames is ['JoinTree', 'Root'],
		exceptions is [
			'``JoinTree`` is insufficiently instantiated' - instantiation_error,
			'``JoinTree`` is malformed' - domain_error(join_tree, 'JoinTree')
		]
	]).

	:- public(cliques/2).
	:- mode(cliques(+join_tree, -list(pair)), one_or_error).
	:- info(cliques/2, [
		comment is 'Returns canonical clique-valuation pairs.',
		argnames is ['JoinTree', 'Cliques'],
		exceptions is [
			'``JoinTree`` is insufficiently instantiated' - instantiation_error,
			'``JoinTree`` is malformed' - domain_error(join_tree, 'JoinTree')
		]
	]).

	:- public(separators/2).
	:- mode(separators(+join_tree, -list(compound)), one_or_error).
	:- info(separators/2, [
		comment is 'Returns canonical directed or undirected separator descriptors.',
		argnames is ['JoinTree', 'Separators'],
		exceptions is [
			'``JoinTree`` is insufficiently instantiated' - instantiation_error,
			'``JoinTree`` is malformed' - domain_error(join_tree, 'JoinTree')
		]
	]).

	:- public(calibrate/2).
	:- mode(calibrate(+join_tree, -join_tree), one_or_error).
	:- info(calibrate/2, [
		comment is 'Runs functional collect/distribute message passing using default options.',
		argnames is ['JoinTree', 'Calibrated'],
		exceptions is [
			'``JoinTree`` or a valuation is insufficiently instantiated' - instantiation_error,
			'``JoinTree`` is malformed' - domain_error(join_tree, 'JoinTree'),
			'A local valuation operation fails' - domain_error(valuation, 'Valuation')
		]
	]).

	:- public(calibrate/3).
	:- mode(calibrate(+join_tree, -join_tree, +list(compound)), one_or_error).
	:- info(calibrate/3, [
		comment is 'Calibrates a join tree using the given rule and numeric options.',
		argnames is ['JoinTree', 'Calibrated', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'``Options`` is not a list' - type_error(list, 'Options'),
			'An option is not compound' - type_error(compound, 'Option'),
			'The tree is malformed' - domain_error(join_tree, 'JoinTree'),
			'An option or local valuation/message is invalid' - domain_error(option, 'Option')
		]
	]).

	:- public(query/3).
	:- mode(query(+join_tree, +list(atom), -valuation), one_or_error).
	:- info(query/3, [
		comment is 'Returns the exact calibrated marginal on a covered scope.',
		argnames is ['JoinTree', 'Scope', 'Marginal'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'``Scope`` is not a list' - type_error(list, 'Scope'),
			'The scope is uncovered, empty, or duplicated, or finalization detects total conflict' - domain_error(query_scope, 'Scope')
		]
	]).

	:- public(query/4).
	:- mode(query(+join_tree, +list(atom), -valuation, +list(compound)), one_or_error).
	:- info(query/4, [
		comment is 'Returns a calibrated marginal using finalization and approximation options.',
		argnames is ['JoinTree', 'Scope', 'Marginal', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'``Scope`` or ``Options`` is not a list' - type_error(list, 'List'),
			'An option is not compound' - type_error(compound, 'Option'),
			'The scope is uncovered or malformed' - domain_error(query_scope, 'Scope'),
			'The final rule is unsupported' - domain_error(final_rule, 'Rule'),
			'The non-conflicting marginal mass is zero within tolerance' - domain_error(total_valuation_conflict, 'Mass')
		]
	]).

	:- public(diagnostics/2).
	:- mode(diagnostics(+join_tree, -list(compound)), one_or_error).
	:- info(diagnostics/2, [
		comment is 'Returns immutable structural and message-growth diagnostics.',
		argnames is ['JoinTree', 'Diagnostics'],
		exceptions is [
			'``JoinTree`` is insufficiently instantiated' - instantiation_error,
			'``JoinTree`` is malformed' - domain_error(join_tree, 'JoinTree')
		]
	]).

	:- public(diagnostic/2).
	:- mode(diagnostic(+join_tree, ?compound), zero_or_more).
	:- info(diagnostic/2, [
		comment is 'Enumerates individual join-tree diagnostics.',
		argnames is ['JoinTree', 'Diagnostic']
	]).

:- end_protocol.
