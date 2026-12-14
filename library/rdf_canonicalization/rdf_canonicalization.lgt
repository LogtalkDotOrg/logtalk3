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


:- object(rdf_canonicalization(_Representation_),
	imports(options)).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		parameters is ['Representation' - 'Literal lexical form representation.'],
		comment is 'RDF dataset canonicalization implementing the W3C RDF Dataset Canonicalization algorithm RDFC-1.0: blank nodes are deterministically relabeled so that isomorphic datasets are mapped to the same sorted list of quads and to the same canonical N-Quads document.',
		remarks is [
			'Statements' - 'Graphs are represented by lists of triples (``t(Subject, Predicate, Object)``) and datasets by lists of quads (``q(Subject, Predicate, Object, Graph)``). Triples are handled as quads in the default graph. Statements are handled as a set: the order of the statements and duplicated statements are irrelevant.',
			'Canonical labels' - 'Blank nodes are relabeled as ``c14n0``, ``c14n1``, etc. The canonical list of quads and the canonical N-Quads document are sorted in Unicode code point order of the canonical N-Quads lines.',
			'Hash algorithms' - 'The ``hash(Algorithm)`` option selects the hash algorithm: ``sha256`` (default) or ``sha384``. The hash algorithms are implemented by the ``hashes`` library, which is only available on backend Prolog compilers supporting unbounded integer arithmetic.',
			'Dataset poisoning' - 'The ``poison_limit(Limit)`` option sets the maximum number of calls to the Hash N-Degree Quads algorithm (including the recursive calls) when computing the N-degree hash of each blank node with a shared first degree hash. When exceeded, a ``resource_error(poison_limit)`` exception is thrown. This protects against datasets crafted to make the algorithm run for an impractically long time (e.g., large cliques of indistinguishable blank nodes).',
			'RDF 1.2 triple terms' - 'The RDFC-1.0 algorithm is only specified for RDF 1.1 datasets. Blank nodes inside triple terms are handled as blank nodes of the subject or object position of the statement where the triple term occurs (and are serialized using the ``<<( Subject Predicate Object )>>`` syntax of the RDF 1.2 canonical N-Quads syntax). This is an assumption and the results may differ from the ones of the future RDF 1.2 version of the algorithm.'
		],
		see_also is [rdf_isomorphism, n_quads, rdf]
	]).

	:- uses(avltree, [
		as_dictionary/2 as dictionary_from_pairs/2, insert/4 as dictionary_insert/4,
		lookup/3 as dictionary_lookup/3
	]).

	:- uses(list, [
		append/2, append/3, member/2, msort/2, reverse/2
	]).

	:- uses(pairs, [
		group_sorted_by_key/2, keys/2, values/2
	]).

	:- uses(rdf(_Representation_), [
		well_formed_quad/1, well_formed_triple/1
	]).

	:- uses(type, [
		check/3
	]).

	:- uses(user, [
		atomic_concat/3
	]).

	:- public(canonicalize/2).
	:- mode(canonicalize(+list(compound), -list(compound)), one_or_error).
	:- info(canonicalize/2, [
		comment is 'Canonicalizes a list of statements (triples or quads) using the RDFC-1.0 algorithm with the default options. Returns the list of quads (``q(Subject, Predicate, Object, Graph)``, with ``default`` for the default graph) with the blank nodes relabeled (``bnode(c14n0)``, ``bnode(c14n1)``, etc.) sorted in code point order of their canonical N-Quads lines.',
		argnames is ['Statements', 'Canonical'],
		exceptions is [
			'``Statements`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Statements`` is neither a partial list nor a list' - type_error(list, 'Statements'),
			'An element ``Statement`` of ``Statements`` is not ground' - instantiation_error,
			'An element ``Statement`` of ``Statements`` is ground but not a well-formed triple or quad' - domain_error(rdf_statement, 'Statement'),
			'The limit of calls to the Hash N-Degree Quads algorithm is exceeded' - resource_error(poison_limit)
		]
	]).

	:- public(canonicalize/3).
	:- mode(canonicalize(+list(compound), -list(compound), +list(compound)), one_or_error).
	:- info(canonicalize/3, [
		comment is 'Canonicalizes a list of statements (triples or quads) using the RDFC-1.0 algorithm. The result is as for the ``canonicalize/2`` predicate. Supported options: ``hash(Algorithm)`` (``sha256``, the default, or ``sha384``) and ``poison_limit(Limit)`` (a positive integer; default 1000) for the maximum number of calls to the Hash N-Degree Quads algorithm (including the recursive calls) for each blank node.',
		argnames is ['Statements', 'Canonical', 'Options'],
		exceptions is [
			'``Statements`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Statements`` is neither a partial list nor a list' - type_error(list, 'Statements'),
			'An element ``Statement`` of ``Statements`` is not ground' - instantiation_error,
			'An element ``Statement`` of ``Statements`` is ground but not a well-formed triple or quad' - domain_error(rdf_statement, 'Statement'),
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The limit of calls to the Hash N-Degree Quads algorithm is exceeded' - resource_error(poison_limit)
		]
	]).

	:- public(canonical_form/2).
	:- mode(canonical_form(+list(compound), -atom), one_or_error).
	:- info(canonical_form/2, [
		comment is 'Canonicalizes a list of statements (triples or quads) using the RDFC-1.0 algorithm with the default options and returns the canonical N-Quads document as an atom: the canonical N-Quads lines, sorted in code point order, each one terminated by a line feed.',
		argnames is ['Statements', 'Text'],
		exceptions is [
			'``Statements`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Statements`` is neither a partial list nor a list' - type_error(list, 'Statements'),
			'An element ``Statement`` of ``Statements`` is not ground' - instantiation_error,
			'An element ``Statement`` of ``Statements`` is ground but not a well-formed triple or quad' - domain_error(rdf_statement, 'Statement'),
			'The limit of calls to the Hash N-Degree Quads algorithm is exceeded' - resource_error(poison_limit)
		]
	]).

	:- public(canonical_form/3).
	:- mode(canonical_form(+list(compound), -atom, +list(compound)), one_or_error).
	:- info(canonical_form/3, [
		comment is 'Canonicalizes a list of statements (triples or quads) using the RDFC-1.0 algorithm and returns the canonical N-Quads document as an atom. Supported options: see the ``canonicalize/3`` predicate.',
		argnames is ['Statements', 'Text', 'Options'],
		exceptions is [
			'``Statements`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Statements`` is neither a partial list nor a list' - type_error(list, 'Statements'),
			'An element ``Statement`` of ``Statements`` is not ground' - instantiation_error,
			'An element ``Statement`` of ``Statements`` is ground but not a well-formed triple or quad' - domain_error(rdf_statement, 'Statement'),
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The limit of calls to the Hash N-Degree Quads algorithm is exceeded' - resource_error(poison_limit)
		]
	]).

	:- public(issued_identifiers/2).
	:- mode(issued_identifiers(+list(compound), -list(pair)), one_or_error).
	:- info(issued_identifiers/2, [
		comment is 'Canonicalizes a list of statements (triples or quads) using the RDFC-1.0 algorithm with the default options and returns the issued identifiers map as a list of ``OldLabel-NewLabel`` pairs of atoms, in the order of issuance (e.g., ``e0-c14n0``). Blank nodes that do not occur in the statements are not represented.',
		argnames is ['Statements', 'Pairs'],
		exceptions is [
			'``Statements`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Statements`` is neither a partial list nor a list' - type_error(list, 'Statements'),
			'An element ``Statement`` of ``Statements`` is not ground' - instantiation_error,
			'An element ``Statement`` of ``Statements`` is ground but not a well-formed triple or quad' - domain_error(rdf_statement, 'Statement'),
			'The limit of calls to the Hash N-Degree Quads algorithm is exceeded' - resource_error(poison_limit)
		]
	]).

	:- public(issued_identifiers/3).
	:- mode(issued_identifiers(+list(compound), -list(pair), +list(compound)), one_or_error).
	:- info(issued_identifiers/3, [
		comment is 'Canonicalizes a list of statements (triples or quads) using the RDFC-1.0 algorithm and returns the issued identifiers map as in the ``issued_identifiers/2`` predicate. Supported options: see the ``canonicalize/3`` predicate.',
		argnames is ['Statements', 'Pairs', 'Options'],
		exceptions is [
			'``Statements`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Statements`` is neither a partial list nor a list' - type_error(list, 'Statements'),
			'An element ``Statement`` of ``Statements`` is not ground' - instantiation_error,
			'An element ``Statement`` of ``Statements`` is ground but not a well-formed triple or quad' - domain_error(rdf_statement, 'Statement'),
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The limit of calls to the Hash N-Degree Quads algorithm is exceeded' - resource_error(poison_limit)
		]
	]).

	canonicalize(Statements, Canonical) :-
		canonicalization(Statements, Pairs, _, []),
		values(Pairs, Canonical).

	canonicalize(Statements, Canonical, Options) :-
		canonicalization(Statements, Pairs, _, Options),
		values(Pairs, Canonical).

	canonical_form(Statements, Text) :-
		canonicalization(Statements, Pairs, _, []),
		text(Pairs, Text).

	canonical_form(Statements, Text, Options) :-
		canonicalization(Statements, Pairs, _, Options),
		text(Pairs, Text).

	issued_identifiers(Statements, Pairs) :-
		canonicalization(Statements, _, Pairs, []).

	issued_identifiers(Statements, Pairs, Options) :-
		canonicalization(Statements, _, Pairs, Options).

	text(Pairs, Text) :-
		keys(Pairs, Lines),
		append(Lines, Codes),
		(	_Representation_ \== atom,
			current_logtalk_flag(unicode, unsupported) ->
			utf_8_character_set::codes_to_bytes(Codes, Native)
		;	Native = Codes
		),
		atom_codes(Text, Native).

	% options (see the options library)

	default_option(hash(sha256)).
	default_option(poison_limit(1000)).

	valid_option(hash(Algorithm)) :-
		once((Algorithm == sha256; Algorithm == sha384)).
	valid_option(poison_limit(Limit)) :-
		integer(Limit),
		Limit > 0.

	% statements

	check_statements([]).
	check_statements([Statement| Statements]) :-
		(	\+ ground(Statement) ->
			instantiation_error
		;	(	well_formed_triple(Statement) ->
				true
			;	well_formed_quad(Statement) ->
				true
			;	domain_error(rdf_statement, Statement)
			)
		),
		check_statements(Statements).

	to_quads([], []).
	to_quads([Statement| Statements], [Quad| Quads]) :-
		(	Statement = t(Subject, Predicate, Object) ->
			Quad = q(Subject, Predicate, Object, default)
		;	Quad = Statement
		),
		to_quads(Statements, Quads).

	% canonicalization context: ctx(HashObject, BlankNodeToQuadsMap, FirstDegreeHashes, PoisonLimit)

	% returns the canonical quads paired with their canonical N-Quads lines
	% (sorted by line) and the issued identifiers map pairs
	canonicalization(Statements, Pairs, Issued, Options) :-
		context(Context),
		check(list, Statements, Context),
		^^check_options(Options),
		^^merge_options(Options, Merged),
		^^option(hash(Hash), Merged),
		^^option(poison_limit(Limit), Merged),
		check_statements(Statements),
		to_quads(Statements, Quads0),
		sort(Quads0, Quads),
		blank_node_quads(Quads, BlankNodeQuads),
		dictionary_from_pairs(BlankNodeQuads, Map),
		first_degree_hashes(BlankNodeQuads, Hash, FirstPairs),
		dictionary_from_pairs(FirstPairs, FirstDegree),
		hash_blank_nodes(FirstPairs, HashPairs),
		Ctx = ctx(Hash, Map, FirstDegree, Limit),
		new_issuer(c14n, Canonical0),
		unique_hashes(HashPairs, Canonical0, Canonical1, Shared),
		shared_hashes(Shared, Ctx, Canonical1, Canonical),
		issuer_pairs(Canonical, Issued),
		dictionary_from_pairs(Issued, Labels),
		relabel_quads(Quads, Labels, Relabeled),
		serialize_quads(Relabeled, Pairs0),
		keysort(Pairs0, Pairs).

	% blank node to quads map: Label-Quads pairs sorted by label
	blank_node_quads(Quads, BlankNodeQuads) :-
		findall(
			Label-Quad,
			(member(Quad, Quads), quad_labels(Quad, Labels), member(Label, Labels)),
			Pairs0
		),
		keysort(Pairs0, Pairs),
		group_sorted_by_key(Pairs, BlankNodeQuads).

	% sorted list of the labels of the blank nodes of a quad
	quad_labels(q(Subject, Predicate, Object, Graph), Labels) :-
		terms_labels([Subject, Predicate, Object, Graph], [], Labels0),
		sort(Labels0, Labels).

	terms_labels([], Labels, Labels).
	terms_labels([Term| Terms], Labels0, Labels) :-
		term_labels_(Term, Labels0, Labels1),
		terms_labels(Terms, Labels1, Labels).

	term_labels_(bnode(Label), Labels, [Label| Labels]) :-
		!.
	term_labels_(triple_term(Subject, Predicate, Object), Labels0, Labels) :-
		!,
		terms_labels([Subject, Predicate, Object], Labels0, Labels).
	term_labels_(_, Labels, Labels).

	% blank nodes of a quad component (subject, object, or graph name)
	component_labels(Term, Labels) :-
		term_labels_(Term, [], Labels0),
		sort(Labels0, Labels).

	% Step 3 of the canonicalization algorithm
	first_degree_hashes([], _, []).
	first_degree_hashes([Label-Quads| BlankNodeQuads], Hash, [Label-FirstDegree| Pairs]) :-
		hash_first_degree(Quads, Label, Hash, FirstDegree),
		first_degree_hashes(BlankNodeQuads, Hash, Pairs).

	% Hash First Degree Quads algorithm
	hash_first_degree(Quads, Reference, Hash, FirstDegree) :-
		reference_lines(Quads, Reference, Lines0),
		msort(Lines0, Lines),
		append(Lines, Codes),
		hash_codes(Hash, Codes, FirstDegree).

	reference_lines([], _, []).
	reference_lines([Quad| Quads], Reference, [Line| Lines]) :-
		phrase(quad_line(reference(Reference), Quad), Line),
		reference_lines(Quads, Reference, Lines).

	% hash to blank nodes map: Hash-Labels pairs sorted by hash
	hash_blank_nodes(FirstPairs, HashPairs) :-
		findall(Hash-Label, member(Label-Hash, FirstPairs), Pairs0),
		keysort(Pairs0, Pairs),
		group_sorted_by_key(Pairs, HashPairs).

	% Step 4: blank nodes with unique first degree hashes
	unique_hashes([], Issuer, Issuer, []).
	unique_hashes([Hash-Labels| Pairs], Issuer0, Issuer, Shared) :-
		(	Labels = [Label] ->
			issue_identifier(Issuer0, Label, _, Issuer1),
			unique_hashes(Pairs, Issuer1, Issuer, Shared)
		;	Shared = [Hash-Labels| Shared1],
			unique_hashes(Pairs, Issuer0, Issuer, Shared1)
		).

	% Step 5: blank nodes with shared first degree hashes
	shared_hashes([], _, Issuer, Issuer).
	shared_hashes([_-Labels| Shared], Ctx, Issuer0, Issuer) :-
		hash_paths(Labels, Ctx, Issuer0, Results0),
		keysort(Results0, Results),
		issue_results(Results, Issuer0, Issuer1),
		shared_hashes(Shared, Ctx, Issuer1, Issuer).

	% the limit of calls to the Hash N-Degree Quads algorithm applies to each blank node
	hash_paths([], _, _, []).
	hash_paths([Label| Labels], Ctx, Canonical, Results) :-
		(	issued_identifier(Canonical, Label, _) ->
			hash_paths(Labels, Ctx, Canonical, Results)
		;	new_issuer(b, Temporary0),
			issue_identifier(Temporary0, Label, _, Temporary1),
			hash_n_degree_quads(Label, Temporary1, Ctx, Canonical, 0, _, Hash, Temporary),
			Results = [Hash-Temporary| Results1],
			hash_paths(Labels, Ctx, Canonical, Results1)
		).

	issue_results([], Issuer, Issuer).
	issue_results([_-Temporary| Results], Issuer0, Issuer) :-
		issuer_pairs(Temporary, Pairs),
		issue_pairs(Pairs, Issuer0, Issuer1),
		issue_results(Results, Issuer1, Issuer).

	issue_pairs([], Issuer, Issuer).
	issue_pairs([Label-_| Pairs], Issuer0, Issuer) :-
		issue_identifier(Issuer0, Label, _, Issuer1),
		issue_pairs(Pairs, Issuer1, Issuer).

	% identifier issuer: issuer(Prefix, Counter, IssuedMap, ReversedIssuedPairs)

	new_issuer(Prefix, issuer(Prefix, 0, Map, [])) :-
		dictionary_from_pairs([], Map).

	issued_identifier(issuer(_, _, Map, _), Label, Identifier) :-
		dictionary_lookup(Label, Identifier, Map).

	% Issue Identifier algorithm
	issue_identifier(Issuer0, Label, Identifier, Issuer) :-
		(	issued_identifier(Issuer0, Label, Identifier0) ->
			Identifier = Identifier0,
			Issuer = Issuer0
		;	Issuer0 = issuer(Prefix, Counter0, Map0, Pairs),
			atomic_concat(Prefix, Counter0, Identifier),
			Counter is Counter0 + 1,
			dictionary_insert(Map0, Label, Identifier, Map),
			Issuer = issuer(Prefix, Counter, Map, [Label-Identifier| Pairs])
		).

	% pairs in order of issuance
	issuer_pairs(issuer(_, _, _, Pairs0), Pairs) :-
		reverse(Pairs0, Pairs).

	% Hash Related Blank Node algorithm
	hash_related_blank_node(Related, Quad, Position, Issuer, Ctx, Canonical, Hash) :-
		Ctx = ctx(HashObject, _, FirstDegree, _),
		Quad = q(_, iri(Predicate), _, _),
		position_code(Position, Code),
		(	Position == g ->
			Codes0 = [Code| Codes1]
		;	Codes0 = [Code, 0'<| Codes2],
			atom_codes(Predicate, PredicateCodes),
			append(PredicateCodes, [0'>| Codes1], Codes2)
		),
		(	issued_identifier(Canonical, Related, Identifier) ->
			Codes1 = [0'_, 0':| Codes3],
			atom_codes(Identifier, IdentifierCodes),
			Codes3 = IdentifierCodes
		;	issued_identifier(Issuer, Related, Identifier) ->
			Codes1 = [0'_, 0':| Codes3],
			atom_codes(Identifier, IdentifierCodes),
			Codes3 = IdentifierCodes
		;	dictionary_lookup(Related, RelatedHash, FirstDegree),
			atom_codes(RelatedHash, Codes1)
		),
		hash_codes(HashObject, Codes0, Hash).

	position_code(s, 0's).
	position_code(o, 0'o).
	position_code(g, 0'g).

	% Hash N-Degree Quads algorithm; the number of calls is limited
	hash_n_degree_quads(Identifier, Issuer0, Ctx, Canonical, Calls0, Calls, Hash, Issuer) :-
		Ctx = ctx(HashObject, Map, _, Limit),
		Calls1 is Calls0 + 1,
		(	Calls1 > Limit ->
			resource_error(poison_limit)
		;	true
		),
		dictionary_lookup(Identifier, Quads, Map),
		related_hashes(Quads, Identifier, Issuer0, Ctx, Canonical, Pairs0),
		keysort(Pairs0, Pairs),
		group_sorted_by_key(Pairs, Related),
		related_groups(Related, Ctx, Canonical, Issuer0, Calls1, Calls, '', Data, Issuer),
		atom_codes(Data, DataCodes),
		hash_codes(HashObject, DataCodes, Hash).

	% step 3: pairs RelatedHash-RelatedLabel in the order of the components of the quads
	related_hashes([], _, _, _, _, []).
	related_hashes([Quad| Quads], Identifier, Issuer, Ctx, Canonical, Pairs) :-
		Quad = q(Subject, _, Object, Graph),
		components_hashes([s-Subject, o-Object, g-Graph], Quad, Identifier, Issuer, Ctx, Canonical, Pairs, Pairs1),
		related_hashes(Quads, Identifier, Issuer, Ctx, Canonical, Pairs1).

	components_hashes([], _, _, _, _, _, Pairs, Pairs).
	components_hashes([Position-Term| Components], Quad, Identifier, Issuer, Ctx, Canonical, Pairs0, Pairs) :-
		component_labels(Term, Labels),
		labels_hashes(Labels, Position, Quad, Identifier, Issuer, Ctx, Canonical, Pairs0, Pairs1),
		components_hashes(Components, Quad, Identifier, Issuer, Ctx, Canonical, Pairs1, Pairs).

	labels_hashes([], _, _, _, _, _, _, Pairs, Pairs).
	labels_hashes([Label| Labels], Position, Quad, Identifier, Issuer, Ctx, Canonical, Pairs0, Pairs) :-
		(	Label == Identifier ->
			Pairs0 = Pairs1
		;	hash_related_blank_node(Label, Quad, Position, Issuer, Ctx, Canonical, Hash),
			Pairs0 = [Hash-Label| Pairs1]
		),
		labels_hashes(Labels, Position, Quad, Identifier, Issuer, Ctx, Canonical, Pairs1, Pairs).

	% step 5 of the Hash N-Degree Quads algorithm
	related_groups([], _, _, Issuer, Calls, Calls, Data, Data, Issuer).
	related_groups([RelatedHash-Labels| Groups], Ctx, Canonical, Issuer0, Calls0, Calls, Data0, Data, Issuer) :-
		atom_concat(Data0, RelatedHash, Data1),
		msort(Labels, Permutation),
		chosen_path(Permutation, Ctx, Canonical, Issuer0, Calls0, Calls1, none, chosen(Path, Issuer1)),
		atom_concat(Data1, Path, Data2),
		related_groups(Groups, Ctx, Canonical, Issuer1, Calls1, Calls, Data2, Data, Issuer).

	% tries the permutations of the related blank nodes in lexicographic order
	% (permutations that only differ in the order of identical labels are not repeated)
	chosen_path(Permutation, Ctx, Canonical, Issuer0, Calls0, Calls, Chosen0, Chosen) :-
		try_permutation(Permutation, Ctx, Canonical, Issuer0, Calls0, Calls1, Chosen0, Chosen1),
		(	next_permutation(Permutation, Next) ->
			chosen_path(Next, Ctx, Canonical, Issuer0, Calls1, Calls, Chosen1, Chosen)
		;	Calls = Calls1,
			Chosen = Chosen1
		).

	try_permutation(Permutation, Ctx, Canonical, Issuer0, Calls0, Calls, Chosen0, Chosen) :-
		(	permutation_path(Permutation, Canonical, Chosen0, Issuer0, '', Path0, Issuer1, [], Recursion0) ->
			reverse(Recursion0, Recursion),
			recursion_path(Recursion, Ctx, Canonical, Chosen0, Path0, Path, Issuer1, Issuer, Calls0, Calls, Status),
			(	Status == done,
				(	Chosen0 == none ->
					true
				;	Chosen0 = chosen(ChosenPath, _),
					Path @< ChosenPath
				) ->
				Chosen = chosen(Path, Issuer)
			;	Chosen = Chosen0
			)
		;	Calls = Calls0,
			Chosen = Chosen0
		).

	% step 5.4.4: fails if the permutation can be discarded
	permutation_path([], _, _, Issuer, Path, Path, Issuer, Recursion, Recursion).
	permutation_path([Related| Permutation], Canonical, Chosen, Issuer0, Path0, Path, Issuer, Recursion0, Recursion) :-
		(	issued_identifier(Canonical, Related, Identifier) ->
			Issuer1 = Issuer0,
			Recursion1 = Recursion0
		;	(	issued_identifier(Issuer0, Related, _) ->
				Recursion1 = Recursion0
			;	Recursion1 = [Related| Recursion0]
			),
			issue_identifier(Issuer0, Related, Identifier, Issuer1)
		),
		atom_concat(Path0, '_:', Path1),
		atom_concat(Path1, Identifier, Path2),
		\+ discard(Chosen, Path2),
		permutation_path(Permutation, Canonical, Chosen, Issuer1, Path2, Path, Issuer, Recursion1, Recursion).

	% step 5.4.5
	recursion_path([], _, _, _, Path, Path, Issuer, Issuer, Calls, Calls, done).
	recursion_path([Related| Recursion], Ctx, Canonical, Chosen, Path0, Path, Issuer0, Issuer, Calls0, Calls, Status) :-
		hash_n_degree_quads(Related, Issuer0, Ctx, Canonical, Calls0, Calls1, Hash, Issuer1),
		issue_identifier(Issuer1, Related, Identifier, Issuer2),
		atom_concat(Path0, '_:', Path1),
		atom_concat(Path1, Identifier, Path2),
		atom_concat(Path2, '<', Path3),
		atom_concat(Path3, Hash, Path4),
		atom_concat(Path4, '>', Path5),
		(	discard(Chosen, Path5) ->
			Path = Path5,
			Issuer = Issuer2,
			Calls = Calls1,
			Status = discarded
		;	recursion_path(Recursion, Ctx, Canonical, Chosen, Path5, Path, Issuer2, Issuer, Calls1, Calls, Status)
		).

	% the path is not shorter than the chosen path and greater than it
	discard(chosen(ChosenPath, _), Path) :-
		atom_length(Path, Length),
		atom_length(ChosenPath, ChosenLength),
		Length >= ChosenLength,
		Path @> ChosenPath.

	% next permutation in lexicographic order of a sorted list (possibly with repeated elements)
	next_permutation(Permutation, Next) :-
		reverse(Permutation, Reversed),
		pivot(Reversed, [], Suffix, Pivot, Rest),
		successor(Suffix, Pivot, Successor, Suffix1),
		reverse(Rest, Prefix),
		append(Prefix, [Successor| Suffix1], Next).

	% Suffix is the ascending reversed non-increasing suffix of the permutation
	pivot([Element1, Element2| Elements], Suffix0, Suffix, Pivot, Rest) :-
		(	Element2 @< Element1 ->
			append(Suffix0, [Element1], Suffix),
			Pivot = Element2,
			Rest = Elements
		;	append(Suffix0, [Element1], Suffix1),
			pivot([Element2| Elements], Suffix1, Suffix, Pivot, Rest)
		).

	% replaces the first element of the ascending suffix greater than the pivot by the pivot
	successor([Element| Elements], Pivot, Successor, Suffix) :-
		(	Pivot @< Element ->
			Successor = Element,
			Suffix = [Pivot| Elements]
		;	Suffix = [Element| Suffix1],
			successor(Elements, Pivot, Successor, Suffix1)
		).

	% hashing

	hash_codes(HashObject, Codes, Hash) :-
		utf8_bytes(Codes, Bytes),
		HashObject::hash(Bytes, Hash).

	utf8_bytes([], []).
	utf8_bytes([Code| Codes], Bytes) :-
		utf8_bytes(Code, Bytes, Bytes1),
		utf8_bytes(Codes, Bytes1).

	utf8_bytes(Code, Bytes0, Bytes) :-
		(	Code < 0x80 ->
			Bytes0 = [Code| Bytes]
		;	Code < 0x800 ->
			Byte1 is 0xC0 \/ (Code >> 6),
			Byte2 is 0x80 \/ (Code /\ 0x3F),
			Bytes0 = [Byte1, Byte2| Bytes]
		;	Code < 0x10000 ->
			Byte1 is 0xE0 \/ (Code >> 12),
			Byte2 is 0x80 \/ ((Code >> 6) /\ 0x3F),
			Byte3 is 0x80 \/ (Code /\ 0x3F),
			Bytes0 = [Byte1, Byte2, Byte3| Bytes]
		;	Byte1 is 0xF0 \/ (Code >> 18),
			Byte2 is 0x80 \/ ((Code >> 12) /\ 0x3F),
			Byte3 is 0x80 \/ ((Code >> 6) /\ 0x3F),
			Byte4 is 0x80 \/ (Code /\ 0x3F),
			Bytes0 = [Byte1, Byte2, Byte3, Byte4| Bytes]
		).

	% canonical N-Quads

	relabel_quads([], _, []).
	relabel_quads([q(Subject0, Predicate, Object0, Graph0)| Quads0], Labels, [q(Subject, Predicate, Object, Graph)| Quads]) :-
		relabel_term(Subject0, Labels, Subject),
		relabel_term(Object0, Labels, Object),
		relabel_term(Graph0, Labels, Graph),
		relabel_quads(Quads0, Labels, Quads).

	relabel_term(bnode(Label0), Labels, bnode(Label)) :-
		!,
		dictionary_lookup(Label0, Label, Labels).
	relabel_term(triple_term(Subject0, Predicate, Object0), Labels, triple_term(Subject, Predicate, Object)) :-
		!,
		relabel_term(Subject0, Labels, Subject),
		relabel_term(Object0, Labels, Object).
	relabel_term(Term, _, Term).

	serialize_quads([], []).
	serialize_quads([Quad| Quads], [Line-Quad| Pairs]) :-
		phrase(quad_line(canonical, Quad), Line),
		serialize_quads(Quads, Pairs).

	quad_line(Mode, q(Subject, Predicate, Object, Graph)) -->
		term(Subject, Mode),
		[32],
		term(Predicate, Mode),
		[32],
		term(Object, Mode),
		graph_name(Graph, Mode),
		[32, 0'., 0'\n].

	graph_name(default, _) -->
		!,
		[].
	graph_name(Graph, Mode) -->
		[32],
		term(Graph, Mode).

	term(iri(IRI), _) -->
		[0'<],
		atom_text(IRI),
		[0'>].
	term(bnode(Label), Mode) -->
		[0'_, 0':],
		{blank_node_label(Mode, Label, Identifier)},
		atom_text(Identifier).
	term(literal(Lexical, Datatype), _) -->
		literal_text(Lexical),
		(	{Datatype == 'http://www.w3.org/2001/XMLSchema#string'} ->
			[]
		;	[0'^, 0'^, 0'<],
			atom_text(Datatype),
			[0'>]
		).
	term(lang_literal(Lexical, Tag), _) -->
		literal_text(Lexical),
		[0'@],
		atom_text(Tag).
	term(dir_lang_literal(Lexical, Tag, Direction), _) -->
		literal_text(Lexical),
		[0'@],
		atom_text(Tag),
		[0'-, 0'-],
		atom_text(Direction).
	term(triple_term(Subject, Predicate, Object), Mode) -->
		[0'<, 0'<, 0'(, 32],
		term(Subject, Mode),
		[32],
		term(Predicate, Mode),
		[32],
		term(Object, Mode),
		[32, 0'), 0'>, 0'>].

	% the a and z placeholders of the Hash First Degree Quads algorithm
	% or the labels of the already relabeled quads
	blank_node_label(reference(Reference), Label, Identifier) :-
		(	Label == Reference ->
			Identifier = a
		;	Identifier = z
		).
	blank_node_label(canonical, Label, Label).

	atom_text(Atom) -->
		{atom_codes(Atom, Codes)},
		codes_text(Codes).

	codes_text([]) -->
		[].
	codes_text([Code| Codes]) -->
		[Code],
		codes_text(Codes).

	literal_text(Lexical) -->
		[0'"],
		{rdf_text(_Representation_)::to_codes(Lexical, Codes)},
		literal_codes(Codes),
		[0'"].

	literal_codes([]) -->
		[].
	literal_codes([Code| Codes]) -->
		literal_code(Code),
		literal_codes(Codes).

	% canonical N-Quads escapes
	literal_code(0'\b) --> !, [0'\\, 0'b].
	literal_code(0'\t) --> !, [0'\\, 0't].
	literal_code(0'\n) --> !, [0'\\, 0'n].
	literal_code(0'\f) --> !, [0'\\, 0'f].
	literal_code(0'\r) --> !, [0'\\, 0'r].
	literal_code(0'") --> !, [0'\\, 0'"].
	literal_code(0'\\) --> !, [0'\\, 0'\\].
	literal_code(Code) -->
		{Code < 0x20 ; Code == 0x7F ; Code == 0xFFFE ; Code == 0xFFFF},
		!,
		uchar(Code).
	literal_code(Code) -->
		[Code].

	% numeric escape sequence with four uppercase hexadecimal digits
	uchar(Code) -->
		[0'\\, 0'u],
		hex_digit(Code, 12),
		hex_digit(Code, 8),
		hex_digit(Code, 4),
		hex_digit(Code, 0).

	hex_digit(Code, Shift) -->
		{	Digit is (Code >> Shift) /\ 0xF,
			(	Digit < 10 ->
				Hex is 0'0 + Digit
			;	Hex is 0'A + Digit - 10
			)
		},
		[Hex].

:- end_object.


:- object(rdf_canonicalization,
	extends(rdf_canonicalization(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'RDF dataset canonicalization using atom lexical forms.'
	]).

:- end_object.
