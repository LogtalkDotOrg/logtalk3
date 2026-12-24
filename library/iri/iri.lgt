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


:- object(iri(_Representation_),
	imports(options)).

	:- info([
		version is 1:0:1,
		author is 'Paulo Moura',
		date is 2026-12-24,
		comment is 'Internationalized Resource Identifier (IRI) validating, parsing, generating, resolving, relativizing, and converting predicates following the RFC 3987 grammar and RFC 3986 nomenclature. Unlike the ``url`` library, no predicate (except ``normalize/2`` and ``equivalent/2``) ever normalizes its arguments: IRIs are compared and resolved by code points, as required by RDF.',
		parameters is [
			'Representation' - 'IRI and its components representation. Valid values are ``atom``, ``codes``, and ``chars``.'
		],
		see_also is [url(_)]
	]).

	:- public(valid/1).
	:- mode(valid(++text), zero_or_one).
	:- info(valid/1, [
		comment is 'True iff the argument is a valid IRI as per RFC 3987 (i.e. a scheme followed by an hierarchical part and optional query and fragment components).',
		argnames is ['IRI']
	]).

	:- public(valid_reference/1).
	:- mode(valid_reference(++text), zero_or_one).
	:- info(valid_reference/1, [
		comment is 'True iff the argument is a valid IRI reference as per RFC 3987 (i.e. either an IRI or a relative reference, including the empty reference).',
		argnames is ['Reference']
	]).

	:- public(parse/2).
	:- mode(parse(++text, -list(compound)), zero_or_one).
	:- info(parse/2, [
		comment is 'Parses an IRI into a list of its components: ``[scheme(Scheme), authority(Authority), path(Path), query(Query), fragment(Fragment)]``. The ``path/1`` component is always present (possibly empty). The ``authority/1``, ``query/1``, and ``fragment/1`` components are only present when defined in the IRI (e.g. ``query("")`` for an IRI ending in a question mark). Fails if the argument is not a valid IRI.',
		argnames is ['IRI', 'Components']
	]).

	:- public(parse/3).
	:- mode(parse(++text, -list(compound), -atom), zero_or_one).
	:- info(parse/3, [
		comment is 'Parses an IRI reference into a list of its components (as in ``parse/2``) and classifies it as one of ``iri``, ``network_path``, ``absolute_path``, ``relative_path``, ``query``, ``fragment``, or ``empty``. Fails if the argument is not a valid IRI reference.',
		argnames is ['Reference', 'Components', 'Kind']
	]).

	:- public(reference_kind/2).
	:- mode(reference_kind(++text, -atom), zero_or_one).
	:- info(reference_kind/2, [
		comment is 'Classifies a valid IRI reference as one of ``iri``, ``network_path``, ``absolute_path``, ``relative_path``, ``query``, ``fragment``, or ``empty``.',
		argnames is ['Reference', 'Kind']
	]).

	:- public(generate/2).
	:- mode(generate(++list(compound), -text), zero_or_one).
	:- info(generate/2, [
		comment is 'Generates an IRI reference from a list of components (using the same terms as ``parse/2``) following the RFC 3986 section 5.3 recomposition algorithm. No normalization is performed. Fails if the components do not generate a valid IRI reference that parses back into the same components.',
		argnames is ['Components', 'Reference']
	]).

	:- public(resolve/3).
	:- mode(resolve(++text, ++text, -text), zero_or_one).
	:- info(resolve/3, [
		comment is 'Resolves an IRI reference against a base IRI following the RFC 3986 section 5.2 algorithm (strict mode). Same as calling ``resolve/4`` with an empty list of options.',
		argnames is ['Base', 'Reference', 'Resolved']
	]).

	:- public(resolve/4).
	:- mode(resolve(++text, ++text, -text, ++list(compound)), zero_or_one).
	:- info(resolve/4, [
		comment is 'Resolves an IRI reference against a base IRI following the RFC 3986 section 5.2 algorithm. The only normalization performed is the removal of dot segments from the resolved path; percent-encoded octets and non-ASCII characters are preserved. Any fragment in the base IRI is ignored. Fails if the base is not a valid IRI or the reference is not a valid IRI reference. The ``strict(Boolean)`` option (default ``true``) selects the strict mode; in the non-strict mode (``strict(false)``), a reference with the same scheme as the base IRI is treated as a relative reference (RFC 3986 section 5.2.2).',
		argnames is ['Base', 'Reference', 'Resolved', 'Options'],
		exceptions is [
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element of ``Options`` is neither a variable nor a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(relativize/3).
	:- mode(relativize(++text, ++text, -text), zero_or_one).
	:- info(relativize/3, [
		comment is 'Computes a (possibly empty) relative reference that resolves to the target IRI when resolved against the base IRI. The base and target must have the same scheme and authority. Tries, in order, a fragment-only reference, a query-only reference, a relative path reference, an absolute path reference, and a network path reference. Fails when no reference resolves to the target (e.g. when the target path contains dot segments).',
		argnames is ['Base', 'Target', 'Relative']
	]).

	:- public(normalize/2).
	:- mode(normalize(++text, -text), zero_or_one).
	:- info(normalize/2, [
		comment is 'Applies the RFC 3986 syntax-based normalization to an IRI reference. Same as calling ``normalize/3`` with an empty list of options.',
		argnames is ['Reference', 'Normalized']
	]).

	:- public(normalize/3).
	:- mode(normalize(++text, -text, ++list(compound)), zero_or_one).
	:- info(normalize/3, [
		comment is 'Applies the RFC 3986 syntax-based normalization (case normalization of scheme and host using only ASCII letters, percent-encoding normalization, and dot segment removal) to an IRI reference. Percent-encoded octets are only decoded when they represent unreserved ASCII characters. Dot segments are removed from all references. In relative path references, leading ``..`` segments are preserved and the result is prefixed with ``./`` when needed to keep it a relative path reference. A path starting with ``//`` and without an authority is prefixed with ``/.``. No Unicode normalization or IDNA processing is performed. The ``scheme_based(Boolean)`` option (default ``false``) enables the RFC 3986 section 6.2.3 scheme-based normalization for the ``http``, ``https``, ``ws``, ``wss``, ``ftp``, and ``file`` schemes: empty and default ports are removed, an empty path with an authority is replaced by ``/``, and the ``localhost`` authority of ``file`` IRIs is removed. Fails if the argument is not a valid IRI reference.',
		argnames is ['Reference', 'Normalized', 'Options'],
		exceptions is [
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element of ``Options`` is neither a variable nor a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(equivalent/2).
	:- mode(equivalent(++text, ++text), zero_or_one).
	:- info(equivalent/2, [
		comment is 'True iff both arguments are valid IRI references that are identical after applying the ``normalize/2`` predicate.',
		argnames is ['Reference1', 'Reference2']
	]).

	:- public(equivalent/3).
	:- mode(equivalent(++text, ++text, ++list(compound)), zero_or_one).
	:- info(equivalent/3, [
		comment is 'True iff both arguments are valid IRI references that are identical after applying the ``normalize/3`` predicate using the given options.',
		argnames is ['Reference1', 'Reference2', 'Options'],
		exceptions is [
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element of ``Options`` is neither a variable nor a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(to_uri/2).
	:- mode(to_uri(++text, -text), zero_or_one).
	:- info(to_uri/2, [
		comment is 'Converts an IRI reference to a URI reference (RFC 3987 section 3.1) by percent-encoding, as UTF-8, all non-ASCII characters. Host names are percent-encoded instead of being converted using IDNA. The result is suitable for use with the ``url`` library. Fails if the argument is not a valid IRI reference.',
		argnames is ['IRI', 'URI']
	]).

	:- public(from_uri/2).
	:- mode(from_uri(++text, -text), zero_or_one).
	:- info(from_uri/2, [
		comment is 'Converts a URI reference to an IRI reference (RFC 3987 section 3.2) by decoding percent-encoded UTF-8 sequences that represent characters allowed in IRIs (``ucschar`` anywhere and ``iprivate`` only in the query component). All other percent-encoded octets are preserved. Fails if the argument is not a valid IRI reference.',
		argnames is ['URI', 'IRI']
	]).

	:- uses(list, [
		append/2, append/3, member/2, memberchk/2, reverse/2
	]).

	:- uses(sequence_grammars, [
		without//2, zero_or_more//1
	]).

	% public predicates

	valid(IRI) :-
		text_codes(IRI, Codes),
		parse_codes(Codes, Parts),
		Parts = parts(some(_), _, _, _, _).

	valid_reference(Reference) :-
		text_codes(Reference, Codes),
		parse_codes(Codes, _).

	parse(IRI, Components) :-
		text_codes(IRI, Codes),
		parse_codes(Codes, Parts),
		Parts = parts(some(_), _, _, _, _),
		parts_components(Parts, Components).

	parse(Reference, Components, Kind) :-
		text_codes(Reference, Codes),
		parse_codes(Codes, Parts),
		parts_components(Parts, Components),
		parts_kind(Parts, Kind).

	reference_kind(Reference, Kind) :-
		text_codes(Reference, Codes),
		parse_codes(Codes, Parts),
		parts_kind(Parts, Kind).

	generate(Components, Reference) :-
		components_parts(Components, Parts),
		parts_codes(Parts, Codes),
		parse_codes(Codes, ParsedParts),
		ParsedParts == Parts,
		codes_text(Codes, Reference).

	resolve(Base, Reference, Resolved) :-
		resolve(Base, Reference, Resolved, []).

	resolve(Base, Reference, Resolved, Options) :-
		^^check_options(Options),
		^^merge_options(Options, Merged),
		^^option(strict(Strict), Merged),
		text_codes(Base, BaseCodes),
		parse_codes(BaseCodes, BaseParts),
		BaseParts = parts(some(BaseScheme), _, _, _, _),
		text_codes(Reference, ReferenceCodes),
		parse_codes(ReferenceCodes, ReferenceParts0),
		non_strict_reference(Strict, BaseScheme, ReferenceParts0, ReferenceParts),
		resolve_parts(BaseParts, ReferenceParts, parts(Scheme, Authority, Path0, Query, Fragment)),
		guard_path(Authority, Path0, Path),
		parts_codes(parts(Scheme, Authority, Path, Query, Fragment), ResolvedCodes),
		codes_text(ResolvedCodes, Resolved).

	non_strict_reference(false, BaseScheme, parts(some(Scheme), Authority, Path, Query, Fragment), parts(none, Authority, Path, Query, Fragment)) :-
		downcase_codes(Scheme, Downcased),
		downcase_codes(BaseScheme, Downcased),
		!.
	non_strict_reference(_, _, Parts, Parts).

	relativize(Base, Target, Relative) :-
		text_codes(Base, BaseCodes),
		parse_codes(BaseCodes, BaseParts),
		BaseParts = parts(some(Scheme), Authority, BasePath, BaseQuery, _),
		text_codes(Target, TargetCodes),
		parse_codes(TargetCodes, TargetParts),
		TargetParts = parts(some(Scheme), Authority, TargetPath, TargetQuery, TargetFragment),
		relative_candidate(Authority, BasePath, BaseQuery, TargetPath, TargetQuery, TargetFragment, CandidateParts),
		parts_codes(CandidateParts, CandidateCodes),
		parse_codes(CandidateCodes, ParsedCandidateParts),
		resolve_parts(BaseParts, ParsedCandidateParts, TargetParts),
		!,
		codes_text(CandidateCodes, Relative).

	normalize(Reference, Normalized) :-
		normalize(Reference, Normalized, []).

	normalize(Reference, Normalized, Options) :-
		^^check_options(Options),
		^^merge_options(Options, Merged),
		^^option(scheme_based(SchemeBased), Merged),
		text_codes(Reference, Codes),
		parse_codes(Codes, parts(Scheme0, Authority0, Path0, Query0, Fragment0)),
		normalize_scheme(Scheme0, Scheme),
		normalize_authority(Authority0, Authority1),
		normalize_percent_encoding(Path0, Path1),
		normalize_path(Scheme, Authority1, Path1, Path2),
		(	SchemeBased == true ->
			scheme_based_normalization(Scheme, Authority1, Path2, Authority, Path)
		;	Authority = Authority1,
			Path = Path2
		),
		normalize_optional(Query0, Query),
		normalize_optional(Fragment0, Fragment),
		NormalizedParts = parts(Scheme, Authority, Path, Query, Fragment),
		parts_codes(NormalizedParts, NormalizedCodes),
		parse_codes(NormalizedCodes, ParsedParts),
		ParsedParts == NormalizedParts,
		codes_text(NormalizedCodes, Normalized).

	equivalent(Reference1, Reference2) :-
		equivalent(Reference1, Reference2, []).

	equivalent(Reference1, Reference2, Options) :-
		normalize(Reference1, Normalized1, Options),
		normalize(Reference2, Normalized2, Options),
		Normalized1 == Normalized2.

	to_uri(IRI, URI) :-
		text_codes(IRI, Codes),
		parse_codes(Codes, _),
		encode_non_ascii(Codes, URICodes),
		codes_text(URICodes, URI).

	from_uri(URI, IRI) :-
		text_codes(URI, Codes),
		parse_codes(Codes, parts(Scheme, Authority0, Path0, Query0, Fragment0)),
		decode_optional(Authority0, false, Authority),
		decode_non_ascii(Path0, false, Path),
		decode_optional(Query0, true, Query),
		decode_optional(Fragment0, false, Fragment),
		parts_codes(parts(Scheme, Authority, Path, Query, Fragment), IRICodes),
		codes_text(IRICodes, IRI).

	% parsing: IRI references are internally represented by parts/5 terms
	% whose arguments are the scheme, authority, path, query, and fragment
	% components as lists of codes; the scheme, authority, query, and fragment
	% components are either "none" (undefined) or "some(Codes)"

	parse_codes(Codes, parts(Scheme, Authority, Path, Query, Fragment)) :-
		phrase(reference(Scheme, Authority, Path, Query, Fragment), Codes),
		valid_parts(Scheme, Authority, Path, Query, Fragment).

	% splits a reference into its (not yet validated) components as per
	% RFC 3986 appendix B
	reference(Scheme, Authority, Path, Query, Fragment) -->
		scheme(Scheme),
		authority(Authority),
		without([0'?, 0'#], Path),
		query(Query),
		fragment(Fragment).

	% a scheme is only present when a colon precedes the first slash,
	% question mark, or number sign; the text before the colon must then
	% be a valid scheme as a colon cannot occur in the first segment of
	% a relative path reference
	scheme(some(Scheme)) -->
		without([0':, 0'/, 0'?, 0'#], Scheme), [0':],
		!.
	scheme(none) -->
		[].

	authority(some(Authority)) -->
		[0'/, 0'/],
		!,
		without([0'/, 0'?, 0'#], Authority).
	authority(none) -->
		[].

	query(some(Query)) -->
		[0'?],
		!,
		without([0'#], Query).
	query(none) -->
		[].

	fragment(some(Fragment)) -->
		[0'#],
		!,
		zero_or_more(Fragment).
	fragment(none) -->
		[].

	% splits a list of codes on a separator code; trailing empty parts are kept
	split_on(Codes, Separator, Parts) :-
		phrase(parts_separated_by(Separator, Parts), Codes).

	parts_separated_by(Separator, [Part| Parts]) -->
		without([Separator], Part),
		(	[Separator] ->
			parts_separated_by(Separator, Parts)
		;	{Parts = []}
		).

	valid_parts(Scheme, Authority, Path, Query, Fragment) :-
		(	Scheme = some(SchemeCodes) ->
			valid_scheme(SchemeCodes)
		;	true
		),
		(	Authority = some(AuthorityCodes) ->
			valid_authority(AuthorityCodes),
			(	Path == [] ->
				true
			;	Path = [0'/| _]
			)
		;	true
		),
		valid_text(Path, path),
		(	Query = some(QueryCodes) ->
			valid_text(QueryCodes, query)
		;	true
		),
		(	Fragment = some(FragmentCodes) ->
			valid_text(FragmentCodes, fragment)
		;	true
		).

	valid_scheme([Code| Codes]) :-
		ascii_alpha(Code),
		valid_scheme_rest(Codes).

	valid_scheme_rest([]).
	valid_scheme_rest([Code| Codes]) :-
		(	ascii_alpha(Code) -> true
		;	ascii_digit(Code) -> true
		;	Code == 0'+ -> true
		;	Code == 0'- -> true
		;	Code == 0'.
		),
		valid_scheme_rest(Codes).

	% the userinfo cannot contain the at sign, which allows splitting at its first occurrence
	valid_authority(Codes) :-
		(	append(UserInfo, [0'@| HostPort], Codes) ->
			valid_text(UserInfo, userinfo)
		;	HostPort = Codes
		),
		valid_host_port(HostPort).

	valid_host_port([0'[| Codes]) :-
		!,
		phrase(without([0']], Literal), Codes, [0']| Rest]),
		valid_ip_literal(Literal),
		valid_port_suffix(Rest).
	valid_host_port(Codes) :-
		phrase(without([0':], Host), Codes, Rest),
		valid_text(Host, reg_name),
		valid_port_suffix(Rest).

	valid_port_suffix([]).
	valid_port_suffix([0':| Digits]) :-
		all_ascii_digits(Digits).

	all_ascii_digits([]).
	all_ascii_digits([Code| Codes]) :-
		ascii_digit(Code),
		all_ascii_digits(Codes).

	valid_ip_literal([Code| Codes]) :-
		(	( Code == 0'v; Code == 0'V ) ->
			valid_ipvfuture(Codes)
		;	valid_ipv6([Code| Codes])
		).

	% "v" 1*HEXDIG "." 1*( unreserved / sub-delims / ":" )
	valid_ipvfuture(Codes) :-
		phrase(without([0'.], HexDigits), Codes, [0'.| Rest]),
		HexDigits = [_| _],
		all_hex_digits(HexDigits),
		Rest = [_| _],
		valid_ipvfuture_rest(Rest).

	valid_ipvfuture_rest([]).
	valid_ipvfuture_rest([Code| Codes]) :-
		(	unreserved_ascii(Code) -> true
		;	sub_delim(Code) -> true
		;	Code == 0':
		),
		valid_ipvfuture_rest(Codes).

	valid_ipv6(Codes) :-
		(	append(Before, [0':, 0':| After], Codes) ->
			ipv6_groups_list(Before, BeforeGroups),
			ipv6_groups_list(After, AfterGroups),
			ipv6_groups_count(BeforeGroups, false, 0, BeforeCount),
			ipv6_groups_count(AfterGroups, true, 0, AfterCount),
			Count is BeforeCount + AfterCount,
			Count =< 7
		;	ipv6_groups_list(Codes, Groups),
			Groups = [_| _],
			ipv6_groups_count(Groups, true, 0, 8)
		).

	ipv6_groups_list([], []) :-
		!.
	ipv6_groups_list(Codes, Groups) :-
		split_on(Codes, 0':, Groups).

	% only the last group of an address can be an IPv4 address, which counts as two groups
	ipv6_groups_count([], _, Count, Count).
	ipv6_groups_count([Group], true, Count0, Count) :-
		ipv4_address(Group),
		!,
		Count is Count0 + 2.
	ipv6_groups_count([Group| Groups], IPv4, Count0, Count) :-
		h16(Group),
		Count1 is Count0 + 1,
		ipv6_groups_count(Groups, IPv4, Count1, Count).

	h16(Codes) :-
		Codes = [_| _],
		Codes \= [_, _, _, _, _| _],
		all_hex_digits(Codes).

	ipv4_address(Codes) :-
		split_on(Codes, 0'., [Octet1, Octet2, Octet3, Octet4]),
		dec_octet(Octet1),
		dec_octet(Octet2),
		dec_octet(Octet3),
		dec_octet(Octet4).

	dec_octet([Digit]) :-
		!,
		ascii_digit(Digit).
	dec_octet([Digit1, Digit2]) :-
		!,
		Digit1 \== 0'0,
		ascii_digit(Digit1),
		ascii_digit(Digit2).
	dec_octet([Digit1, Digit2, Digit3]) :-
		Digit1 \== 0'0,
		all_ascii_digits([Digit1, Digit2, Digit3]),
		Value is (Digit1 - 0'0) * 100 + (Digit2 - 0'0) * 10 + (Digit3 - 0'0),
		Value =< 255.

	all_hex_digits([]).
	all_hex_digits([Code| Codes]) :-
		hex_digit(Code),
		all_hex_digits(Codes).

	% validates a component text, including its percent-encoded octets
	valid_text([], _).
	valid_text([Code| Codes], Class) :-
		(	Code == 0'% ->
			Codes = [High, Low| Codes1],
			hex_digit(High),
			hex_digit(Low),
			valid_text(Codes1, Class)
		;	allowed_code(Class, Code),
			valid_text(Codes, Class)
		).

	allowed_code(path, Code) :-
		(	Code == 0'/ -> true
		;	ipchar(Code)
		).
	allowed_code(query, Code) :-
		(	Code == 0'/ -> true
		;	Code == 0'? -> true
		;	ipchar(Code) -> true
		;	iprivate(Code)
		).
	allowed_code(fragment, Code) :-
		(	Code == 0'/ -> true
		;	Code == 0'? -> true
		;	ipchar(Code)
		).
	allowed_code(userinfo, Code) :-
		(	Code == 0': -> true
		;	iunreserved(Code) -> true
		;	sub_delim(Code)
		).
	allowed_code(reg_name, Code) :-
		(	iunreserved(Code) -> true
		;	sub_delim(Code)
		).

	ipchar(Code) :-
		(	iunreserved(Code) -> true
		;	sub_delim(Code) -> true
		;	Code == 0': -> true
		;	Code == 0'@
		).

	iunreserved(Code) :-
		(	unreserved_ascii(Code) -> true
		;	ucschar(Code)
		).

	unreserved_ascii(Code) :-
		(	ascii_alpha(Code) -> true
		;	ascii_digit(Code) -> true
		;	Code == 0'- -> true
		;	Code == 0'. -> true
		;	Code == 0'_ -> true
		;	Code == 0'~
		).

	% ! $ & ' ( ) * + , ; =
	sub_delim(Code) :-
		memberchk(Code, [33, 36, 38, 39, 40, 41, 42, 43, 44, 59, 61]).

	% RFC 3987 excludes the code points ending in FFFE and FFFF from each plane
	% and the plane 14 code points before E1000
	ucschar(Code) :-
		Code >= 0xA0,
		(	Code =< 0xD7FF -> true
		;	Code >= 0xF900, Code =< 0xFDCF -> true
		;	Code >= 0xFDF0, Code =< 0xFFEF -> true
		;	Code >= 0x10000, Code =< 0xEFFFD, Code /\ 0xFFFF =< 0xFFFD, \+ ( Code >= 0xE0000, Code =< 0xE0FFF )
		).

	iprivate(Code) :-
		(	Code >= 0xE000, Code =< 0xF8FF -> true
		;	Code >= 0xF0000, Code =< 0xFFFFD -> true
		;	Code >= 0x100000, Code =< 0x10FFFD
		).

	ascii_alpha(Code) :-
		(	Code >= 0'a, Code =< 0'z -> true
		;	Code >= 0'A, Code =< 0'Z
		).

	ascii_digit(Code) :-
		Code >= 0'0,
		Code =< 0'9.

	hex_digit(Code) :-
		(	ascii_digit(Code) -> true
		;	Code >= 0'a, Code =< 0'f -> true
		;	Code >= 0'A, Code =< 0'F
		).

	hex_value(Code, Value) :-
		(	ascii_digit(Code) ->
			Value is Code - 0'0
		;	Code >= 0'a ->
			Value is Code - 0'a + 10
		;	Value is Code - 0'A + 10
		).

	hex_code(Value, Code) :-
		(	Value < 10 ->
			Code is 0'0 + Value
		;	Code is 0'A + Value - 10
		).

	% components

	parts_components(parts(Scheme, Authority, Path, Query, Fragment), Components) :-
		optional_component(Scheme, scheme, Components, Components1),
		optional_component(Authority, authority, Components1, [path(PathText)| Components2]),
		codes_text(Path, PathText),
		optional_component(Query, query, Components2, Components3),
		optional_component(Fragment, fragment, Components3, []).

	optional_component(none, _, Components, Components).
	optional_component(some(Codes), Name, [Component| Components], Components) :-
		codes_text(Codes, Text),
		Component =.. [Name, Text].

	components_parts(Components, parts(Scheme, Authority, Path, Query, Fragment)) :-
		component_codes(scheme, Components, Scheme),
		component_codes(authority, Components, Authority),
		component_codes(query, Components, Query),
		component_codes(fragment, Components, Fragment),
		component_codes(path, Components, PathOptional),
		(	PathOptional = some(Path) ->
			true
		;	Path = []
		).

	component_codes(Name, Components, Optional) :-
		(	member_component(Components, Name, Text) ->
			text_codes(Text, Codes),
			Optional = some(Codes)
		;	Optional = none
		).

	member_component([Component| Components], Name, Text) :-
		(	functor(Component, Name, 1) ->
			arg(1, Component, Text)
		;	member_component(Components, Name, Text)
		).

	parts_kind(parts(Scheme, Authority, Path, Query, Fragment), Kind) :-
		(	Scheme \== none -> Kind = iri
		;	Authority \== none -> Kind = network_path
		;	Path = [0'/| _] -> Kind = absolute_path
		;	Path \== [] -> Kind = relative_path
		;	Query \== none -> Kind = query
		;	Fragment \== none -> Kind = fragment
		;	Kind = empty
		).

	% RFC 3986 section 5.3 component recomposition
	parts_codes(parts(Scheme, Authority, Path, Query, Fragment), Codes) :-
		optional_codes(Scheme, [], [0':], SchemeCodes),
		optional_codes(Authority, [0'/, 0'/], [], AuthorityCodes),
		optional_codes(Query, [0'?], [], QueryCodes),
		optional_codes(Fragment, [0'#], [], FragmentCodes),
		append(SchemeCodes, AuthorityCodes, Codes1),
		append(Codes1, Path, Codes2),
		append(Codes2, QueryCodes, Codes3),
		append(Codes3, FragmentCodes, Codes).

	optional_codes(none, _, _, []).
	optional_codes(some(Codes0), Prefix, Suffix, Codes) :-
		append(Prefix, Codes0, Codes1),
		append(Codes1, Suffix, Codes).

	% reference resolution (RFC 3986 section 5.2.2)

	resolve_parts(parts(BaseScheme, BaseAuthority, BasePath, BaseQuery, _), parts(Scheme, Authority, Path, Query, Fragment), parts(TargetScheme, TargetAuthority, TargetPath, TargetQuery, Fragment)) :-
		(	Scheme \== none ->
			TargetScheme = Scheme,
			TargetAuthority = Authority,
			remove_dot_segments(Path, TargetPath),
			TargetQuery = Query
		;	Authority \== none ->
			TargetScheme = BaseScheme,
			TargetAuthority = Authority,
			remove_dot_segments(Path, TargetPath),
			TargetQuery = Query
		;	Path == [] ->
			TargetScheme = BaseScheme,
			TargetAuthority = BaseAuthority,
			TargetPath = BasePath,
			(	Query \== none ->
				TargetQuery = Query
			;	TargetQuery = BaseQuery
			)
		;	TargetScheme = BaseScheme,
			TargetAuthority = BaseAuthority,
			TargetQuery = Query,
			(	Path = [0'/| _] ->
				remove_dot_segments(Path, TargetPath)
			;	merge_paths(BaseAuthority, BasePath, Path, MergedPath),
				remove_dot_segments(MergedPath, TargetPath)
			)
		).

	merge_paths(BaseAuthority, BasePath, Path, MergedPath) :-
		(	BaseAuthority \== none, BasePath == [] ->
			MergedPath = [0'/| Path]
		;	reverse(BasePath, ReversedBasePath),
			drop_until_slash(ReversedBasePath, ReversedPrefix) ->
			reverse(ReversedPrefix, Prefix),
			append(Prefix, Path, MergedPath)
		;	MergedPath = Path
		).

	drop_until_slash([0'/| Codes], [0'/| Codes]) :-
		!.
	drop_until_slash([_| Codes], Prefix) :-
		drop_until_slash(Codes, Prefix).

	% RFC 3986 section 5.2.4; the output buffer is represented as a reversed
	% list of segments, each one including its preceding slash (if any)
	remove_dot_segments(Path, Output) :-
		remove_dot_segments(Path, [], ReversedSegments),
		reverse(ReversedSegments, Segments),
		append(Segments, Output).

	remove_dot_segments([], Segments, Segments) :-
		!.
	remove_dot_segments(Input, Segments0, Segments) :-
		(	Input = [0'., 0'., 0'/| Rest] ->
			remove_dot_segments(Rest, Segments0, Segments)
		;	Input = [0'., 0'/| Rest] ->
			remove_dot_segments(Rest, Segments0, Segments)
		;	Input = [0'/, 0'., 0'/| Rest] ->
			remove_dot_segments([0'/| Rest], Segments0, Segments)
		;	Input == [0'/, 0'.] ->
			remove_dot_segments([0'/], Segments0, Segments)
		;	Input = [0'/, 0'., 0'., 0'/| Rest] ->
			remove_last_segment(Segments0, Segments1),
			remove_dot_segments([0'/| Rest], Segments1, Segments)
		;	Input == [0'/, 0'., 0'.] ->
			remove_last_segment(Segments0, Segments1),
			remove_dot_segments([0'/], Segments1, Segments)
		;	( Input == [0'.]; Input == [0'., 0'.] ) ->
			Segments = Segments0
		;	Input = [First| Codes],
			phrase(without([0'/], Segment0), Codes, Rest),
			remove_dot_segments(Rest, [[First| Segment0]| Segments0], Segments)
		).

	remove_last_segment([], []).
	remove_last_segment([_| Segments], Segments).

	% relativization

	% fragment only or empty reference
	relative_candidate(_, BasePath, BaseQuery, BasePath, BaseQuery, Fragment, parts(none, none, [], none, Fragment)).
	% query only reference
	relative_candidate(_, BasePath, _, BasePath, Query, Fragment, parts(none, none, [], Query, Fragment)) :-
		Query \== none.
	% relative path reference
	relative_candidate(_, BasePath, _, Path, Query, Fragment, parts(none, none, RelativePath, Query, Fragment)) :-
		relative_path(BasePath, Path, RelativePath).
	% absolute path reference
	relative_candidate(_, _, _, Path, Query, Fragment, parts(none, none, Path, Query, Fragment)).
	% network path reference
	relative_candidate(Authority, _, _, Path, Query, Fragment, parts(none, Authority, Path, Query, Fragment)) :-
		Authority \== none.

	relative_path([0'/| BasePath], [0'/| Path], RelativePath) :-
		split_on(BasePath, 0'/, BaseSegments),
		split_on(Path, 0'/, Segments),
		reverse(BaseSegments, [_| ReversedBaseDirectories]),
		reverse(ReversedBaseDirectories, BaseDirectories),
		reverse(Segments, [Last| ReversedDirectories]),
		reverse(ReversedDirectories, Directories),
		common_prefix(BaseDirectories, Directories, BaseRest, Rest),
		parent_segments(BaseRest, ParentCodes),
		directory_segments(Rest, DirectoryCodes),
		append(ParentCodes, DirectoryCodes, Codes1),
		append(Codes1, Last, Codes2),
		(	Codes2 == [] ->
			RelativePath = [0'., 0'/]
		;	phrase(without([0'/], FirstSegment), Codes2, _),
			memberchk(0':, FirstSegment) ->
			RelativePath = [0'., 0'/| Codes2]
		;	RelativePath = Codes2
		).

	common_prefix([Segment| Segments1], [Segment| Segments2], Rest1, Rest2) :-
		!,
		common_prefix(Segments1, Segments2, Rest1, Rest2).
	common_prefix(Rest1, Rest2, Rest1, Rest2).

	parent_segments([], []).
	parent_segments([_| Segments], [0'., 0'., 0'/| Codes]) :-
		parent_segments(Segments, Codes).

	directory_segments([], []).
	directory_segments([Segment| Segments], Codes) :-
		append(Segment, [0'/| Codes0], Codes),
		directory_segments(Segments, Codes0).

	% normalization

	% options (see the options library)

	default_option(strict(true)).
	default_option(scheme_based(false)).

	valid_option(strict(Boolean)) :-
		boolean(Boolean).
	valid_option(scheme_based(Boolean)) :-
		boolean(Boolean).

	boolean(true).
	boolean(false).

	% a path starting with two slashes and without an authority would be parsed as an authority
	guard_path(Authority, Path0, Path) :-
		(	Authority == none,
			Path0 = [0'/, 0'/| _] ->
			Path = [0'/, 0'.| Path0]
		;	Path = Path0
		).

	normalize_path(Scheme, Authority, Path0, Path) :-
		(	( Scheme \== none; Authority \== none; Path0 = [0'/| _] ) ->
			remove_dot_segments(Path0, Path1)
		;	remove_relative_dot_segments(Path0, Path1)
		),
		guard_path(Authority, Path1, Path).

	% relative path references: leading parent directory segments are preserved
	remove_relative_dot_segments(Path0, Path) :-
		split_on(Path0, 0'/, Segments0),
		(	dot_segment_present(Segments0) ->
			relative_segments(Segments0, [], ReversedSegments),
			reverse(ReversedSegments, Segments),
			join_segments(Segments, Path1),
			relative_path_guard(Path1, Path)
		;	Path = Path0
		).

	dot_segment_present([Segment| Segments]) :-
		(	Segment == [0'.] ->
			true
		;	Segment == [0'., 0'.] ->
			true
		;	dot_segment_present(Segments)
		).

	relative_segments([], Segments, Segments).
	relative_segments([Segment| Segments], Segments0, Segments1) :-
		(	Segment == [0'.] ->
			(	Segments == [] ->
				Segments1 = [[]| Segments0]
			;	relative_segments(Segments, Segments0, Segments1)
			)
		;	Segment == [0'., 0'.] ->
			(	Segments0 = [Previous| Segments2],
				Previous \== [0'., 0'.] ->
				(	Segments == [] ->
					Segments1 = [[]| Segments2]
				;	relative_segments(Segments, Segments2, Segments1)
				)
			;	relative_segments(Segments, [Segment| Segments0], Segments1)
			)
		;	relative_segments(Segments, [Segment| Segments0], Segments1)
		).

	join_segments([], []).
	join_segments([Segment| Segments], Path) :-
		(	Segments == [] ->
			Path = Segment
		;	append(Segment, [0'/| Path0], Path),
			join_segments(Segments, Path0)
		).

	% the result must still be parsed as a relative path reference
	relative_path_guard(Path0, Path) :-
		(	Path0 == [] ->
			Path = [0'., 0'/]
		;	Path0 = [0'/| _] ->
			Path = [0'., 0'/| Path0]
		;	phrase(without([0'/], FirstSegment), Path0, _),
			memberchk(0':, FirstSegment) ->
			Path = [0'., 0'/| Path0]
		;	Path = Path0
		).

	% RFC 3986 section 6.2.3 for a few well-known schemes
	scheme_based_normalization(Scheme, Authority0, Path0, Authority, Path) :-
		(	Scheme = some(SchemeCodes),
			atom_codes(SchemeAtom, SchemeCodes),
			hierarchical_scheme(SchemeAtom) ->
			scheme_authority(Authority0, SchemeAtom, Authority),
			(	Authority \== none,
				Path0 == [] ->
				Path = [0'/]
			;	Path = Path0
			)
		;	Authority = Authority0,
			Path = Path0
		).

	hierarchical_scheme(http).
	hierarchical_scheme(https).
	hierarchical_scheme(ws).
	hierarchical_scheme(wss).
	hierarchical_scheme(ftp).
	hierarchical_scheme(file).

	default_port(http, '80').
	default_port(https, '443').
	default_port(ws, '80').
	default_port(wss, '443').
	default_port(ftp, '21').

	scheme_authority(none, _, none).
	scheme_authority(some(Codes0), Scheme, some(Codes)) :-
		(	append(UserInfo, [0'@| HostPort], Codes0) ->
			append(UserInfo, [0'@], Prefix)
		;	Prefix = [],
			HostPort = Codes0
		),
		split_port(HostPort, Host, Port),
		(	Port = some(PortCodes),
			PortCodes \== [],
			\+ ( default_port(Scheme, DefaultPort), atom_codes(DefaultPort, PortCodes) ) ->
			NormalizedPort = [0':| PortCodes]
		;	NormalizedPort = []
		),
		(	Scheme == file,
			Prefix == [],
			atom_codes(localhost, Host) ->
			Codes = []
		;	append(Prefix, Host, Codes1),
			append(Codes1, NormalizedPort, Codes)
		).

	split_port(HostPort, Host, Port) :-
		(	HostPort = [0'[| _],
			append(Prefix, [0']| Rest], HostPort) ->
			append(Prefix, [0']], Host),
			(	Rest = [0':| PortCodes] ->
				Port = some(PortCodes)
			;	Port = none
			)
		;	append(Host0, [0':| PortCodes], HostPort),
			\+ member(0':, PortCodes) ->
			Host = Host0,
			Port = some(PortCodes)
		;	Host = HostPort,
			Port = none
		).

	normalize_scheme(none, none).
	normalize_scheme(some(Codes0), some(Codes)) :-
		downcase_codes(Codes0, Codes).

	normalize_authority(none, none).
	normalize_authority(some(Codes0), some(Codes)) :-
		normalize_percent_encoding(Codes0, Codes1),
		(	append(UserInfo, [0'@| HostPort], Codes1) ->
			downcase_host_port(HostPort, DowncasedHostPort),
			append(UserInfo, [0'@| DowncasedHostPort], Codes)
		;	downcase_host_port(Codes1, Codes)
		).

	downcase_host_port([0'[| Codes], [0'[| Codes]) :-
		!.
	downcase_host_port(Codes, DowncasedCodes) :-
		phrase(without([0':], Host), Codes, Rest),
		downcase_codes(Host, DowncasedHost),
		append(DowncasedHost, Rest, DowncasedCodes).

	normalize_optional(none, none).
	normalize_optional(some(Codes0), some(Codes)) :-
		normalize_percent_encoding(Codes0, Codes).

	normalize_percent_encoding([], []).
	normalize_percent_encoding([Code| Codes], Normalized) :-
		(	Code == 0'%, Codes = [High, Low| Rest] ->
			hex_value(High, HighValue),
			hex_value(Low, LowValue),
			Octet is HighValue * 16 + LowValue,
			(	unreserved_ascii(Octet) ->
				Normalized = [Octet| Normalized1]
			;	hex_code(HighValue, UpperHigh),
				hex_code(LowValue, UpperLow),
				Normalized = [0'%, UpperHigh, UpperLow| Normalized1]
			),
			normalize_percent_encoding(Rest, Normalized1)
		;	Normalized = [Code| Normalized1],
			normalize_percent_encoding(Codes, Normalized1)
		).

	downcase_codes([], []).
	downcase_codes([Code| Codes], [Downcased| DowncasedCodes]) :-
		(	Code >= 0'A, Code =< 0'Z ->
			Downcased is Code + 32
		;	Downcased = Code
		),
		downcase_codes(Codes, DowncasedCodes).

	% IRI to URI and URI to IRI conversions

	encode_non_ascii([], []).
	encode_non_ascii([Code| Codes], Encoded) :-
		(	Code < 0x80 ->
			Encoded = [Code| Encoded1]
		;	utf8_octets(Code, Octets),
			encode_octets(Octets, Encoded, Encoded1)
		),
		encode_non_ascii(Codes, Encoded1).

	encode_octets([], Encoded, Encoded).
	encode_octets([Octet| Octets], [0'%, High, Low| Encoded0], Encoded) :-
		HighValue is Octet >> 4,
		LowValue is Octet /\ 0xF,
		hex_code(HighValue, High),
		hex_code(LowValue, Low),
		encode_octets(Octets, Encoded0, Encoded).

	utf8_octets(Code, Octets) :-
		(	Code < 0x800 ->
			Octets = [Octet1, Octet2],
			Octet1 is 0xC0 \/ (Code >> 6),
			Octet2 is 0x80 \/ (Code /\ 0x3F)
		;	Code < 0x10000 ->
			Octets = [Octet1, Octet2, Octet3],
			Octet1 is 0xE0 \/ (Code >> 12),
			Octet2 is 0x80 \/ ((Code >> 6) /\ 0x3F),
			Octet3 is 0x80 \/ (Code /\ 0x3F)
		;	Octets = [Octet1, Octet2, Octet3, Octet4],
			Octet1 is 0xF0 \/ (Code >> 18),
			Octet2 is 0x80 \/ ((Code >> 12) /\ 0x3F),
			Octet3 is 0x80 \/ ((Code >> 6) /\ 0x3F),
			Octet4 is 0x80 \/ (Code /\ 0x3F)
		).

	decode_optional(none, _, none).
	decode_optional(some(Codes0), Private, some(Codes)) :-
		decode_non_ascii(Codes0, Private, Codes).

	% percent-encoded UTF-8 sequences are only decoded when the decoded
	% character is allowed in an IRI component
	decode_non_ascii([], _, []).
	decode_non_ascii([Code| Codes], Private, Decoded) :-
		(	Code == 0'%,
			encoded_octet(Codes, Lead, Rest0),
			utf8_length(Lead, Length),
			Remaining is Length - 1,
			continuation_octets(Remaining, Rest0, Continuation, Rest),
			utf8_code_point(Length, Lead, Continuation, CodePoint),
			(	ucschar(CodePoint) -> true
			;	Private == true, iprivate(CodePoint)
			) ->
			Decoded = [CodePoint| Decoded1],
			decode_non_ascii(Rest, Private, Decoded1)
		;	Decoded = [Code| Decoded1],
			decode_non_ascii(Codes, Private, Decoded1)
		).

	encoded_octet([High, Low| Rest], Octet, Rest) :-
		hex_digit(High),
		hex_digit(Low),
		hex_value(High, HighValue),
		hex_value(Low, LowValue),
		Octet is HighValue * 16 + LowValue.

	utf8_length(Octet, Length) :-
		(	Octet >= 0xC2, Octet =< 0xDF -> Length = 2
		;	Octet >= 0xE0, Octet =< 0xEF -> Length = 3
		;	Octet >= 0xF0, Octet =< 0xF4, Length = 4
		).

	continuation_octets(0, Codes, [], Codes) :-
		!.
	continuation_octets(N, [0'%| Codes], [Octet| Octets], Rest) :-
		encoded_octet(Codes, Octet, Codes1),
		Octet >= 0x80,
		Octet =< 0xBF,
		M is N - 1,
		continuation_octets(M, Codes1, Octets, Rest).

	utf8_code_point(Length, Lead, Continuation, CodePoint) :-
		Mask is 0xFF >> (Length + 1),
		CodePoint0 is Lead /\ Mask,
		utf8_continuation(Continuation, CodePoint0, CodePoint),
		(	Length =:= 2 -> true
		;	Length =:= 3 -> CodePoint >= 0x800
		;	CodePoint >= 0x10000
		).

	utf8_continuation([], CodePoint, CodePoint).
	utf8_continuation([Octet| Octets], CodePoint0, CodePoint) :-
		CodePoint1 is (CodePoint0 << 6) \/ (Octet /\ 0x3F),
		utf8_continuation(Octets, CodePoint1, CodePoint).

	% text representation conversion

	text_codes(Text, Codes) :-
		text_codes(_Representation_, Text, Codes).

	text_codes(atom, Atom, Codes) :-
		atom_codes(Atom, Codes).
	text_codes(chars, Chars, Codes) :-
		chars_to_codes(Chars, Codes).
	text_codes(codes, Codes, Codes).

	codes_text(Codes, Text) :-
		codes_text(_Representation_, Codes, Text).

	codes_text(atom, Codes, Atom) :-
		atom_codes(Atom, Codes).
	codes_text(chars, Codes, Chars) :-
		codes_to_chars(Codes, Chars).
	codes_text(codes, Codes, Codes).

	chars_to_codes([], []).
	chars_to_codes([Char| Chars], [Code| Codes]) :-
		char_code(Char, Code),
		chars_to_codes(Chars, Codes).

	codes_to_chars([], []).
	codes_to_chars([Code| Codes], [Char| Chars]) :-
		char_code(Char, Code),
		codes_to_chars(Codes, Chars).

:- end_object.
