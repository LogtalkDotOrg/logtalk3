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


:- object(xsd_vocabulary,
	imports(rdf_vocabulary_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'XML Schema datatypes vocabulary (``xsd:`` namespace) with the XSD 1.1 built-in datatypes. Use the ``xsd_datatypes`` library for lexical validation and mapping of the datatypes.'
	]).

	prefix(xsd).

	namespace('http://www.w3.org/2001/XMLSchema#').

	local_name('ENTITIES').
	local_name('ENTITY').
	local_name('ID').
	local_name('IDREF').
	local_name('IDREFS').
	local_name('NCName').
	local_name('NMTOKEN').
	local_name('NMTOKENS').
	local_name('NOTATION').
	local_name('Name').
	local_name('QName').
	local_name(anyAtomicType).
	local_name(anySimpleType).
	local_name(anyType).
	local_name(anyURI).
	local_name(base64Binary).
	local_name(boolean).
	local_name(byte).
	local_name(date).
	local_name(dateTime).
	local_name(dateTimeStamp).
	local_name(dayTimeDuration).
	local_name(decimal).
	local_name(double).
	local_name(duration).
	local_name(float).
	local_name(gDay).
	local_name(gMonth).
	local_name(gMonthDay).
	local_name(gYear).
	local_name(gYearMonth).
	local_name(hexBinary).
	local_name(int).
	local_name(integer).
	local_name(language).
	local_name(long).
	local_name(negativeInteger).
	local_name(nonNegativeInteger).
	local_name(nonPositiveInteger).
	local_name(normalizedString).
	local_name(positiveInteger).
	local_name(precisionDecimal).
	local_name(short).
	local_name(string).
	local_name(time).
	local_name(token).
	local_name(unsignedByte).
	local_name(unsignedInt).
	local_name(unsignedLong).
	local_name(unsignedShort).
	local_name(yearMonthDuration).

:- end_object.
