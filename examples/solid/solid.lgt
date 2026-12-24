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


:- protocol(time_record).

	% actual hours worked in a week
	:- public(hours/1).

:- end_protocol.


:- protocol(payable).

	% one gross amount for the week, including any premium
	:- public(gross_pay/1).

:- end_protocol.


:- object(time_card(_DailyHours_),
	implements(time_record)).

	hours(Hours) :-
		numberlist::sum(_DailyHours_, Hours).

:- end_object.


:- object(hourly(_Rate_, _Record_),
	implements((time_record, payable))).

	hours(Hours) :-
		_Record_::hours(Hours).

	gross_pay(Amount) :-
		hours(Hours),
		::premium(Hours, Premium),
		Amount is Hours * _Rate_ + Premium.

	:- protected(premium/2).

	premium(_, 0).

:- end_object.


:- object(double_time(_Rate_, Record),
	extends(hourly(_Rate_, Record))).

	% base pay already covers every hour once
	premium(Hours, Premium) :-
		Premium is max(0, Hours - 40) * _Rate_.

:- end_object.


:- object(fixed_fee(_Fee_),
	implements(payable)).

	gross_pay(_Fee_).

:- end_object.


:- object(payroll).

	:- public(total/2).

	total([], 0).
	total([Contract| Contracts], Total) :-
		Contract::gross_pay(Amount),
		total(Contracts, Rest),
		Total is Amount + Rest.

:- end_object.


:- object(time_clock(_Shifts_),
	implements(time_record)).

	hours(Hours) :-
		hours(_Shifts_, Hours).

	hours([], 0).
	hours([shift(Start, End)| Shifts], Hours) :-
		hours(Shifts, Rest),
		Hours is End - Start + Rest.

:- end_object.
