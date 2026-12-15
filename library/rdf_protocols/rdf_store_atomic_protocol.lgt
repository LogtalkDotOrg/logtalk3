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


:- protocol(rdf_store_atomic_protocol).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-15,
		comment is 'Synchronized RDF store changes, snapshots, and transactions.'
	]).

	:- public(apply_changes/2).
	:- mode(apply_changes(+list(compound), +list(compound)), one_or_error).
	:- info(apply_changes/2, [
		comment is 'Deletes the first list of statements and then inserts the second list as one synchronized change. Restores the preceding store state on an update exception. If restoration fails, throws an error containing both exceptions.',
		argnames is ['Deletes', 'Inserts'],
		exceptions is [
			'The update and restoration both fail' - rdf_store_rollback_error('UpdateError', 'RollbackError')
		]
	]).

	:- public(snapshot/2).
	:- mode(snapshot(-list(compound), -list(compound)), one).
	:- info(snapshot/2, [
		comment is 'Returns a consistent snapshot of all quads and named graph names, including empty named graphs.',
		argnames is ['Quads', 'Graphs']
	]).

	:- public(transaction/1).
	:- meta_predicate(transaction(1)).
	:- mode(transaction(+callable), zero_or_one_or_error).
	:- info(transaction/1, [
		comment is 'Calls the closure with a temporary working store and commits its state if it succeeds. The working store is only available during the closure. Failure or an exception leaves the original store unchanged unless restoration itself fails. The closure must not call the original store.',
		argnames is ['Closure'],
		exceptions is [
			'The commit and restoration both fail' - rdf_store_rollback_error('CommitError', 'RollbackError')
		]
	]).

:- end_protocol.
