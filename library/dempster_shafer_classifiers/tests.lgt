%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(tests,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Unit tests for the "dempster_shafer_classifiers" library.'
	]).

	:- uses(lgtunit, [
		op(700, xfx, =~=), (=~=)/2, assertion/1
	]).

	:- uses(list, [
		memberchk/2
	]).

	cover(evidential_knn_classifier).

	test(dempster_shafer_classifiers_evidential_knn_classifier_protocol, deterministic) :-
		conforms_to_protocol(evidential_knn_classifier, evidential_classifier_protocol),
		conforms_to_protocol(evidential_knn_classifier, probabilistic_classifier_protocol).

	test(dempster_shafer_classifiers_evidential_knn_classifier_near_alpha, deterministic) :-
		evidential_knn_classifier::learn(classifier_test_dataset, Classifier, [k(2)]),
		evidential_knn_classifier::predict_mass_function(Classifier, [x-0.0, y-0.0], MassFunction),
		evidential_knn_classifier::predict(Classifier, [x-0.0, y-0.0], Class),
		evidential_knn_classifier::predict_probabilities(Classifier, [x-0.0, y-0.0], Probabilities),
		dempster_shafer::mass(MassFunction, [alpha], AlphaMass),
		assertion(AlphaMass > 0.0),
		assertion(Class == alpha),
		memberchk(alpha-AlphaProbability, Probabilities),
		assertion(AlphaProbability > 0.6).

	test(dempster_shafer_classifiers_evidential_knn_classifier_options, deterministic) :-
		evidential_knn_classifier::learn(classifier_test_dataset, Classifier, [k(1), distance_metric(manhattan)]),
		evidential_knn_classifier::predict_mass_function(
			Classifier,
			[x-10.0, y-10.0],
			MassFunction,
			[weight_scheme(distance)]
		),
		assertion(dempster_shafer::valid_mass_function(MassFunction)).

	test(dempster_shafer_classifiers_evidential_knn_classifier_unbound_distance_metric, error(domain_error(option, distance_metric(_)))) :-
		evidential_knn_classifier::learn(classifier_test_dataset, _Classifier, [distance_metric(_)]).

	test(dempster_shafer_classifiers_evidential_knn_classifier_unbound_weight_scheme, error(domain_error(option, weight_scheme(_)))) :-
		evidential_knn_classifier::learn(classifier_test_dataset, _Classifier, [weight_scheme(_)]).

	test(dempster_shafer_classifiers_evidential_knn_classifier_export, deterministic(memberchk(k(3), Options))) :-
		evidential_knn_classifier::learn(
			classifier_test_dataset, Classifier
		),
		evidential_knn_classifier::export_to_clauses(
			classifier_test_dataset, Classifier, model, Clauses
		),
		Clauses = [_Clause],
		evidential_knn_classifier::valid_classifier(Classifier),
		evidential_knn_classifier::classifier_options(Classifier, Options).

:- end_object.
