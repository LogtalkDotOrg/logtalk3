%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(evidential_knn_classifier,
	implements(evidential_classifier_protocol),
	imports(probabilistic_classifier_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Evidential adapter for the existing knn_classifier, converting its probability output into a Bayesian mass function.'
	]).

	learn(Dataset, Classifier) :-
		learn(Dataset, Classifier, []).

	learn(Dataset, Classifier, UserOptions) :-
		^^check_options(UserOptions),
		knn_classifier::learn(Dataset, DelegatedClassifier),
		^^merge_options(UserOptions, Options),
		Diagnostics = [
			model(evidential_knn_classifier),
			options(Options)
		],
		Classifier = evidential_knn_classifier(
			DelegatedClassifier, Diagnostics
		).

	predict(Classifier, Instance, Class) :-
		predict(Classifier, Instance, Class, []).

	predict(Classifier, Instance, Class, UserOptions) :-
		predict_probabilities(
			Classifier, Instance, Probabilities, UserOptions
		),
		^^max_probability(Probabilities, Class, _Probability).

	predict_probabilities(Classifier, Instance, Probabilities) :-
		predict_probabilities(Classifier, Instance, Probabilities, []).

	predict_probabilities(Classifier, Instance, Probabilities, UserOptions) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		classifier_data(Classifier, DelegatedClassifier, _Diagnostics),
		^^option(k(K), Options),
		^^option(distance_metric(DistanceMetric), Options),
		^^option(weight_scheme(WeightScheme), Options),
		PredictionOptions = [
			k(K),
			distance_metric(DistanceMetric),
			weight_scheme(WeightScheme)
		],
		knn_classifier::predict_probabilities(
			DelegatedClassifier, Instance, Probabilities,
			PredictionOptions
		).

	predict_mass_function(Classifier, Instance, MassFunction) :-
		predict_mass_function(Classifier, Instance, MassFunction, []).

	predict_mass_function(Classifier, Instance, MassFunction, Options) :-
		predict_probabilities(Classifier, Instance, Probabilities, Options),
		dempster_shafer::bayesian(Probabilities, MassFunction).

	classifier_diagnostics_data(Classifier, Diagnostics) :-
		classifier_data(Classifier, DelegatedClassifier, Diagnostics),
		knn_classifier::valid_classifier(DelegatedClassifier).

	classifier_data(
		evidential_knn_classifier(DelegatedClassifier, Diagnostics),
		DelegatedClassifier,
		Diagnostics
	).

	export_to_clauses(_Dataset, Classifier, Functor, [Clause]) :-
		Clause =.. [Functor, Classifier].

	classifier_export_template(_Dataset, _Classifier, Functor, Template) :-
		Template =.. [Functor, 'Classifier'].

	classifier_term_template(Classifier, Template) :-
		functor(Classifier, evidential_knn_classifier, 2),
		Template = evidential_knn_classifier(
			'DelegatedClassifier', 'Diagnostics'
		).

	valid_option(k(K)) :-
		integer(K),
		K > 0.
	valid_option(distance_metric(Metric)) :-
		once((
			Metric == euclidean;
			Metric == manhattan;
			Metric == chebyshev;
			Metric == cosine
		)).
	valid_option(distance_metric(minkowski(Order))) :-
		number(Order),
		Order > 0.0.
	valid_option(weight_scheme(Scheme)) :-
		once((
			Scheme == uniform;
			Scheme == distance;
			Scheme == gaussian
		)).

	default_option(k(3)).
	default_option(distance_metric(euclidean)).
	default_option(weight_scheme(uniform)).

:- end_object.
