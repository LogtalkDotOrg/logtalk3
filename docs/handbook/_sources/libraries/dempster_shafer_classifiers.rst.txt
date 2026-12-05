.. _library_dempster_shafer_classifiers:

``dempster_shafer_classifiers``
===============================

Classifiers that expose Dempster-Shafer mass functions in addition to
the ordinary classifier and probabilistic-classifier interfaces.

The library depends on ``dempster_shafer`` and
``classification_protocols``. The library defines
``evidential_classifier_protocol``, which extends the ordinary
probabilistic classifier contract with mass-function-producing
predictions. Concrete classifiers implement it directly, just like the
ordinary classifier libraries.

API documentation
-----------------

Open the
`../../apis/library_index.html#dempster_shafer_classifiers <../../apis/library_index.html#dempster_shafer_classifiers>`__
link in a web browser.

Loading
-------

To load this library, load its ``loader.lgt`` file:

::

   | ?- logtalk_load(dempster_shafer_classifiers(loader)).

Testing
-------

To test this library, load its ``tester.lgt`` file:

::

   | ?- logtalk_load(dempster_shafer_classifiers(tester)).

API
---

The ``evidential_knn_classifier`` object adapts the existing
``knn_classifier`` probability predictions to a Bayesian mass function.
In addition to ``predict/3`` and ``predict_probabilities/3``, it
provides ``predict_mass_function/3`` and option-taking variants.

Future evidential classifiers are standalone objects that validate their
own options and implement the same protocol; no facade assumes that they
share the kNN option schema.

Limitations
-----------

The library currently bundles the evidential k-nearest-neighbors
algorithm only. Other algorithms are separate concrete library objects
conforming to ``evidential_classifier_protocol``. Training requires the
classification dataset interface and complete, consistently declared
examples. Prediction retains the usual kNN cost of finding neighbors in
the stored training set and does not perform online updates or model
compaction.

Returned probabilities are pignistic probabilities derived from the
produced mass function. They therefore do not remove the evidential
classifier's explicit ambiguity and rejection information; applications
that need that distinction should inspect or retain the mass function
rather than consume only the probability list. Automatic
out-of-distribution calibration and threshold learning are not provided.
