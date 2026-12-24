#############################################################################
##
##   Documentation build script
##   Last updated on December 22, 2026
##
##   This file is part of Logtalk <https://logtalk.org/>
##   SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
##   SPDX-License-Identifier: Apache-2.0
##
##   Licensed under the Apache License, Version 2.0 (the "License");
##   you may not use this file except in compliance with the License.
##   You may obtain a copy of the License at
##
##       http://www.apache.org/licenses/LICENSE-2.0
##
##   Unless required by applicable law or agreed to in writing, software
##   distributed under the License is distributed on an "AS IS" BASIS,
##   WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
##   See the License for the specific language governing permissions and
##   limitations under the License.
##
#############################################################################


$scriptpath = $MyInvocation.MyCommand.Path
$dir = Split-Path $scriptpath
Push-Location $dir

Remove-Item ../TheLogtalkHandbook*.pdf
Remove-Item ../TheLogtalkHandbook*.epub
Remove-Item ../TheLogtalkHandbook*.info
Remove-Item ../TheLogtalkHandbook*.md
Remove-Item ../_sources -Recurse
Remove-Item ../_static -Recurse
Remove-Item ../faq -Recurse
Remove-Item ../refman -Recurse
Remove-Item ../tutorial -Recurse
Remove-Item ../userman -Recurse
Remove-Item ../devtools -Recurse
Remove-Item ../libraries -Recurse
Remove-Item ../ports -Recurse
Remove-Item ../contributions -Recurse
.\make.bat clean

(Get-Content ../../../tools/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/overview.rst
(Get-Content ../../../tools/asdf/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/asdf.rst
(Get-Content ../../../tools/assertions/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/assertions.rst
(Get-Content ../../../tools/code_metrics/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/code_metrics.rst
(Get-Content ../../../tools/dead_code_scanner/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/dead_code_scanner.rst
(Get-Content ../../../tools/debug_messages/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/debug_messages.rst
(Get-Content ../../../tools/debugger/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/debugger.rst
(Get-Content ../../../tools/diagrams/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/diagrams.rst
(Get-Content ../../../tools/doclet/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/doclet.rst
(Get-Content ../../../tools/help/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/help.rst
(Get-Content ../../../tools/issue_creator/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/issue_creator.rst
(Get-Content ../../../tools/lgtdoc/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/lgtdoc.rst
(Get-Content ../../../tools/lgtunit/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/lgtunit.rst
(Get-Content ../../../tools/linter/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/linter.rst
(Get-Content ../../../tools/linter_reporter/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/linter_reporter.rst
(Get-Content ../../../tools/make/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/make.rst
(Get-Content ../../../tools/mutation_testing/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/mutation_testing.rst
(Get-Content ../../../tools/packs/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/packs.rst
(Get-Content ../../../tools/ports_profiler/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/ports_profiler.rst
(Get-Content ../../../tools/profiler/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/profiler.rst
(Get-Content ../../../tools/sarif/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/sarif.rst
(Get-Content ../../../tools/sbom/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/sbom.rst
(Get-Content ../../../tools/tool_diagnostics/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/tool_diagnostics.rst
(Get-Content ../../../tools/tutor/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/tutor.rst
(Get-Content ../../../tools/wrapper/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o devtools/wrapper.rst

Get-ChildItem -Path devtools/*.rst |
Foreach-Object {
	$file = Split-Path $_ -leaf
	if ( $file -ne "index.rst" -and $file -ne "overview.rst" ) {
		$newline = ".. _library_" + $_.BaseName + ":`n"
		$content = Get-Content $_.FullName
		Set-Content $_.FullName -value $newline, $content
	}
}

(Get-Content ../../../library/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/overview.rst
(Get-Content ../../../library/adaptive_boosting_classifier/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/adaptive_boosting_classifier.rst
(Get-Content ../../../library/adaptive_metropolis_sampler/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/adaptive_metropolis_sampler.rst
(Get-Content ../../../library/agglomerative_clusterer/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/agglomerative_clusterer.rst
(Get-Content ../../../library/amqp/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/amqp.rst
(Get-Content ../../../library/anomaly_detection_protocols/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/anomaly_detection_protocols.rst
(Get-Content ../../../library/ant_colony/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/ant_colony.rst
(Get-Content ../../../library/application/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/application.rst
(Get-Content ../../../library/apriori_pattern_miner/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/apriori_pattern_miner.rst
(Get-Content ../../../library/arbitrary/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/arbitrary.rst
(Get-Content ../../../library/arrangements/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/arrangements.rst
(Get-Content ../../../library/asp/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/asp.rst
(Get-Content ../../../library/assignvars/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/assignvars.rst
(Get-Content ../../../library/association_rule_miner/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/association_rule_miner.rst
(Get-Content ../../../library/atms/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/atms.rst
(Get-Content ../../../library/avro/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/avro.rst
(Get-Content ../../../library/base32/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/base32.rst
(Get-Content ../../../library/base58/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/base58.rst
(Get-Content ../../../library/base64/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/base64.rst
(Get-Content ../../../library/base85/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/base85.rst
(Get-Content ../../../library/baseline_forecasting/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/baseline_forecasting.rst
(Get-Content ../../../library/basic_types/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/basic_types.rst
(Get-Content ../../../library/bayesian_ridge_regression/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/bayesian_ridge_regression.rst
(Get-Content ../../../library/block_ciphers/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/block_ciphers.rst
(Get-Content ../../../library/bm25_recommender/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/bm25_recommender.rst
(Get-Content ../../../library/borda_ranker/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/borda_ranker.rst
(Get-Content ../../../library/bradley_terry_ranker/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/bradley_terry_ranker.rst
(Get-Content ../../../library/bson/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/bson.rst
(Get-Content ../../../library/byte_order/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/byte_order.rst
(Get-Content ../../../library/c45_classifier/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/c45_classifier.rst
(Get-Content ../../../library/cartesian_products/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/cartesian_products.rst
(Get-Content ../../../library/cbor/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/cbor.rst
(Get-Content ../../../library/ccsds_frames/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/ccsds_frames.rst
(Get-Content ../../../library/ccsds_link_profiles/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/ccsds_link_profiles.rst
(Get-Content ../../../library/ccsds_packetization/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/ccsds_packetization.rst
(Get-Content ../../../library/ccsds_packets/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/ccsds_packets.rst
(Get-Content ../../../library/ccsds_packet_services/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/ccsds_packet_services.rst
(Get-Content ../../../library/ccsds_tc_services/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/ccsds_tc_services.rst
(Get-Content ../../../library/ccsds_time_codes/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/ccsds_time_codes.rst
(Get-Content ../../../library/ccsds_time_fields/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/ccsds_time_fields.rst
(Get-Content ../../../library/character_sets/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/character_sets.rst
(Get-Content ../../../library/chi_square_feature_selector/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/chi_square_feature_selector.rst
(Get-Content ../../../library/classification_protocols/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/classification_protocols.rst
(Get-Content ../../../library/clo_span_pattern_miner/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/clo_span_pattern_miner.rst
(Get-Content ../../../library/clustering_protocols/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/clustering_protocols.rst
(Get-Content ../../../library/cmac/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/cmac.rst
(Get-Content ../../../library/colley_ranker/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/colley_ranker.rst
(Get-Content ../../../library/combinations/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/combinations.rst
(Get-Content ../../../library/command_line_options/NOTES.md | Select-Object -Skip 32) | pandoc -f gfm -t rst -o libraries/command_line_options.rst
(Get-Content ../../../library/constrained_optimization/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/constrained_optimization.rst
(Get-Content ../../../library/copeland_ranker/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/copeland_ranker.rst
(Get-Content ../../../library/coroutining/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/coroutining.rst
(Get-Content ../../../library/crontab/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/crontab.rst
(Get-Content ../../../library/crs_projections/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/crs_projections.rst
(Get-Content ../../../library/crypto/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/crypto.rst
(Get-Content ../../../library/csv/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/csv.rst
(Get-Content ../../../library/cuid2/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/cuid2.rst
(Get-Content ../../../library/cusum_anomaly_detector/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/cusum_anomaly_detector.rst
(Get-Content ../../../library/datalog/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/datalog.rst
(Get-Content ../../../library/dates/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/dates.rst
(Get-Content ../../../library/dates_tz/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/dates_tz.rst
(Get-Content ../../../library/dbscan_clusterer/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/dbscan_clusterer.rst
(Get-Content ../../../library/dempster_shafer/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/dempster_shafer.rst
(Get-Content ../../../library/dempster_shafer_classifiers/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/dempster_shafer_classifiers.rst
(Get-Content ../../../library/dempster_shafer_symbolic_adapters/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/dempster_shafer_symbolic_adapters.rst
(Get-Content ../../../library/dempster_shafer_valuation_networks/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/dempster_shafer_valuation_networks.rst
(Get-Content ../../../library/dempster_shafer_protocols/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/dempster_shafer_protocols.rst
(Get-Content ../../../library/dependents/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/dependents.rst
(Get-Content ../../../library/deques/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/deques.rst
(Get-Content ../../../library/der/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/der.rst
(Get-Content ../../../library/derangements/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/derangements.rst
(Get-Content ../../../library/dictionaries/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/dictionaries.rst
(Get-Content ../../../library/dif/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/dif.rst
(Get-Content ../../../library/differential_evolution/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/differential_evolution.rst
(Get-Content ../../../library/dimension_reduction_protocols/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/dimension_reduction_protocols.rst
(Get-Content ../../../library/eclat_pattern_miner/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/eclat_pattern_miner.rst
(Get-Content ../../../library/edcg/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/edcg.rst
(Get-Content ../../../library/elastic_net_regression/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/elastic_net_regression.rst
(Get-Content ../../../library/elo_ranker/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/elo_ranker.rst
(Get-Content ../../../library/emeans_clusterer/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/emeans_clusterer.rst
(Get-Content ../../../library/events/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/events.rst
(Get-Content ../../../library/ewma_anomaly_detector/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/ewma_anomaly_detector.rst
(Get-Content ../../../library/expand_library_alias_paths/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/expand_library_alias_paths.rst
(Get-Content ../../../library/expecteds/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/expecteds.rst
(Get-Content ../../../library/exponential_smoothing/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/exponential_smoothing.rst
(Get-Content ../../../library/feature_selection_protocols/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/feature_selection_protocols.rst
(Get-Content ../../../library/fisher_score_feature_selector/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/fisher_score_feature_selector.rst
(Get-Content ../../../library/flow_networks/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/flow_networks.rst
(Get-Content ../../../library/format/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/format.rst
(Get-Content ../../../library/fp_growth_pattern_miner/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/fp_growth_pattern_miner.rst
(Get-Content ../../../library/frequent_pattern_mining_protocols/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/frequent_pattern_mining_protocols.rst
(Get-Content ../../../library/gaussian_mixture_clusterer/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/gaussian_mixture_clusterer.rst
(Get-Content ../../../library/gaussian_process_regression/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/gaussian_process_regression.rst
(Get-Content ../../../library/genetic_algorithm/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/genetic_algorithm.rst
(Get-Content ../../../library/genint/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/genint.rst
(Get-Content ../../../library/gensym/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/gensym.rst
(Get-Content ../../../library/geojson/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/geojson.rst
(Get-Content ../../../library/geohash/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/geohash.rst
(Get-Content ../../../library/geospatial/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/geospatial.rst
(Get-Content ../../../library/gibbs_sampler/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/gibbs_sampler.rst
(Get-Content ../../../library/git/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/git.rst
(Get-Content ../../../library/glicko2_ranker/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/glicko2_ranker.rst
(Get-Content ../../../library/glicko2_periodic_ranker/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/glicko2_periodic_ranker.rst
(Get-Content ../../../library/gpx/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/gpx.rst
(Get-Content ../../../library/gradient_boosting_classifier/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/gradient_boosting_classifier.rst
(Get-Content ../../../library/gradient_boosting_regression/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/gradient_boosting_regression.rst
(Get-Content ../../../library/grammars/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/grammars.rst
(Get-Content ../../../library/graphs/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/graphs.rst
(Get-Content ../../../library/gravatar/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/gravatar.rst
(Get-Content ../../../library/gsp_pattern_miner/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/gsp_pattern_miner.rst
(Get-Content ../../../library/hamiltonian_monte_carlo_sampler/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/hamiltonian_monte_carlo_sampler.rst
(Get-Content ../../../library/hashes/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/hashes.rst
(Get-Content ../../../library/hdbscan_clusterer/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/hdbscan_clusterer.rst
(Get-Content ../../../library/heaps/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/heaps.rst
(Get-Content ../../../library/hierarchical_clustering/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/hierarchical_clustering.rst
(Get-Content ../../../library/hierarchies/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/hierarchies.rst
(Get-Content ../../../library/hmac/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/hmac.rst
(Get-Content ../../../library/hodge_rank/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/hodge_rank.rst
(Get-Content ../../../library/hook_flows/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/hook_flows.rst
(Get-Content ../../../library/hook_objects/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/hook_objects.rst
(Get-Content ../../../library/html/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/html.rst
(Get-Content ../../../library/http_authenticate/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_authenticate.rst
(Get-Content ../../../library/http_client/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_client.rst
(Get-Content ../../../library/http_client_core/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_client_core.rst
(Get-Content ../../../library/http_cookies/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_cookies.rst
(Get-Content ../../../library/http_core/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_core.rst
(Get-Content ../../../library/http_cors/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_cors.rst
(Get-Content ../../../library/http_digest/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_digest.rst
(Get-Content ../../../library/http_directory_listing/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_directory_listing.rst
(Get-Content ../../../library/http_htmx/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_htmx.rst
(Get-Content ../../../library/http_multipart/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_multipart.rst
(Get-Content ../../../library/http_oauth/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_oauth.rst
(Get-Content ../../../library/http_parameters/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_parameters.rst
(Get-Content ../../../library/http_process_transport/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_process_transport.rst
(Get-Content ../../../library/http_router/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_router.rst
(Get-Content ../../../library/http_server/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_server.rst
(Get-Content ../../../library/http_server_core/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_server_core.rst
(Get-Content ../../../library/http_session/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_session.rst
(Get-Content ../../../library/http_socket_transport/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_socket_transport.rst
(Get-Content ../../../library/http_sse/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_sse.rst
(Get-Content ../../../library/http_static_files/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_static_files.rst
(Get-Content ../../../library/http_websocket/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_websocket.rst
(Get-Content ../../../library/http_websocket_frames/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_websocket_frames.rst
(Get-Content ../../../library/http_websocket_handshake/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_websocket_handshake.rst
(Get-Content ../../../library/http_websocket_messages/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_websocket_messages.rst
(Get-Content ../../../library/http_websocket_service/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_websocket_service.rst
(Get-Content ../../../library/http_websocket_session/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/http_websocket_session.rst
(Get-Content ../../../library/ica_projection/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/ica_projection.rst
(Get-Content ../../../library/ids/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/ids.rst
(Get-Content ../../../library/ieee_754/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/ieee_754.rst
(Get-Content ../../../library/integer_partitions/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/integer_partitions.rst
(Get-Content ../../../library/intermittent_demand_forecasting/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/intermittent_demand_forecasting.rst
(Get-Content ../../../library/intervals/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/intervals.rst
(Get-Content ../../../library/iqr_anomaly_detector/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/iqr_anomaly_detector.rst
(Get-Content ../../../library/iri/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/iri.rst
(Get-Content ../../../library/iso_639/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/iso_639.rst
(Get-Content ../../../library/iso_3166/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/iso_3166.rst
(Get-Content ../../../library/iso_4217/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/iso_4217.rst
(Get-Content ../../../library/iso_9362/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/iso_9362.rst
(Get-Content ../../../library/iso_13616/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/iso_13616.rst
(Get-Content ../../../library/isolation_forest_anomaly_detector/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/isolation_forest_anomaly_detector.rst
(Get-Content ../../../library/jaccard_recommender/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/jaccard_recommender.rst
(Get-Content ../../../library/java/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/java.rst
(Get-Content ../../../library/json/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/json.rst
(Get-Content ../../../library/json_graph/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/json_graph.rst
(Get-Content ../../../library/json_ld/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/json_ld.rst
(Get-Content ../../../library/json_lines/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/json_lines.rst
(Get-Content ../../../library/json_patch/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/json_patch.rst
(Get-Content ../../../library/json_path/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/json_path.rst
(Get-Content ../../../library/json_pointer/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/json_pointer.rst
(Get-Content ../../../library/json_rpc/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/json_rpc.rst
(Get-Content ../../../library/json_schema/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/json_schema.rst
(Get-Content ../../../library/jtms/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/jtms.rst
(Get-Content ../../../library/jwt/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/jwt.rst
(Get-Content ../../../library/kcenters_clusterer/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/kcenters_clusterer.rst
(Get-Content ../../../library/kemeny_young_ranker/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/kemeny_young_ranker.rst
(Get-Content ../../../library/kernel_pca_projection/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/kernel_pca_projection.rst
(Get-Content ../../../library/kernel_svm_classifier/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/kernel_svm_classifier.rst
(Get-Content ../../../library/kmeans_clusterer/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/kmeans_clusterer.rst
(Get-Content ../../../library/kmedians_clusterer/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/kmedians_clusterer.rst
(Get-Content ../../../library/kmedoids_clusterer/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/kmedoids_clusterer.rst
(Get-Content ../../../library/kmodes_clusterer/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/kmodes_clusterer.rst
(Get-Content ../../../library/knn_classifier/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/knn_classifier.rst
(Get-Content ../../../library/knn_distance_anomaly_detector/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/knn_distance_anomaly_detector.rst
(Get-Content ../../../library/knn_forecasting/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/knn_forecasting.rst
(Get-Content ../../../library/knn_item_recommender/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/knn_item_recommender.rst
(Get-Content ../../../library/knn_regression/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/knn_regression.rst
(Get-Content ../../../library/knn_user_recommender/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/knn_user_recommender.rst
(Get-Content ../../../library/kprototypes_clusterer/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/kprototypes_clusterer.rst
(Get-Content ../../../library/ksuid/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/ksuid.rst
(Get-Content ../../../library/language_detection/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/language_detection.rst
(Get-Content ../../../library/lasso_feature_selector/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/lasso_feature_selector.rst
(Get-Content ../../../library/lasso_regression/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/lasso_regression.rst
(Get-Content ../../../library/lda_classifier/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/lda_classifier.rst
(Get-Content ../../../library/lda_projection/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/lda_projection.rst
(Get-Content ../../../library/lemmatization/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/lemmatization.rst
(Get-Content ../../../library/linda/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/linda.rst
(Get-Content ../../../library/linear_algebra/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/linear_algebra.rst
(Get-Content ../../../library/linear_programming/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/linear_programming.rst
(Get-Content ../../../library/linear_regression/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/linear_regression.rst
(Get-Content ../../../library/linear_svm_classifier/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/linear_svm_classifier.rst
(Get-Content ../../../library/listing/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/listing.rst
(Get-Content ../../../library/local_optimization/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/local_optimization.rst
(Get-Content ../../../library/lof_anomaly_detector/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/lof_anomaly_detector.rst
(Get-Content ../../../library/logging/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/logging.rst
(Get-Content ../../../library/logistic_regression_classifier/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/logistic_regression_classifier.rst
(Get-Content ../../../library/loops/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/loops.rst
(Get-Content ../../../library/lru_caches/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/lru_caches.rst
(Get-Content ../../../library/massey_ranker/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/massey_ranker.rst
(Get-Content ../../../library/max_sat/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/max_sat.rst
(Get-Content ../../../library/mcp_server/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/mcp_server.rst
(Get-Content ../../../library/memcached/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/memcached.rst
(Get-Content ../../../library/message_pack/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/message_pack.rst
(Get-Content ../../../library/meta/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/meta.rst
(Get-Content ../../../library/meta_compiler/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/meta_compiler.rst
(Get-Content ../../../library/metropolis_hastings_sampler/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/metropolis_hastings_sampler.rst
(Get-Content ../../../library/mime_types/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/mime_types.rst
(Get-Content ../../../library/minizinc/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/minizinc.rst
(Get-Content ../../../library/mlp_classifier/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/mlp_classifier.rst
(Get-Content ../../../library/modified_z_score_anomaly_detector/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/modified_z_score_anomaly_detector.rst
(Get-Content ../../../library/mqtt/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/mqtt.rst
(Get-Content ../../../library/n_quads/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/n_quads.rst
(Get-Content ../../../library/n_triples/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/n_triples.rst
(Get-Content ../../../library/mrmr_feature_selector/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/mrmr_feature_selector.rst
(Get-Content ../../../library/multioptions/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/multioptions.rst
(Get-Content ../../../library/multisets/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/multisets.rst
(Get-Content ../../../library/multivariate_distributions/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/multivariate_distributions.rst
(Get-Content ../../../library/mutations/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/mutations.rst
(Get-Content ../../../library/mutual_information_feature_selector/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/mutual_information_feature_selector.rst
(Get-Content ../../../library/n_grams/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/n_grams.rst
(Get-Content ../../../library/nanoid/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/nanoid.rst
(Get-Content ../../../library/naive_bayes_classifier/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/naive_bayes_classifier.rst
(Get-Content ../../../library/nearest_centroid_classifier/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/nearest_centroid_classifier.rst
(Get-Content ../../../library/nested_dictionaries/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/nested_dictionaries.rst
(Get-Content ../../../library/nmea/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/nmea.rst
(Get-Content ../../../library/nmf_projection/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/nmf_projection.rst
(Get-Content ../../../library/numerical_analysis/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/numerical_analysis.rst
(Get-Content ../../../library/omt/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/omt.rst
(Get-Content ../../../library/one_class_svm_anomaly_detector/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/one_class_svm_anomaly_detector.rst
(Get-Content ../../../library/open_api/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/open_api.rst
(Get-Content ../../../library/open_ai/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/open_ai.rst
(Get-Content ../../../library/open_id/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/open_id.rst
(Get-Content ../../../library/optics_clusterer/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/optics_clusterer.rst
(Get-Content ../../../library/optionals/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/optionals.rst
(Get-Content ../../../library/options/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/options.rst
(Get-Content ../../../library/os/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/os.rst
(Get-Content ../../../library/otp/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/otp.rst
(Get-Content ../../../library/particle_swarm_optimization/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/particle_swarm_optimization.rst
(Get-Content ../../../library/partitions/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/partitions.rst
(Get-Content ../../../library/paseto/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/paseto.rst
(Get-Content ../../../library/pattern_mining_protocols/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/pattern_mining_protocols.rst
(Get-Content ../../../library/pca_projection/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/pca_projection.rst
(Get-Content ../../../library/pem/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/pem.rst
(Get-Content ../../../library/permutations/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/permutations.rst
(Get-Content ../../../library/plackett_luce_ranker/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/plackett_luce_ranker.rst
(Get-Content ../../../library/plackett_luce_last_ranker/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/plackett_luce_last_ranker.rst
(Get-Content ../../../library/pls_projection/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/pls_projection.rst
(Get-Content ../../../library/prefix_span_pattern_miner/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/prefix_span_pattern_miner.rst
(Get-Content ../../../library/probabilistic_pca_projection/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/probabilistic_pca_projection.rst
(Get-Content ../../../library/problog/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/problog.rst
(Get-Content ../../../library/process/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/process.rst
(Get-Content ../../../library/protobuf/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/protobuf.rst
(Get-Content ../../../library/qda_classifier/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/qda_classifier.rst
(Get-Content ../../../library/queues/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/queues.rst
(Get-Content ../../../library/random/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/random.rst
(Get-Content ../../../library/random_forest_classifier/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/random_forest_classifier.rst
(Get-Content ../../../library/random_forest_regression/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/random_forest_regression.rst
(Get-Content ../../../library/random_projection/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/random_projection.rst
(Get-Content ../../../library/rank_centrality/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/rank_centrality.rst
(Get-Content ../../../library/ranked_pairs/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/ranked_pairs.rst
(Get-Content ../../../library/ranking_protocols/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/ranking_protocols.rst
(Get-Content ../../../library/rdf/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/rdf.rst
(Get-Content ../../../library/rdf_canonicalization/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/rdf_canonicalization.rst
(Get-Content ../../../library/rdf_dataset/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/rdf_dataset.rst
(Get-Content ../../../library/rdf_graph/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/rdf_graph.rst
(Get-Content ../../../library/rdf_isomorphism/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/rdf_isomorphism.rst
(Get-Content ../../../library/rdf_json_ld/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/rdf_json_ld.rst
(Get-Content ../../../library/rdf_protocols/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/rdf_protocols.rst
(Get-Content ../../../library/rdf_store/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/rdf_store.rst
(Get-Content ../../../library/rdf_syntax/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/rdf_syntax.rst
(Get-Content ../../../library/rdf_tests/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/rdf_tests.rst
(Get-Content ../../../library/rdf_xml/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/rdf_xml.rst
(Get-Content ../../../library/reader/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/reader.rst
(Get-Content ../../../library/recommender_protocols/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/recommender_protocols.rst
(Get-Content ../../../library/recorded_database/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/recorded_database.rst
(Get-Content ../../../library/redis/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/redis.rst
(Get-Content ../../../library/regression_protocols/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/regression_protocols.rst
(Get-Content ../../../library/regression_tree/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/regression_tree.rst
(Get-Content ../../../library/regular_expressions/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/regular_expressions.rst
(Get-Content ../../../library/regularized_bradley_terry_ranker/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/regularized_bradley_terry_ranker.rst
(Get-Content ../../../library/relief_feature_selector/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/relief_feature_selector.rst
(Get-Content ../../../library/relieff_feature_selector/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/relieff_feature_selector.rst
(Get-Content ../../../library/rest/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/rest.rst
(Get-Content ../../../library/ridge_regression/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/ridge_regression.rst
(Get-Content ../../../library/ripple_down_rules/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/ripple_down_rules.rst
(Get-Content ../../../library/rrelieff_feature_selector/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/rrelieff_feature_selector.rst
(Get-Content ../../../library/s3/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/s3.rst
(Get-Content ../../../library/sampling_protocols/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/sampling_protocols.rst
(Get-Content ../../../library/sat/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/sat.rst
(Get-Content ../../../library/schulze_ranker/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/schulze_ranker.rst
(Get-Content ../../../library/secure_random/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/secure_random.rst
(Get-Content ../../../library/sequential_pattern_mining_protocols/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/sequential_pattern_mining_protocols.rst
(Get-Content ../../../library/sets/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/sets.rst
(Get-Content ../../../library/sgd_classifier/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/sgd_classifier.rst
(Get-Content ../../../library/simple_temporal_networks/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/simple_temporal_networks.rst
(Get-Content ../../../library/simulated_annealing/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/simulated_annealing.rst
(Get-Content ../../../library/slice_sampler/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/slice_sampler.rst
(Get-Content ../../../library/slope_one_recommender/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/slope_one_recommender.rst
(Get-Content ../../../library/smt/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/smt.rst
(Get-Content ../../../library/smtp/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/smtp.rst
(Get-Content ../../../library/snowflakeid/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/snowflakeid.rst
(Get-Content ../../../library/sockets/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/sockets.rst
(Get-Content ../../../library/souffle/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/souffle.rst
(Get-Content ../../../library/spade_pattern_miner/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/spade_pattern_miner.rst
(Get-Content ../../../library/sparql_client/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/sparql_client.rst
(Get-Content ../../../library/sparql_engine/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/sparql_engine.rst
(Get-Content ../../../library/spectral_clusterer/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/spectral_clusterer.rst
(Get-Content ../../../library/sqids/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/sqids.rst
(Get-Content ../../../library/statistics/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/statistics.rst
(Get-Content ../../../library/stemming/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/stemming.rst
(Get-Content ../../../library/stomp/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/stomp.rst
(Get-Content ../../../library/stop_words/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/stop_words.rst
(Get-Content ../../../library/string_distance/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/string_distance.rst
(Get-Content ../../../library/strings/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/strings.rst
(Get-Content ../../../library/subsequences/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/subsequences.rst
(Get-Content ../../../library/svr_regression/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/svr_regression.rst
(Get-Content ../../../library/tabu_search/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/tabu_search.rst
(Get-Content ../../../library/term_io/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/term_io.rst
(Get-Content ../../../library/text_normalization/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/text_normalization.rst
(Get-Content ../../../library/text_vectorization/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/text_vectorization.rst
(Get-Content ../../../library/tfidf_recommender/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/tfidf_recommender.rst
(Get-Content ../../../library/theta_forecasting/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/theta_forecasting.rst
(Get-Content ../../../library/thurstone_mosteller_ranker/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/thurstone_mosteller_ranker.rst
(Get-Content ../../../library/time_scales/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/time_scales.rst
(Get-Content ../../../library/time_series_protocols/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/time_series_protocols.rst
(Get-Content ../../../library/time_series_regression/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/time_series_regression.rst
(Get-Content ../../../library/timeout/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/timeout.rst
(Get-Content ../../../library/tle_orbits/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/tle_orbits.rst
(Get-Content ../../../library/tokenization/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/tokenization.rst
(Get-Content ../../../library/toml/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/toml.rst
(Get-Content ../../../library/toon/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/toon.rst
(Get-Content ../../../library/tptp/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/tptp.rst
(Get-Content ../../../library/tries/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/tries.rst
(Get-Content ../../../library/trig/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/trig.rst
(Get-Content ../../../library/trueskill_ranker/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/trueskill_ranker.rst
(Get-Content ../../../library/truncated_svd_projection/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/truncated_svd_projection.rst
(Get-Content ../../../library/tsne_projection/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/tsne_projection.rst
(Get-Content ../../../library/tsv/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/tsv.rst
(Get-Content ../../../library/turtle/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/turtle.rst
(Get-Content ../../../library/typeid/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/typeid.rst
(Get-Content ../../../library/types/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/types.rst
(Get-Content ../../../library/tzif/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/tzif.rst
(Get-Content ../../../library/ulid/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/ulid.rst
(Get-Content ../../../library/umap_projection/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/umap_projection.rst
(Get-Content ../../../library/unicode_data/README.md) | pandoc -f gfm -t rst -o libraries/unicode_data.rst
(Get-Content ../../../library/union_find/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/union_find.rst
(Get-Content ../../../library/univariate_distributions/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/univariate_distributions.rst
(Get-Content ../../../library/uri_template/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/uri_template.rst
(Get-Content ../../../library/url/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/url.rst
(Get-Content ../../../library/uuid/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/uuid.rst
(Get-Content ../../../library/validations/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/validations.rst
(Get-Content ../../../library/wkt_wkb/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/wkt_wkb.rst
(Get-Content ../../../library/wmc/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/wmc.rst
(Get-Content ../../../library/x509/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/x509.rst
(Get-Content ../../../library/xpath/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/xpath.rst
(Get-Content ../../../library/xsd_datatypes/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/xsd_datatypes.rst
(Get-Content ../../../library/yaml/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/yaml.rst
(Get-Content ../../../library/z_score_anomaly_detector/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/z_score_anomaly_detector.rst
(Get-Content ../../../library/zippers/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o libraries/zippers.rst

Get-ChildItem -Path libraries/*.rst |
Foreach-Object {
	$file = Split-Path $_ -leaf
	if ( $file -ne "index.rst" -and $file -ne "overview.rst" -and $file -ne "core.rst" ) {
		$newline = ".. _library_" + $_.BaseName + ":`n"
		$content = Get-Content $_.FullName
		Set-Content $_.FullName -value $newline, $content
	}
}

(Get-Content ../../../ports/fcube/NOTES.md | Select-Object -Skip 24) | pandoc -f gfm -t rst -o ports/fcube.rst
(Get-Content ../../../ports/metagol/NOTES.md | Select-Object -Skip 35) | pandoc -f gfm -t rst -o ports/metagol.rst
(Get-Content ../../../ports/toychr/NOTES.md | Select-Object -Skip 22) | pandoc -f gfm -t rst -o ports/toychr.rst

Get-ChildItem -Path ports/*.rst |
Foreach-Object {
	$file = Split-Path $_ -leaf
	if ( $file -ne "index.rst" -and $file -ne "overview.rst" ) {
		$newline = ".. _library_" + $_.BaseName + ":`n"
		$content = Get-Content $_.FullName
		Set-Content $_.FullName -value $newline, $content
	}
}

(Get-Content ../../../contributions/flags/NOTES.md) | pandoc -f gfm -t rst -o contributions/flags.rst
(Get-Content ../../../contributions/iso8601/NOTES.md | Select-Object -Skip 20) | pandoc -f gfm -t rst -o contributions/iso8601.rst
(Get-Content ../../../contributions/pddl_parser/README.txt) | pandoc -f gfm -t rst -o contributions/pddl_parser.rst
(Get-Content ../../../contributions/verdi_neruda/README.txt) | pandoc -f gfm -t rst -o contributions/verdi_neruda.rst
(Get-Content ../../../contributions/xml_parser/NOTES.md | Select-Object -Skip 19) | pandoc -f gfm -t rst -o contributions/xml_parser.rst

Get-ChildItem -Path contributions/*.rst |
Foreach-Object {
	$file = Split-Path $_ -leaf
	if ( $file -ne "index.rst" -and $file -ne "overview.rst" ) {
		$newline = ".. _library_" + $_.BaseName + ":`n"
		$content = Get-Content $_.FullName
		Set-Content $_.FullName -value $newline, $content
	}
}

.\make.bat html
.\make.bat latexpdf
.\make.bat epub
.\make.bat info
.\make.bat singlehtml
#.\make.bat linkcheck

$version = Get-Content $env:LOGTALKUSER/VERSION.txt
$version_base = $version.Split("-")[0]
pandoc _build/singlehtml/index.html --wrap=none -t gfm-raw_html -o _build/singlehtml/TheLogtalkHandbook-$version_base.md

# Remove heading link references from the Markdown file
(Get-Content _build/singlehtml/TheLogtalkHandbook-$version_base.md) -replace '\[.\]\(#[-a-z0-9]+ "Link to this heading"\)', "" | Set-Content _build/singlehtml/TheLogtalkHandbook-$version_base.md
# Remove other links leaving only the text
(Get-Content _build/singlehtml/TheLogtalkHandbook-$version_base.md) -replace '\[([^]]+)\]\([^)]+\)', '$1' | Set-Content _build/singlehtml/TheLogtalkHandbook-$version_base.md

Remove-Item _build/html/index_latexpdf.html
Move-Item -Path _build/html/* -Destination ../ -Force
Remove-Item ../_sources/index_latexpdf.rst.txt
Move-Item -Path _build/latex/TheLogtalkHandbook*.pdf -Destination ../ -Force
Move-Item -Path _build/epub/TheLogtalkHandbook*.epub -Destination ../ -Force
Move-Item -Path _build/texinfo/TheLogtalkHandbook*.info -Destination ../ -Force
Move-Item -Path _build/singlehtml/TheLogtalkHandbook*.md -Destination ../ -Force

.\make.bat clean

Pop-Location
